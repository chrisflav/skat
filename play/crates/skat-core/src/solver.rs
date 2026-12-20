//! Open-hand (double dummy) solver: alpha-beta search over a position in which all
//! hands are known.
//!
//! **Port.** This module is a 1:1 port of `Skat/Solver.lean` from
//! <https://github.com/chrisflav/skat> (Lean 4), Copyright (c) 2019, BSD-3-Clause; the
//! licence text is in `crates/skat-core/LICENSE-chrisflav-skat`. The algorithm, bounds,
//! table layout, hashing and move ordering are theirs; only the data structures are
//! idiomatic Rust (a struct table instead of a flat `UInt32` array, results as tuples).
//!
//! * [`Mode::Points`]: the value is the card points the declarer takes in the remaining
//!   tricks; the declarer maximizes.
//! * [`Mode::DeclarerTrick`] (Null): the value is 1 if the declarer takes a trick, else 0;
//!   the defenders maximize.
//! * [`Mode::DefenderTrick`] (Schwarz announced, not used by our contracts): 1 if the
//!   defenders take a trick; the defenders maximize.
//!
//! Speedups (theirs): hands are 64-bit masks over a strength-ordered layout ([`Layout`]);
//! a transposition table at trick boundaries with canonical keys (in every run of
//! adjacent, equally valuable cards only the order of owners matters); bounds from sure
//! points (runs of top trumps, cashable top cards); equivalent-card pruning; heuristic
//! choice of the first move; the exact last trick. Null-window searches ([`at_least`],
//! [`outcome`]) are what the players use.

use crate::card::{Card, Rank};
use crate::cards::CardSet;
use crate::rules::{Contract, GameType};
use std::sync::OnceLock;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Mode {
    Points,
    DeclarerTrick,
    DefenderTrick,
}

impl Mode {
    /// Our contracts have no announcements, so suit and Grand games are always `Points`.
    pub fn of_contract(c: Contract) -> Mode {
        match c.game_type {
            GameType::Null => Mode::DeclarerTrick,
            _ => Mode::Points,
        }
    }
}

// ---------------------------------------------------------------- the original's card order

/// Strength of a rank in the original's order 7 8 9 Q K 10 A J (`Rank.toNat` there).
pub(crate) fn lean_rank(r: Rank) -> usize {
    match r {
        Rank::Seven => 0,
        Rank::Eight => 1,
        Rank::Nine => 2,
        Rank::Queen => 3,
        Rank::King => 4,
        Rank::Ten => 5,
        Rank::Ace => 6,
        Rank::Jack => 7,
    }
}

/// The original's card index (`suit * 8 + rank` in its rank order).
pub(crate) fn lean_index(c: Card) -> usize {
    8 * c.suit().index() + lean_rank(c.rank())
}

/// Strength of a non-trump card within its suit (`Rules.plainPower`).
fn plain_power(gt: GameType, r: Rank) -> usize {
    if gt.is_null() {
        match r {
            Rank::Seven => 0,
            Rank::Eight => 1,
            Rank::Nine => 2,
            Rank::Ten => 3,
            Rank::Jack => 4,
            Rank::Queen => 5,
            Rank::King => 6,
            Rank::Ace => 7,
        }
    } else {
        lean_rank(r)
    }
}

/// Group (0-3 plain suit, 4 trump) and strength of a card (`Rules.build`).
pub(crate) fn group_and_power(gt: GameType, c: Card) -> (usize, usize) {
    if gt.trumps().contains(c) {
        if c.is_jack() {
            (4, 20 + c.suit().index())
        } else {
            (4, lean_rank(c.rank()))
        }
    } else {
        (c.suit().index(), plain_power(gt, c.rank()))
    }
}

/// Cards of each group (0-3 plain suits, 4 trump) in ascending order of strength.
pub(crate) fn group_order(gt: GameType) -> [Vec<Card>; 5] {
    let mut groups: [Vec<(usize, Card)>; 5] = Default::default();
    for c in CardSet::ALL {
        let (g, p) = group_and_power(gt, c);
        groups[g].push((p, c));
    }
    groups.map(|mut v| {
        v.sort_by_key(|&(p, _)| p);
        v.into_iter().map(|(_, c)| c).collect()
    })
}

fn game_index(gt: GameType) -> usize {
    match gt {
        GameType::Suit(s) => s.index(),
        GameType::Grand => 4,
        GameType::Null => 5,
    }
}

// ---------------------------------------------------------------- strength-order layout
//
// The solver works on 64-bit masks of *positions* instead of cards. Every plain suit
// occupies its own byte (bytes 0-3, by suit), its cards ordered by strength; trumps occupy
// bytes 4 (the trump suit without jacks) and 5 (the jacks). Thus a higher position within a
// group is a stronger card, a position is trump iff it is at least 32, and following suit
// is a byte mask.

#[inline]
fn group_of_pos(p: usize) -> usize {
    if p >= 32 {
        4
    } else {
        p / 8
    }
}

#[inline]
fn power_of_pos(p: usize) -> i32 {
    (if p >= 40 {
        p - 20
    } else if p >= 32 {
        p - 32
    } else {
        p % 8
    }) as i32
}

#[inline]
fn lowest_bit(x: u64) -> usize {
    x.trailing_zeros() as usize
}

#[inline]
fn highest_bit(x: u64) -> usize {
    63 - x.leading_zeros() as usize
}

#[inline]
fn bit(p: usize) -> u64 {
    1u64 << p
}

struct BitTables {
    /// `pext8[256 * m + x]`: the bits of `x` at the set bits of `m`, packed to the bottom.
    pext8: Vec<u8>,
    /// `pdep8[256 * m + x]`: the low bits of `x` scattered to the set bits of `m`.
    pdep8: Vec<u8>,
}

fn bit_tables() -> &'static BitTables {
    static T: OnceLock<BitTables> = OnceLock::new();
    T.get_or_init(|| {
        let mut pext8 = vec![0u8; 65536];
        let mut pdep8 = vec![0u8; 65536];
        for m in 0..256usize {
            for x in 0..256usize {
                let (mut e, mut d, mut k) = (0usize, 0usize, 0usize);
                for b in 0..8 {
                    if (m >> b) & 1 == 1 {
                        if (x >> b) & 1 == 1 {
                            e |= 1 << k;
                        }
                        if (x >> k) & 1 == 1 {
                            d |= 1 << b;
                        }
                        k += 1;
                    }
                }
                pext8[256 * m + x] = e as u8;
                pdep8[256 * m + x] = d as u8;
            }
        }
        BitTables { pext8, pdep8 }
    })
}

pub struct Layout {
    /// Position of every card (by our card index).
    pub pos: [usize; 32],
    /// Positions of each group.
    pub group_mask: [u64; 5],
    /// Card points at every position.
    pub points: [i32; 48],
    ace: u64,
    ten: u64,
    king: u64,
    queen: u64,
    jack: u64,
    /// Equal runs as `(byte, mask)`, with card points (7-8-9, the jacks)...
    point_runs: Vec<(usize, usize)>,
    /// ... and ignoring them (whole bytes).
    trick_runs: Vec<(usize, usize)>,
}

impl Layout {
    fn build(gt: GameType) -> Layout {
        let trumps = gt.trumps();
        let mut pos = [0usize; 32];
        let mut group_mask = [0u64; 5];
        let mut points = [0i32; 48];
        for c in CardSet::ALL {
            let p = if trumps.contains(c) {
                if c.is_jack() {
                    40 + c.suit().index()
                } else {
                    32 + lean_rank(c.rank())
                }
            } else {
                8 * c.suit().index() + plain_power(gt, c.rank())
            };
            pos[c.index() as usize] = p;
            group_mask[group_of_pos(p)] |= bit(p);
            points[p] = c.points() as i32;
        }
        let mask_of = |r: Rank| {
            CardSet::of_rank(r)
                .iter()
                .fold(0u64, |m, c| m | bit(pos[c.index() as usize]))
        };
        let used =
            |byte: usize| ((group_mask[group_of_pos(8 * byte)] >> (8 * byte)) & 0xFF) as usize;
        let bytes: Vec<usize> = (0..6).filter(|&b| used(b) != 0).collect();
        // 7, 8, 9 are the three lowest cards of a suit byte; jacks fill byte 5
        let point_runs = if gt.is_null() {
            Vec::new()
        } else {
            bytes
                .iter()
                .map(|&b| {
                    if b == 5 {
                        (b, used(b))
                    } else {
                        (b, used(b) & 0x07)
                    }
                })
                .collect()
        };
        let trick_runs = bytes.iter().map(|&b| (b, used(b))).collect();
        Layout {
            pos,
            group_mask,
            points,
            ace: mask_of(Rank::Ace),
            ten: mask_of(Rank::Ten),
            king: mask_of(Rank::King),
            queen: mask_of(Rank::Queen),
            jack: mask_of(Rank::Jack),
            point_runs,
            trick_runs,
        }
    }

    pub fn of(gt: GameType) -> &'static Layout {
        static T: OnceLock<Vec<Layout>> = OnceLock::new();
        &T.get_or_init(|| GameType::ALL.iter().map(|&g| Layout::build(g)).collect())[game_index(gt)]
    }

    /// Position mask of a card set.
    pub fn to_pos(&self, s: CardSet) -> u64 {
        s.iter()
            .fold(0, |m, c| m | bit(self.pos[c.index() as usize]))
    }

    #[inline]
    fn points_of(&self, m: u64) -> i32 {
        (11 * (m & self.ace).count_ones()
            + 10 * (m & self.ten).count_ones()
            + 4 * (m & self.king).count_ones()
            + 3 * (m & self.queen).count_ones()
            + 2 * (m & self.jack).count_ones()) as i32
    }
}

// ---------------------------------------------------------------- transposition table

#[derive(Clone, Copy, Default)]
struct Entry {
    r: u64,
    k0: u64,
    k1: u64,
    /// Valid bit 31, generation in bits 25-30, best move + 1 in bits 18-24, leader in bits
    /// 16-17, lower bound in bits 8-15, upper bound in bits 0-7.
    info: u32,
}

/// Transposition table. Entries 0 and 1 are never used (the original keeps scratch data
/// there). Reused across searches by generation ([`Table::reuse`]).
pub struct Table {
    entries: Vec<Entry>,
    bits: u32,
    generation: u32,
    /// Nodes visited since the last [`Table::reuse`].
    pub nodes: u64,
}

impl Table {
    /// An empty table for a search over `cards` cards: large searches need a large table,
    /// small ones must not pay for clearing one.
    pub fn new(cards: usize) -> Table {
        let bits = 19.min(9.max(cards * 2 / 3)) as u32;
        Table {
            entries: vec![Entry::default(); 1 << bits],
            bits,
            generation: 0,
            nodes: 0,
        }
    }

    /// Start a new search with the same table: bumping the generation invalidates all old
    /// entries; only every 64th reuse clears the table (`runReusing`).
    pub fn reuse(&mut self) {
        let gen = self.generation + 1;
        if gen < 64 {
            self.generation = gen;
        } else {
            self.entries.fill(Entry::default());
            self.generation = 0;
        }
        self.nodes = 0;
    }

    #[inline]
    fn slot(&self, r: u64, k0: u64, k1: u64, leader: usize) -> usize {
        let key = r
            .wrapping_mul(0x9E3779B97F4A7C15)
            .wrapping_add(k0.wrapping_mul(0xC2B2AE3D27D4EB4F))
            .wrapping_add(k1.wrapping_mul(0x165667B19E3779F9))
            .wrapping_add(leader as u64);
        let mixed = (key ^ (key >> 29)).wrapping_mul(0xBF58476D1CE4E5B9);
        let h = (mixed >> (64 - self.bits)) as usize;
        h.max(2)
    }
}

// ---------------------------------------------------------------- search

struct Ctx {
    layout: &'static Layout,
    declarer: usize,
    mode: Mode,
    /// Equal runs used for the table key (depends on the mode).
    runs: &'static [(usize, usize)],
}

/// The owners of the present positions of a run byte, in order, moved to `low`.
#[inline]
fn deposit(t: &BitTables, present: usize, low: usize, x: usize) -> u64 {
    t.pdep8[256 * low + t.pext8[256 * present + x] as usize] as u64
}

/// Does position `p` beat the currently winning position `w`?
#[inline]
fn beats(p: usize, w: usize) -> bool {
    let (gp, gw) = (group_of_pos(p), group_of_pos(w));
    if gp == gw {
        p > w
    } else {
        gp == 4
    }
}

/// Position (0-2) of the winning card of a complete trick, in play order.
#[inline]
fn trick_winner(a: usize, b: usize, d: usize) -> usize {
    if beats(b, a) {
        if beats(d, b) {
            2
        } else {
            1
        }
    } else if beats(d, a) {
        2
    } else {
        0
    }
}

impl Ctx {
    #[inline]
    fn pts(&self, p: usize) -> i32 {
        self.layout.points[p]
    }

    /// Compress the remaining positions of every equal run to the bottom of the run.
    fn canonical(&self, mut r: u64, mut k0: u64, mut k1: u64) -> (u64, u64, u64) {
        let t = bit_tables();
        for &(byte, mask) in self.runs {
            let shift = 8 * byte;
            let present = ((r >> shift) & 0xFF) as usize & mask;
            let k = present.count_ones();
            // the bottom k positions of the run
            let low = t.pdep8[256 * mask + ((1usize << k) - 1)] as usize;
            if present == low {
                continue;
            }
            let clear = !((mask as u64) << shift);
            let d0 = deposit(t, present, low, ((k0 >> shift) & 0xFF) as usize);
            let d1 = deposit(t, present, low, ((k1 >> shift) & 0xFF) as usize);
            r = (r & clear) | ((low as u64) << shift);
            k0 = (k0 & clear) | (d0 << shift);
            k1 = (k1 & clear) | (d1 << shift);
        }
        (r, k0, k1)
    }

    /// The unbroken run of highest remaining trumps held by `side`, packed as
    /// `points * 64 + count`. Each of these trumps wins the trick it is played in.
    fn top_trumps(&self, mut trumps: u64, side: u64) -> i32 {
        let mut acc = 0;
        while trumps != 0 {
            let p = highest_bit(trumps);
            if (side >> p) & 1 == 0 {
                break;
            }
            trumps &= !bit(p);
            acc += 64 * self.layout.points[p] + 1;
        }
        acc
    }

    /// Points of the leader's unbroken run of top cards in one group, at most `k` of them.
    fn top_run(&self, mut cards: u64, leader_hand: u64, mut k: usize, mut acc: i32) -> i32 {
        while cards != 0 && k != 0 {
            let p = highest_bit(cards);
            if (leader_hand >> p) & 1 == 0 {
                break;
            }
            cards &= !bit(p);
            k -= 1;
            acc += self.layout.points[p];
        }
        acc
    }

    /// Points the leader can cash in plain suits: in every plain group the leader's
    /// unbroken run of top cards wins trick after trick, as long as no opponent who still
    /// has trumps runs out of the suit. Opponents without trumps never ruff.
    fn cashable_points(&self, remaining: u64, leader_hand: u64, o1: u64, o2: u64) -> i32 {
        let trump_mask = self.layout.group_mask[4];
        let mut acc = 0;
        for gi in 0..4 {
            let g = remaining & self.layout.group_mask[gi];
            if g & leader_hand == 0 {
                continue;
            }
            let l1 = if o1 & trump_mask == 0 {
                8
            } else {
                (o1 & g).count_ones() as usize
            };
            let l2 = if o2 & trump_mask == 0 {
                8
            } else {
                (o2 & g).count_ones() as usize
            };
            acc = self.top_run(g, leader_hand, l1.min(l2), acc);
        }
        acc
    }

    /// The sum of the `k` lowest card points in a hand.
    fn lowest_points(&self, hand: u64, k: i32) -> i32 {
        let l = self.layout;
        if k == 0 {
            return 0;
        }
        let jacks = (hand & l.jack).count_ones() as i32;
        let queens = (hand & l.queen).count_ones() as i32;
        let kings = (hand & l.king).count_ones() as i32;
        let tens = (hand & l.ten).count_ones() as i32;
        let blanks = hand.count_ones() as i32
            - jacks
            - queens
            - kings
            - tens
            - (hand & l.ace).count_ones() as i32;
        if k <= blanks {
            return 0;
        }
        let k = k - blanks;
        if k <= jacks {
            return 2 * k;
        }
        let k = k - jacks;
        if k <= queens {
            return 2 * jacks + 3 * k;
        }
        let k = k - queens;
        if k <= kings {
            return 2 * jacks + 3 * queens + 4 * k;
        }
        let k = k - kings;
        let base = 2 * jacks + 3 * queens + 4 * kings;
        if k <= tens {
            base + 10 * k
        } else {
            base + 10 * tens + 11 * (k - tens)
        }
    }

    /// Heuristic score of a move; higher scores are searched first.
    fn move_score(
        &self,
        m: usize,
        mover_decl: bool,
        partner_winning: bool,
        n: usize,
        win_pos: usize,
    ) -> i32 {
        let p = power_of_pos(m);
        let trump = if m >= 32 { 1 } else { 0 };
        if self.mode == Mode::DeclarerTrick {
            if n == 0 {
                return if mover_decl { -p } else { p };
            }
            let win = beats(m, win_pos);
            return if mover_decl {
                if win {
                    -100 + p
                } else {
                    p
                }
            } else if win {
                50 - p
            } else {
                -p
            };
        }
        if n == 0 {
            // the declarer draws trumps from the top; defenders lead plain aces and tens first
            return if mover_decl {
                trump * 30 + p + self.pts(m)
            } else {
                self.pts(m) * 2 + p - trump * 40
            };
        }
        let win = beats(m, win_pos);
        if partner_winning {
            if win && n == 2 {
                0
            } else {
                4 * self.pts(m) - p
            }
        } else if win {
            200 + self.pts(m) * 2 - p - trump * 20
        } else {
            -4 * self.pts(m) - p - trump * 20
        }
    }

    /// Representatives of the mover's legal positions: a position is skipped when the next
    /// lower position still in play in its group is also the mover's and worth the same.
    fn representatives(&self, legal: u64, relevant: u64) -> u64 {
        let mut rest = legal;
        let mut acc = 0;
        while rest != 0 {
            let p = lowest_bit(rest);
            rest &= rest - 1;
            let below = relevant & self.layout.group_mask[group_of_pos(p)] & (bit(p) - 1);
            let skip = below != 0 && {
                let q = highest_bit(below);
                (legal >> q) & 1 != 0 && (self.mode != Mode::Points || self.pts(q) == self.pts(p))
            };
            if !skip {
                acc |= bit(p);
            }
        }
        acc
    }

    /// The most promising candidate (by `move_score`, ties to the higher position).
    fn pick_best(
        &self,
        mut cands: u64,
        mover_decl: bool,
        partner_winning: bool,
        n: usize,
        win_pos: usize,
    ) -> usize {
        let (mut best, mut best_score) = (0, -100000);
        while cands != 0 {
            let p = lowest_bit(cands);
            let sc = self.move_score(p, mover_decl, partner_winning, n, win_pos);
            cands &= cands - 1;
            if sc >= best_score {
                best = p;
                best_score = sc;
            }
        }
        best
    }

    /// Value gained by the maximizing side when `winner` takes a trick worth `p` points.
    #[inline]
    fn trick_gain(&self, winner: usize, p: i32) -> i32 {
        match self.mode {
            Mode::Points => {
                if winner == self.declarer {
                    p
                } else {
                    0
                }
            }
            Mode::DeclarerTrick => (winner == self.declarer) as i32,
            Mode::DefenderTrick => (winner != self.declarer) as i32,
        }
    }

    /// Value of the position for the maximizing side (fail-soft alpha-beta) and the best
    /// move. `n` cards of the current trick are on the table: `t0` (led by `leader`), `t1`.
    #[allow(clippy::too_many_arguments)]
    fn search(
        &self,
        tt: &mut Table,
        h: [u64; 3],
        rp: i32,
        leader: usize,
        n: usize,
        t0: usize,
        t1: usize,
        alpha: i32,
        beta: i32,
    ) -> (i32, usize) {
        tt.nodes += 1;
        let remaining = h[0] | h[1] | h[2];
        if n != 0 {
            return self.search_moves(tt, h, rp, leader, n, t0, t1, alpha, beta, 64);
        }
        if remaining == 0 {
            return (0, 0);
        }
        if h[0].count_ones() == 1 {
            // last trick: no choices left
            let a = lowest_bit(h[leader]);
            let b = lowest_bit(h[(leader + 1) % 3]);
            let d = lowest_bit(h[(leader + 2) % 3]);
            let w = (leader + trick_winner(a, b, d)) % 3;
            return (
                self.trick_gain(w, self.pts(a) + self.pts(b) + self.pts(d)),
                0,
            );
        }
        // bounds from the points the declarer's side or the defenders surely take
        let trumps = remaining & self.layout.group_mask[4];
        let decl_hand = h[self.declarer];
        let is_points = self.mode == Mode::Points;
        let def_hands = remaining & !decl_hand;
        let d1 = h[(self.declarer + 1) % 3];
        let d2 = h[(self.declarer + 2) % 3];
        // only the side with the highest trump has a run of top trumps
        let decl_top = trumps != 0 && (decl_hand >> highest_bit(trumps)) & 1 != 0;
        let td = if is_points && decl_top {
            self.top_trumps(trumps, decl_hand)
        } else {
            0
        };
        let tf = if is_points && trumps != 0 && !decl_top {
            self.top_trumps(trumps, def_hands)
        } else {
            0
        };
        let kd = td % 64;
        let kf = (tf % 64 + 1) / 2;
        // quick tricks of the side on lead in plain suits
        let lead_hand = h[leader];
        let leader_decl = leader == self.declarer;
        let cash = if !is_points {
            0
        } else if leader_decl {
            self.cashable_points(remaining, lead_hand, d1, d2)
        } else {
            self.cashable_points(remaining, lead_hand, decl_hand, 0)
        };
        let sure_decl = td / 64
            + self.lowest_points(d1, kd)
            + self.lowest_points(d2, kd)
            + if leader_decl { cash } else { 0 };
        let sure_def =
            tf / 64 + self.lowest_points(decl_hand, kf) + if leader_decl { 0 } else { cash };
        let upper = if is_points { rp - sure_def } else { 1 };
        if alpha >= upper {
            return (upper, 0);
        }
        if beta <= sure_decl {
            return (sure_decl, 0);
        }
        let (kr, k0, k1) = self.canonical(remaining, h[0], h[1]);
        let i = tt.slot(kr, k0, k1, leader);
        let tag: u32 = 0x8000_0000 | (tt.generation << 25) | ((leader as u32) << 16);
        let e = tt.entries[i];
        let hit = e.r == kr && e.k0 == k0 && e.k1 == k1 && e.info & 0xFE03_0000 == tag;
        let lo = if hit {
            ((e.info >> 8) & 0xFF) as i32
        } else {
            0
        };
        let hi = if hit { (e.info & 0xFF) as i32 } else { upper };
        let tt_move = if hit {
            (((e.info >> 18) & 0x7F) as usize).saturating_sub(1).min(64)
        } else {
            64
        };
        if lo >= beta {
            return (lo, 0);
        }
        if hi <= alpha {
            return (hi, 0);
        }
        if lo == hi {
            return (lo, 0);
        }
        let a = alpha.max(lo);
        let b = beta.min(hi);
        let (v, mv) = self.search_moves(tt, h, rp, leader, 0, t0, t1, a, b, tt_move);
        let lo2 = if v <= a {
            lo
        } else if v >= b {
            lo.max(v)
        } else {
            v
        };
        let hi2 = if v <= a {
            hi.min(v)
        } else if v >= b {
            hi
        } else {
            v
        };
        let info = tag | (((mv + 1) as u32) << 18) | ((lo2.max(0) as u32) << 8) | hi2.max(0) as u32;
        tt.entries[i] = Entry {
            r: kr,
            k0,
            k1,
            info,
        };
        (v, mv)
    }

    /// Search the moves of the seat to move; the result also carries the best move.
    #[allow(clippy::too_many_arguments)]
    fn search_moves(
        &self,
        tt: &mut Table,
        h: [u64; 3],
        rp: i32,
        leader: usize,
        n: usize,
        t0: usize,
        t1: usize,
        mut alpha: i32,
        mut beta: i32,
        tt_move: usize,
    ) -> (i32, usize) {
        let mover = (leader + n) % 3;
        let hand = h[mover];
        let legal = if n == 0 {
            hand
        } else {
            let f = hand & self.layout.group_mask[group_of_pos(t0)];
            if f == 0 {
                hand
            } else {
                f
            }
        };
        let on_table = match n {
            0 => 0,
            1 => bit(t0),
            _ => bit(t0) | bit(t1),
        };
        let mut cands = self.representatives(legal, h[0] | h[1] | h[2] | on_table);
        let mover_decl = mover == self.declarer;
        let second = n == 2 && beats(t1, t0);
        let win_pos = if second { t1 } else { t0 };
        let win_seat = (leader + second as usize) % 3;
        let partner_winning = n > 0 && ((win_seat == self.declarer) == mover_decl);
        let is_max = (self.mode == Mode::Points) == mover_decl;
        // the table move goes first
        let mut m = if tt_move < 64 && (cands >> tt_move) & 1 != 0 {
            tt_move
        } else {
            self.pick_best(cands, mover_decl, partner_winning, n, win_pos)
        };
        let mut best = if is_max { -1 } else { 1000 };
        let mut best_move = 0;
        loop {
            let clear = !bit(m);
            let mut g = h;
            g[mover] &= clear;
            // card points left in the hands
            let rp2 = rp - self.layout.points[m];
            let v = match n {
                0 => self.search(tt, g, rp2, leader, 1, m, m, alpha, beta).0,
                1 => self.search(tt, g, rp2, leader, 2, t0, m, alpha, beta).0,
                _ => {
                    let w = (leader + trick_winner(t0, t1, m)) % 3;
                    let gain = self.trick_gain(w, self.pts(t0) + self.pts(t1) + self.pts(m));
                    if self.mode != Mode::Points && gain == 1 {
                        1
                    } else if (g[0] | g[1] | g[2]) == 0 {
                        gain
                    } else {
                        gain + self
                            .search(tt, g, rp2, w, 0, m, m, alpha - gain, beta - gain)
                            .0
                    }
                }
            };
            let improved = if is_max { v > best } else { v < best };
            if improved {
                best = v;
                best_move = m;
            }
            if is_max {
                alpha = alpha.max(best);
            } else {
                beta = beta.min(best);
            }
            cands &= clear;
            if alpha >= beta || cands == 0 {
                return (best, best_move);
            }
            // most nodes that get here search every move, so order the rest cheaply
            m = lowest_bit(cands);
        }
    }
}

// ---------------------------------------------------------------- positions

/// A position for the solver. Seats are 0-2 (Forehand, Middlehand, Rearhand).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SolverPosition {
    pub hands: [CardSet; 3],
    pub leader: usize,
    /// Cards of the current trick, in play order.
    pub table: Vec<Card>,
    pub declarer: usize,
    pub contract: Contract,
    /// Declarer points so far, including the Skat in suit and Grand games.
    pub declarer_points: u32,
    pub declarer_tricks: u32,
    pub defender_tricks: u32,
}

impl SolverPosition {
    fn ctx(&self) -> Ctx {
        let layout = Layout::of(self.contract.game_type);
        let mode = Mode::of_contract(self.contract);
        Ctx {
            layout,
            declarer: self.declarer,
            mode,
            runs: if mode == Mode::Points {
                &layout.point_runs
            } else {
                &layout.trick_runs
            },
        }
    }

    /// Search value of the position for the maximizing side of its mode.
    pub fn run(&self, alpha: i32, beta: i32, tt: &mut Table) -> i32 {
        let c = self.ctx();
        let l = c.layout;
        let pos_of = |i: usize| self.table.get(i).map_or(0, |c| l.pos[c.index() as usize]);
        let h = [
            l.to_pos(self.hands[0]),
            l.to_pos(self.hands[1]),
            l.to_pos(self.hands[2]),
        ];
        let rp = l.points_of(h[0] | h[1] | h[2]);
        c.search(
            tt,
            h,
            rp,
            self.leader,
            self.table.len(),
            pos_of(0),
            pos_of(1),
            alpha,
            beta,
        )
        .0
    }

    pub fn to_move(&self) -> usize {
        (self.leader + self.table.len()) % 3
    }

    pub fn legal_moves(&self) -> CardSet {
        self.contract
            .game_type
            .legal_moves(self.hands[self.to_move()], self.table.first().copied())
    }

    pub fn is_over(&self) -> bool {
        (self.hands[0] | self.hands[1] | self.hands[2]).is_empty() && self.table.is_empty()
    }

    /// Play a card of the seat to move.
    pub fn play(&self, c: Card) -> SolverPosition {
        let mut p = self.clone();
        let mover = p.to_move();
        p.hands[mover].remove(c);
        p.table.push(c);
        if p.table.len() == 3 {
            let cards = [p.table[0], p.table[1], p.table[2]];
            let w = (p.leader + p.contract.game_type.trick_winner(cards)) % 3;
            let pts: u32 = cards.iter().map(|c| c.points()).sum();
            p.table.clear();
            p.leader = w;
            if w == p.declarer {
                p.declarer_points += pts;
                p.declarer_tricks += 1;
            } else {
                p.defender_tricks += 1;
            }
        }
        p
    }
}

/// Does the declarer end with at least `target` card points? (points mode)
pub fn at_least(p: &SolverPosition, target: u32, tt: &mut Table) -> bool {
    if p.declarer_points >= target {
        return true;
    }
    if p.is_over() {
        return false;
    }
    let need = target as i32 - p.declarer_points as i32;
    p.run(need - 1, need, tt) >= need
}

/// Does the side the mode is about take a trick? (null and schwarz modes)
pub fn takes_trick(p: &SolverPosition, tt: &mut Table) -> bool {
    let already = match Mode::of_contract(p.contract) {
        Mode::DeclarerTrick => p.declarer_tricks > 0,
        _ => p.defender_tricks > 0,
    };
    if already {
        return true;
    }
    if p.is_over() {
        return false;
    }
    p.run(0, 1, tt) >= 1
}

/// Exact number of card points the declarer ends with (points mode).
pub fn exact_points(p: &SolverPosition, tt: &mut Table) -> u32 {
    if p.is_over() {
        return p.declarer_points;
    }
    p.declarer_points + p.run(-1, 121, tt) as u32
}

/// Final result class of a game from the declarer's point of view.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Outcome {
    /// Declarer lost and got schneidered (at most 30 points), or lost a null game.
    LostSchneider,
    Lost,
    Won,
    /// Declarer won with schneider (at least 90 points).
    WonSchneider,
}

/// Classify the outcome of perfect play with at most two null-window searches.
pub fn outcome(p: &SolverPosition, tt: &mut Table) -> Outcome {
    match Mode::of_contract(p.contract) {
        Mode::DeclarerTrick => {
            if takes_trick(p, tt) {
                Outcome::Lost
            } else {
                Outcome::Won
            }
        }
        Mode::DefenderTrick => {
            if takes_trick(p, tt) {
                Outcome::Lost
            } else {
                Outcome::WonSchneider
            }
        }
        Mode::Points => {
            let needed = 61; // no Schneider announcements in our contracts
            if p.is_over() {
                let d = p.declarer_points;
                return if d >= 90 {
                    Outcome::WonSchneider
                } else if d <= 30 {
                    Outcome::LostSchneider
                } else if d >= needed {
                    Outcome::Won
                } else {
                    Outcome::Lost
                };
            }
            // the null-window search is fail-soft: its value bounds the result beyond the
            // window, which sometimes decides the schneider question without a second search
            let d = p.declarer_points as i32;
            let v = d + p.run(60 - d, 61 - d, tt);
            if v >= 61 {
                if v >= 90 || at_least(p, 90, tt) {
                    Outcome::WonSchneider
                } else {
                    Outcome::Won
                }
            } else if v <= 30 || !at_least(p, 31, tt) {
                Outcome::LostSchneider
            } else {
                Outcome::Lost
            }
        }
    }
}
