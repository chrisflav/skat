//! The human-imitation network in plain Rust: the tokenizer of `python/skatbot/tokenizer.py`
//! and the forward pass of `SkatPolicy` (`python/skatbot/model/transformer.py`), so a
//! submission needs no PyTorch. Weights come from `league/export_weights.py` (format below).
//!
//! Must stay in step with the Python side; `league/check.py` compares cards and logits.

use skat_core::{Card, CardSet, EffSuit, GameType, Knowledge, Observation, Position, Rank, Suit};

// ---------- tokenizers (see tokenizer.py = format 1 and tokenizer2.py = format 2) ----------

pub const MAX_SEQ: usize = 64;
const PAD: u8 = 0;
const CLS: u8 = 1;
const HAND: u8 = 2;
const SKAT: u8 = 3;
const PLAY: u8 = 4;
const UNKNOWN: u8 = 5;
const SEG_SETUP: u8 = 0;
const SEG_HAND: u8 = 1;
const SEG_SKAT: u8 = 2;
const SEG_PLAY: u8 = 3;
const SEG_PAD: u8 = 4;
const SEG_KNOWLEDGE: u8 = 5;
const ST_IN_HAND: u8 = 1;
const ST_TOP: u8 = 2;
const ST_PLAYED: u8 = 3;
const ST_HOLDS_TRICK: u8 = 4;

/// Token ids and positions of one input format.
struct Layout {
    seq_len: usize,
    vocab: usize,
    seat_base: u8,
    decl_base: u8,
    card_base: u8,
    void_base: u8,
    /// Void slot letters per opponent: T (trump) then canonical plain suits.
    void_slots: &'static [char],
    trick_base: u8,
    hand_start: usize,
    history_start: usize,
}

const FORMAT1: Layout = Layout {
    seq_len: 58,
    vocab: 85,
    seat_base: 8,
    decl_base: 11,
    card_base: 14,
    void_base: 46,
    void_slots: &['T', 'D', 'H', 'S'],
    trick_base: 62,
    hand_start: 5,
    history_start: 28,
};

const FORMAT2: Layout = Layout {
    seq_len: 64,
    vocab: 98,
    seat_base: 17,
    decl_base: 20,
    card_base: 23,
    void_base: 55,
    void_slots: &['T', 'D', 'H', 'S', 'C'],
    trick_base: 75,
    hand_start: 9,
    history_start: 34,
};

fn layout(format: u32) -> &'static Layout {
    if format == 1 {
        &FORMAT1
    } else {
        &FORMAT2
    }
}

/// Announcements of the contract (the engine does not model them; format 2 has them as flags).
/// Ouvert is only a flag: the declarer's open cards are not part of the input.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Announced {
    pub schneider: bool,
    pub schwarz: bool,
    pub ouvert: bool,
}

/// Renames cards so that `trump` becomes clubs (Jacks keep their names); a swap, so it is its
/// own inverse. `trump` = clubs means no renaming (also used for Grand and Null).
pub fn canonical(card: Card, trump: Suit) -> Card {
    if card.rank() == Rank::Jack || trump == Suit::Clubs {
        card
    } else if card.suit() == trump {
        Card::new(Suit::Clubs, card.rank())
    } else if card.suit() == Suit::Clubs {
        Card::new(trump, card.rank())
    } else {
        card
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Encoded {
    pub tokens: Vec<u8>,
    pub segments: Vec<u8>,
    pub positions: Vec<u8>,
    pub players: Vec<u8>,
    pub status: Vec<u8>,
    /// Real tokens; all padding is at the end.
    pub len: usize,
}

fn rel(seat: Position, me: Position) -> usize {
    (seat.index() + 3 - me.index()) % 3
}

/// The suit renamed to clubs: the trump suit in suit games, clubs (= no renaming) in format 2's
/// Grand and Null. Format 1 only knows plain suit games.
pub fn trump_of(obs: &Observation, ann: Announced, format: u32) -> Result<Suit, String> {
    match (format, obs.contract.game_type) {
        (1, GameType::Suit(s)) if ann == Announced::default() => Ok(s),
        (1, g) => Err(format!("input format 1 only has plain suit games, not {g}")),
        (_, GameType::Suit(s)) => Ok(s),
        _ => Ok(Suit::Clubs),
    }
}

/// Seat holding the open trick (ties go to the earlier card), as `Game.current_trick_owner`.
fn trick_owner(obs: &Observation) -> Option<Position> {
    let (_, lead) = *obs.current_trick.first()?;
    let gt = obs.contract.game_type;
    let mut best = 0;
    for i in 1..obs.current_trick.len() {
        if gt.strength(obs.current_trick[i].1, lead) > gt.strength(obs.current_trick[best].1, lead)
        {
            best = i;
        }
    }
    Some(obs.current_trick[best].0)
}

pub fn encode(obs: &Observation, ann: Announced, format: u32) -> Result<Encoded, String> {
    let l = layout(format);
    let trump = trump_of(obs, ann, format)?;
    let gt = obs.contract.game_type;
    let me = obs.player;
    let k = Knowledge::from_observation(obs);
    let played_by_me: CardSet = obs
        .plays
        .iter()
        .filter(|(p, _)| *p == me)
        .map(|&(_, c)| c)
        .collect();
    let start_hand = obs.hand | played_by_me;
    if start_hand.len() != 10 || obs.plays.len() > 30 {
        return Err("inconsistent observation".into());
    }
    let canon = |cs: CardSet| -> Vec<u8> {
        let mut v: Vec<u8> = cs
            .iter()
            .map(|c| l.card_base + canonical(c, trump).index())
            .collect();
        v.sort_unstable();
        v
    };

    let mut tokens = Vec::with_capacity(l.seq_len);
    let mut segments = Vec::with_capacity(l.seq_len);
    tokens.push(CLS);
    if format == 1 {
        tokens.push(6 + obs.contract.hand as u8); // GAME:suit / GAME:suit_hand
    } else {
        tokens.push(match gt {
            GameType::Suit(_) => 6,
            GameType::Grand => 7,
            GameType::Null => 8,
        });
        let flags = [obs.contract.hand, ann.schneider, ann.schwarz, ann.ouvert];
        for (i, f) in flags.into_iter().enumerate() {
            tokens.push(9 + 2 * i as u8 + f as u8); // HAND/SCHNEIDER/SCHWARZ/OUVERT:0|1
        }
    }
    tokens.push(l.seat_base + me.index() as u8);
    tokens.push(l.decl_base + rel(obs.declarer, me) as u8);
    segments.resize(tokens.len(), SEG_SETUP);
    tokens.push(HAND);
    tokens.extend(canon(start_hand));
    segments.extend([SEG_HAND; 11]);
    tokens.push(SKAT);
    match obs.skat {
        Some(s) if s.len() == 2 => tokens.extend(canon(s)),
        _ => tokens.extend([UNKNOWN; 2]),
    }
    segments.extend([SEG_SKAT; 3]);
    // Void slots: next then prev × T and the canonical plain suits; a slot whose suit does not
    // exist in this game (T in Null, clubs = the renamed trump suit in suit games) stays OPEN.
    let suits = gt.effective_suits();
    let n_slots = l.void_slots.len() as u8;
    for (who, r) in [(0u8, 1usize), (1, 2)] {
        let seat = me.offset(r);
        for (slot, &letter) in l.void_slots.iter().enumerate() {
            let eff = match letter {
                'T' => EffSuit::Trump,
                x => {
                    let s: Suit = Suit::from_index("DHSC".find(x).unwrap());
                    let probe = canonical(Card::new(s, Rank::Seven), trump); // canonical → real
                    EffSuit::Plain(probe.suit())
                }
            };
            let void = suits.contains(&eff) && k.is_void(seat, eff);
            let kind = if void { 0 } else { 2 * n_slots };
            tokens.push(l.void_base + kind + who * n_slots + slot as u8);
        }
    }
    let n = obs.plays.len();
    let open_start = n - n % 3;
    let points: u32 = obs.plays[open_start..]
        .iter()
        .map(|(_, c)| c.points())
        .sum();
    tokens.push(l.trick_base + points as u8);
    segments.extend(std::iter::repeat_n(
        SEG_KNOWLEDGE,
        2 * l.void_slots.len() + 1,
    ));
    tokens.push(PLAY);
    segments.push(SEG_PLAY);
    debug_assert_eq!(tokens.len(), l.history_start);
    let mut positions = vec![0u8; tokens.len()];
    let mut players = vec![0u8; tokens.len()];
    for (i, &(seat, c)) in obs.plays.iter().enumerate() {
        tokens.push(l.card_base + canonical(c, trump).index());
        segments.push(SEG_PLAY);
        positions.push(i as u8 + 1);
        players.push(1 + rel(seat, me) as u8);
    }
    let len = tokens.len();
    tokens.resize(l.seq_len, PAD);
    segments.resize(l.seq_len, SEG_PAD);
    positions.resize(l.seq_len, 0);
    players.resize(l.seq_len, 0);

    let mut status = vec![0u8; l.seq_len];
    let top = k.top_cards();
    for i in l.hand_start..l.hand_start + 10 {
        let c = canonical(Card::from_index(tokens[i] - l.card_base), trump); // back to the real card
        status[i] = if played_by_me.contains(c) {
            ST_PLAYED
        } else if top.contains(c) {
            ST_TOP
        } else {
            ST_IN_HAND
        };
    }
    if let Some(owner) = trick_owner(obs) {
        for (i, &(seat, _)) in obs.plays.iter().enumerate().skip(open_start) {
            if seat == owner {
                status[l.history_start + i] = ST_HOLDS_TRICK;
            }
        }
    }
    Ok(Encoded {
        tokens,
        segments,
        positions,
        players,
        status,
        len,
    })
}

// ---------- network ----------

/// Weight file: b"SKATNET1" (input format 1) or b"SKATNET2" (format 2), 10 × u32 (d_model, n_heads, n_layers, d_ff, vocab, segments,
/// positions, players, status rows, tied), then the tensors in `Net::load` order, each as
/// u32 element count + little-endian f32 values (PyTorch layout, Linear weights (out, in)).
pub struct Net {
    /// Input format (1 = plain suit games, 2 = every game type with announcement flags).
    pub format: u32,
    d: usize,
    heads: usize,
    d_ff: usize,
    token: Vec<f32>,
    segment: Vec<f32>,
    position: Vec<f32>,
    player: Vec<f32>,
    status: Vec<f32>,
    embed_norm: (Vec<f32>, Vec<f32>),
    layers: Vec<Layer>,
    final_norm: (Vec<f32>, Vec<f32>),
    unembed: Vec<f32>, // (32, d)
}

struct Layer {
    norm1: (Vec<f32>, Vec<f32>),
    qkv_w: Vec<f32>,
    qkv_b: Vec<f32>,
    out_w: Vec<f32>,
    out_b: Vec<f32>,
    norm2: (Vec<f32>, Vec<f32>),
    ff1_w: Vec<f32>,
    ff1_b: Vec<f32>,
    ff2_w: Vec<f32>,
    ff2_b: Vec<f32>,
}

struct Reader<'a> {
    b: &'a [u8],
    i: usize,
}

impl Reader<'_> {
    fn u32(&mut self) -> Result<u32, String> {
        let x = self
            .b
            .get(self.i..self.i + 4)
            .ok_or("weight file too short")?;
        self.i += 4;
        Ok(u32::from_le_bytes(x.try_into().unwrap()))
    }

    fn tensor(&mut self, n: usize) -> Result<Vec<f32>, String> {
        let got = self.u32()? as usize;
        if got != n {
            return Err(format!("tensor of {got} values, expected {n}"));
        }
        (0..n).map(|_| self.u32().map(f32::from_bits)).collect()
    }
}

impl Net {
    pub fn load(path: &str) -> Result<Net, String> {
        let bytes = std::fs::read(path).map_err(|e| format!("{path}: {e}"))?;
        Net::from_bytes(&bytes)
    }

    pub fn from_bytes(bytes: &[u8]) -> Result<Net, String> {
        // The magic names the input format: SKATNET1 = tokenizer.py, SKATNET2 = tokenizer2.py.
        let format = match bytes.get(..8) {
            Some(b"SKATNET1") => 1,
            Some(b"SKATNET2") => 2,
            _ => return Err("not a SKATNET1/SKATNET2 weight file".into()),
        };
        let l = layout(format);
        let mut r = Reader { b: bytes, i: 8 };
        let mut h = [0usize; 10];
        for x in h.iter_mut() {
            *x = r.u32()? as usize;
        }
        let [d, heads, n_layers, d_ff, vocab, n_seg, n_pos, n_players, n_status, tied] = h;
        if (vocab, n_seg, n_pos, n_players, n_status) != (l.vocab, 6, 31, 4, 5)
            || heads == 0
            || d % heads != 0
        {
            return Err(format!("unexpected network shape {h:?}"));
        }
        let norm = |r: &mut Reader| -> Result<(Vec<f32>, Vec<f32>), String> {
            Ok((r.tensor(d)?, r.tensor(d)?))
        };
        let token = r.tensor(vocab * d)?;
        let segment = r.tensor(n_seg * d)?;
        let position = r.tensor(n_pos * d)?;
        let player = r.tensor(n_players * d)?;
        let status = r.tensor(n_status * d)?;
        let embed_norm = norm(&mut r)?;
        let mut layers = Vec::new();
        for _ in 0..n_layers {
            layers.push(Layer {
                norm1: norm(&mut r)?,
                qkv_w: r.tensor(3 * d * d)?,
                qkv_b: r.tensor(3 * d)?,
                out_w: r.tensor(d * d)?,
                out_b: r.tensor(d)?,
                norm2: norm(&mut r)?,
                ff1_w: r.tensor(d_ff * d)?,
                ff1_b: r.tensor(d_ff)?,
                ff2_w: r.tensor(d * d_ff)?,
                ff2_b: r.tensor(d)?,
            });
        }
        let final_norm = norm(&mut r)?;
        let unembed = if tied == 1 {
            let base = l.card_base as usize;
            token[base * d..(base + 32) * d].to_vec()
        } else {
            r.tensor(32 * d)?
        };
        if r.i != bytes.len() {
            return Err("trailing bytes in weight file".into());
        }
        Ok(Net {
            format,
            d,
            heads,
            d_ff,
            token,
            segment,
            position,
            player,
            status,
            embed_norm,
            layers,
            final_norm,
            unembed,
        })
    }

    /// 32 logits in canonical card order (before masking).
    pub fn logits(&self, e: &Encoded) -> Vec<f32> {
        let (d, n) = (self.d, e.len);
        let mut x = vec![0f32; n * d];
        for t in 0..n {
            let row = &mut x[t * d..(t + 1) * d];
            for (table, id) in [
                (&self.token, e.tokens[t]),
                (&self.segment, e.segments[t]),
                (&self.position, e.positions[t]),
                (&self.player, e.players[t]),
                (&self.status, e.status[t]),
            ] {
                let src = &table[id as usize * d..(id as usize + 1) * d];
                row.iter_mut().zip(src).for_each(|(a, b)| *a += b);
            }
            layer_norm(row, &self.embed_norm);
        }
        // Padding is never attended to, so only the n real tokens are computed.
        let dh = d / self.heads;
        let scale = 1.0 / (dh as f32).sqrt();
        let mut h = vec![0f32; n * d];
        let mut qkv = vec![0f32; n * 3 * d];
        let mut y = vec![0f32; n * d];
        let mut ff = vec![0f32; self.d_ff];
        let mut scores = vec![0f32; n];
        for l in &self.layers {
            h.copy_from_slice(&x);
            for t in 0..n {
                layer_norm(&mut h[t * d..(t + 1) * d], &l.norm1);
                linear(
                    &h[t * d..(t + 1) * d],
                    &l.qkv_w,
                    &l.qkv_b,
                    &mut qkv[t * 3 * d..(t + 1) * 3 * d],
                );
            }
            for head in 0..self.heads {
                let off = head * dh;
                for i in 0..n {
                    let q = &qkv[i * 3 * d + off..i * 3 * d + off + dh];
                    let mut max = f32::NEG_INFINITY;
                    for (j, s) in scores.iter_mut().enumerate() {
                        let k = &qkv[j * 3 * d + d + off..j * 3 * d + d + off + dh];
                        *s = dot(q, k) * scale;
                        max = max.max(*s);
                    }
                    let mut sum = 0.0;
                    for s in scores.iter_mut() {
                        *s = (*s - max).exp();
                        sum += *s;
                    }
                    let out = &mut y[i * d + off..i * d + off + dh];
                    out.fill(0.0);
                    for (j, s) in scores.iter().enumerate() {
                        let v = &qkv[j * 3 * d + 2 * d + off..j * 3 * d + 2 * d + off + dh];
                        let w = s / sum;
                        out.iter_mut().zip(v).for_each(|(o, v)| *o += w * v);
                    }
                }
            }
            for t in 0..n {
                let mut a = vec![0f32; d];
                linear(&y[t * d..(t + 1) * d], &l.out_w, &l.out_b, &mut a);
                let row = &mut x[t * d..(t + 1) * d];
                row.iter_mut().zip(&a).for_each(|(r, a)| *r += a);
                let mut z = row.to_vec();
                layer_norm(&mut z, &l.norm2);
                linear(&z, &l.ff1_w, &l.ff1_b, &mut ff);
                ff.iter_mut().for_each(|v| *v = gelu(*v));
                let mut o = vec![0f32; d];
                linear(&ff, &l.ff2_w, &l.ff2_b, &mut o);
                row.iter_mut().zip(&o).for_each(|(r, o)| *r += o);
            }
        }
        let mut cls = x[..d].to_vec();
        layer_norm(&mut cls, &self.final_norm);
        (0..32)
            .map(|c| dot(&cls, &self.unembed[c * d..(c + 1) * d]))
            .collect()
    }

    /// The card the network plays (greedy), and the 32 logits.
    pub fn decide(&self, obs: &Observation, ann: Announced) -> Result<(Card, Vec<f32>), String> {
        let trump = trump_of(obs, ann, self.format)?;
        let e = encode(obs, ann, self.format)?;
        let logits = self.logits(&e);
        let mut best: Option<(f32, Card)> = None;
        for c in obs.legal_moves.iter() {
            let i = canonical(c, trump).index() as usize;
            if best.is_none_or(|(b, _)| logits[i] > b) {
                best = Some((logits[i], c));
            }
        }
        best.map(|(_, c)| (c, logits))
            .ok_or_else(|| "no legal card".into())
    }
}

fn dot(a: &[f32], b: &[f32]) -> f32 {
    a.iter().zip(b).map(|(x, y)| x * y).sum()
}

/// out = W x + b with W in PyTorch layout (out, in).
fn linear(x: &[f32], w: &[f32], b: &[f32], out: &mut [f32]) {
    let n_in = x.len();
    for (o, (dst, bias)) in out.iter_mut().zip(b).enumerate() {
        *dst = bias + dot(&w[o * n_in..(o + 1) * n_in], x);
    }
}

fn layer_norm(x: &mut [f32], (g, b): &(Vec<f32>, Vec<f32>)) {
    let n = x.len() as f32;
    let mean = x.iter().sum::<f32>() / n;
    let var = x.iter().map(|v| (v - mean) * (v - mean)).sum::<f32>() / n;
    let inv = 1.0 / (var + 1e-5).sqrt();
    for ((v, g), b) in x.iter_mut().zip(g).zip(b) {
        *v = (*v - mean) * inv * g + b;
    }
}

/// Exact GELU (PyTorch's default): x · Φ(x) = 0.5 x (1 + erf(x / √2)).
fn gelu(x: f32) -> f32 {
    0.5 * x * (1.0 + erf(x as f64 / std::f64::consts::SQRT_2) as f32)
}

/// erf with |error| < 1.2e-7 (Numerical Recipes' erfc via Chebyshev fit).
fn erf(x: f64) -> f64 {
    let z = x.abs();
    let t = 1.0 / (1.0 + 0.5 * z);
    let r = t
        * (-z * z - 1.26551223
            + t * (1.00002368
                + t * (0.37409196
                    + t * (0.09678418
                        + t * (-0.18628806
                            + t * (0.27886807
                                + t * (-1.13520398
                                    + t * (1.48851587 + t * (-0.82215223 + t * 0.17087277)))))))))
            .exp();
    if x >= 0.0 {
        1.0 - r
    } else {
        r - 1.0
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn canonical_is_a_swap() {
        for i in 0..32 {
            let c = Card::from_index(i);
            for t in Suit::ALL {
                assert_eq!(canonical(canonical(c, t), t), c);
            }
        }
        let h10: Card = "H10".parse().unwrap();
        assert_eq!(canonical(h10, Suit::Hearts).ascii(), "C10");
        assert_eq!(canonical("CA".parse().unwrap(), Suit::Hearts).ascii(), "HA");
        assert_eq!(canonical("HJ".parse().unwrap(), Suit::Hearts).ascii(), "HJ");
    }

    #[test]
    fn erf_is_accurate() {
        for (x, want) in [
            (0.0, 0.0),
            (0.5, 0.520_499_877_8),
            (1.0, 0.842_700_792_9),
            (-2.0, -0.995_322_265_0),
        ] {
            assert!((erf(x) - want).abs() < 2e-7, "erf({x})");
        }
    }
}
