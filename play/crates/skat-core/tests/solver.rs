//! The ported open-hand solver against an independent brute-force minimax.

use skat_core::solver::{
    at_least, exact_points, outcome, takes_trick, Outcome, SolverPosition, Table,
};
use skat_core::*;

/// A position reached by random play from a deal: `remaining` tricks left (counting the
/// current one), with `on_table` cards (0-2) already played to the current trick.
/// `None` if the game ended before (a Null game ends with the declarer's first trick).
fn try_endgame(
    deal: &Deal,
    declarer: Position,
    contract: Contract,
    discard: Option<CardSet>,
    seed: u64,
    remaining: usize,
    on_table: usize,
) -> Option<SolverPosition> {
    // fmt: skip
    let mut g = GameState::new(deal, declarer, contract, discard).unwrap();
    let mut rng = Rng::new(seed);
    let target = 3 * (10 - remaining) + on_table;
    for _ in 0..target {
        let c = rng.choose(g.legal_moves())?;
        g.play(c).unwrap();
    }
    if g.is_terminal() {
        return None;
    }
    let skat_points = if contract.game_type.is_null() {
        0
    } else {
        g.skat().points()
    };
    Some(SolverPosition {
        hands: [
            g.hand(Position::Forehand),
            g.hand(Position::Middlehand),
            g.hand(Position::Rearhand),
        ],
        leader: g.current_leader().index(),
        table: g.current_trick().to_vec(),
        declarer: g.declarer().index(),
        contract,
        declarer_points: g.declarer_trick_points() + skat_points,
        declarer_tricks: g.declarer_tricks(),
        defender_tricks: g.defender_tricks(),
    })
}

fn endgame(
    deal: &Deal,
    declarer: Position,
    contract: Contract,
    discard: Option<CardSet>,
    seed: u64,
    remaining: usize,
    on_table: usize,
) -> SolverPosition {
    // fmt: skip
    try_endgame(deal, declarer, contract, discard, seed, remaining, on_table)
        .expect("game still running")
}

fn heuristic_endgame(seed: u64, remaining: usize, on_table: usize) -> SolverPosition {
    let deal = Deal::from_seed(seed);
    let s = heuristic_setup(&deal);
    endgame(
        &deal,
        s.declarer,
        s.contract,
        s.discard,
        seed ^ 0x5eed,
        remaining,
        on_table,
    )
}

/// Card points the declarer takes from now on (incl. the cards on the table) under
/// perfect play: plain recursion over the engine's rules, no pruning.
fn bf_points(
    gt: GameType,
    hands: [CardSet; 3],
    leader: usize,
    table: &mut Vec<Card>,
    decl: usize,
) -> u32 {
    if table.len() == 3 {
        let cards = [table[0], table[1], table[2]];
        let w = (leader + gt.trick_winner(cards)) % 3;
        let pts: u32 = cards.iter().map(|c| c.points()).sum();
        let gain = if w == decl { pts } else { 0 };
        if (hands[0] | hands[1] | hands[2]).is_empty() {
            return gain;
        }
        let saved = std::mem::take(table);
        let v = gain + bf_points(gt, hands, w, table, decl);
        *table = saved;
        return v;
    }
    let mover = (leader + table.len()) % 3;
    let legal = gt.legal_moves(hands[mover], table.first().copied());
    let maximize = mover == decl;
    let mut best: Option<u32> = None;
    for c in legal {
        let mut h = hands;
        h[mover].remove(c);
        table.push(c);
        let v = bf_points(gt, h, leader, table, decl);
        table.pop();
        best = Some(match best {
            None => v,
            Some(b) if maximize => b.max(v),
            Some(b) => b.min(v),
        });
    }
    best.unwrap()
}

/// Null: can the defenders force the declarer to take a trick from now on?
fn bf_declarer_takes_trick(
    hands: [CardSet; 3],
    leader: usize,
    table: &mut Vec<Card>,
    decl: usize,
) -> bool {
    let gt = GameType::Null;
    if table.len() == 3 {
        let cards = [table[0], table[1], table[2]];
        let w = (leader + gt.trick_winner(cards)) % 3;
        if w == decl {
            return true;
        }
        if (hands[0] | hands[1] | hands[2]).is_empty() {
            return false;
        }
        let saved = std::mem::take(table);
        let v = bf_declarer_takes_trick(hands, w, table, decl);
        *table = saved;
        return v;
    }
    let mover = (leader + table.len()) % 3;
    let legal = gt.legal_moves(hands[mover], table.first().copied());
    let defenders = mover != decl;
    let mut any = false;
    let mut all = true;
    for c in legal {
        let mut h = hands;
        h[mover].remove(c);
        table.push(c);
        let v = bf_declarer_takes_trick(h, leader, table, decl);
        table.pop();
        any |= v;
        all &= v;
    }
    if defenders {
        any
    } else {
        all
    }
}

fn brute_force(p: &SolverPosition) -> u32 {
    let mut table = p.table.clone();
    p.declarer_points
        + bf_points(
            p.contract.game_type,
            p.hands,
            p.leader,
            &mut table,
            p.declarer,
        )
}

fn expected_outcome(points: u32) -> Outcome {
    if points >= 90 {
        Outcome::WonSchneider
    } else if points <= 30 {
        Outcome::LostSchneider
    } else if points >= 61 {
        Outcome::Won
    } else {
        Outcome::Lost
    }
}

/// Checks exact points, null-window thresholds and the outcome of a points-mode position.
fn check_points(p: &SolverPosition, tt: &mut Table) {
    let want = brute_force(p);
    assert_eq!(exact_points(p, tt), want, "exact_points of {p:?}");
    for t in [1, 31, 45, 61, 75, 90, want, want + 1] {
        assert_eq!(
            at_least(p, t, tt),
            want >= t,
            "at_least({t}) of {p:?} (value {want})"
        );
    }
    assert_eq!(
        outcome(p, tt),
        expected_outcome(want),
        "outcome of {p:?} (value {want})"
    );
}

#[test]
fn suit_endgames_match_brute_force() {
    let mut n = 0;
    for seed in 0..120u64 {
        let remaining = 2 + (seed % 3) as usize; // 2-4 tricks
        let on_table = (seed / 3 % 3) as usize; // 0-2 cards
        let p = heuristic_endgame(seed, remaining, on_table);
        let mut tt = Table::new(3 * remaining);
        check_points(&p, &mut tt);
        n += 1;
    }
    assert_eq!(n, 120);
}

#[test]
fn grand_endgames_match_brute_force() {
    for seed in 0..40u64 {
        let deal = Deal::from_seed(1000 + seed);
        let contract = Contract::new(GameType::Grand, true);
        let declarer = Position::from_index((seed % 3) as usize);
        let p = endgame(
            &deal,
            declarer,
            contract,
            None,
            seed,
            2 + (seed % 3) as usize,
            (seed % 3) as usize,
        );
        check_points(&p, &mut Table::new(12));
    }
}

#[test]
fn null_endgames_match_brute_force() {
    let (mut taken, mut checked) = (0, 0);
    for seed in 0..300u64 {
        let deal = Deal::from_seed(2000 + seed);
        let contract = Contract::new(GameType::Null, true);
        let declarer = Position::from_index((seed % 3) as usize);
        let remaining = 2 + (seed % 3) as usize;
        let Some(p) = try_endgame(
            &deal,
            declarer,
            contract,
            None,
            seed,
            remaining,
            (seed / 3 % 3) as usize,
        ) else {
            continue;
        };
        checked += 1;
        let mut table = p.table.clone();
        let want = p.declarer_tricks > 0
            || bf_declarer_takes_trick(p.hands, p.leader, &mut table, p.declarer);
        let mut tt = Table::new(12);
        assert_eq!(takes_trick(&p, &mut tt), want, "takes_trick of {p:?}");
        let o = outcome(&p, &mut tt);
        assert_eq!(
            o,
            if want { Outcome::Lost } else { Outcome::Won },
            "outcome of {p:?}"
        );
        taken += want as u32;
    }
    // Enough running games, and both answers occur.
    assert!(checked >= 20, "only {checked} Null positions");
    assert!(taken > 0 && taken < checked, "{taken} of {checked}");
}

#[test]
fn reused_table_gives_the_same_answers() {
    let positions: Vec<SolverPosition> = (0..80u64)
        .map(|seed| heuristic_endgame(500 + seed, 3 + (seed % 2) as usize, (seed % 3) as usize))
        .collect();
    let fresh: Vec<u32> = positions
        .iter()
        .map(|p| exact_points(p, &mut Table::new(12)))
        .collect();
    // One table for everything: 80 positions × 2 rounds = 160 reuses (clears after 64).
    let mut tt = Table::new(12);
    for round in 0..2 {
        for (p, &want) in positions.iter().zip(&fresh) {
            tt.reuse();
            assert_eq!(exact_points(p, &mut tt), want, "round {round}, {p:?}");
            tt.reuse();
            assert_eq!(at_least(p, 61, &mut tt), want >= 61);
        }
    }
}

#[test]
fn full_deal_outcome_agrees_with_threshold() {
    for seed in [3u64, 17] {
        let deal = Deal::from_seed(seed);
        let s = heuristic_setup(&deal);
        let p = endgame(&deal, s.declarer, s.contract, s.discard, seed, 10, 0);
        assert_eq!(p.hands.iter().map(|h| h.len()).sum::<u32>(), 30);
        let mut tt = Table::new(30);
        let o = outcome(&p, &mut tt);
        tt.reuse();
        let wins = at_least(&p, 61, &mut tt);
        assert_eq!(
            matches!(o, Outcome::Won | Outcome::WonSchneider),
            wins,
            "seed {seed}: {o:?}"
        );
        tt.reuse();
        let pts = exact_points(&p, &mut tt);
        assert_eq!(expected_outcome(pts), o, "seed {seed}: {pts} points");
    }
}
