use skat_core::*;

fn cs(s: &str) -> CardSet {
    s.parse().unwrap()
}

fn c(s: &str) -> Card {
    s.parse().unwrap()
}

/// A Hand game where Forehand gets `fh`, and the remaining cards are dealt in order.
fn deal_with_forehand(fh: &str) -> Deal {
    let fh = cs(fh);
    let rest = (CardSet::ALL - fh).to_vec();
    let set = |r: std::ops::Range<usize>| rest[r].iter().copied().collect::<CardSet>();
    Deal {
        hands: [fh, set(0..10), set(10..20)],
        skat: set(20..22),
    }
}

fn first_lead(deal: &Deal, declarer: Position, game: GameType) -> Card {
    let g = GameState::new(deal, declarer, Contract::new(game, true), None).unwrap();
    RuleBot::decide(&g.observation(Position::Forehand))
}

const DIAMONDS: GameType = GameType::Suit(Suit::Diamonds);

#[test]
fn freund_kurz_feind_lang() {
    // No Aces to cash. Side suits: ♠ long (4), ♣ medium (2), ♥ short (1). Trumps ♦7 ♦8 ♦9.
    let deal = deal_with_forehand("SQ S9 S8 S7 CK C9 H9 D7 D8 D9");

    // Declarer sits in the middle (Middlehand): "Feind lang", lead the long suit, lowest card.
    assert_eq!(first_lead(&deal, Position::Middlehand, DIAMONDS), c("S7"));

    // Partner sits in the middle (declarer is Rearhand): "Freund kurz", lead the short suit.
    assert_eq!(first_lead(&deal, Position::Rearhand, DIAMONDS), c("H9"));
}

#[test]
fn defender_cashes_aces_first() {
    let deal = deal_with_forehand("CA C9 S9 S8 S7 H9 H8 D7 D8 D9");
    assert_eq!(first_lead(&deal, Position::Middlehand, DIAMONDS), c("CA"));
}

#[test]
fn declarer_draws_trumps_with_top_jack() {
    // No side Ace to cash first: draw trumps with the top Jack.
    let deal = deal_with_forehand("CJ SJ DA D10 D7 CK SK H7 H8 S7");
    assert_eq!(first_lead(&deal, Position::Forehand, DIAMONDS), c("CJ"));
}

#[test]
fn declarer_cashes_side_ace_in_first_round() {
    // ♣A (6 clubs out) and ♠A (5 spades out): cash the Ace of the suit with more cards out.
    let deal = deal_with_forehand("CJ SJ DA D10 D7 CA SA H7 H8 S7");
    assert_eq!(first_lead(&deal, Position::Forehand, DIAMONDS), c("CA"));
    // Version 1 drew trumps first.
    let g = GameState::new(
        &deal,
        Position::Forehand,
        Contract::new(DIAMONDS, true),
        None,
    )
    .unwrap();
    let v1 = RuleBot::decide_traced_with(&g.observation(Position::Forehand), RuleBotConfig::V1);
    assert_eq!(v1.card, c("CJ"));
}

#[test]
fn never_throws_away_an_ace_or_ten_when_a_cheaper_card_is_left() {
    // Property over many games: whenever the bot "throws away" a card (action `cheapest`),
    // it is an Ace or Ten only if every legal card is an Ace or Ten.
    let mut checked = 0;
    for seed in 0..3000 {
        let deal = Deal::from_seed(seed);
        let mut g = heuristic_setup(&deal).start(&deal).unwrap();
        while !g.is_terminal() {
            let p = g.to_move();
            let obs = g.observation(p);
            let d = RuleBot::decide_traced(&obs);
            if d.steps.last().unwrap().node == "cheapest" && d.card.points() >= 10 {
                assert!(
                    obs.legal_moves.iter().all(|c| c.points() >= 10),
                    "seed {seed}: threw {} although {} was legal",
                    d.card,
                    obs.legal_moves
                );
            }
            checked += (d.steps.last().unwrap().node == "cheapest") as u32;
            g.play(d.card).unwrap();
        }
    }
    assert!(checked > 1000);
}

#[test]
fn trumps_with_the_weakest_winner_and_keeps_jacks() {
    // Clubs game, declarer Rearhand holds only two trumps, ♦B and ♣D, and no hearts.
    // Forehand leads ♥K, Middlehand follows ♥7 (4 points in the trick). Both trumps win:
    // trump with ♣D (weaker) and keep the Jack. Version 1 took ♦B (fewer points).
    let deal = Deal {
        hands: [
            cs("HK HA H10 S7 S8 S9 D7 D8 D9 C7"),
            cs("H7 H8 H9 HQ C8 C9 CA C10 CK SJ"),
            cs("DJ CQ SA S10 SK SQ DA DK DQ D10"),
        ],
        skat: cs("CJ HJ"),
    };
    let clubs = GameType::Suit(Suit::Clubs);
    let mut g =
        GameState::new(&deal, Position::Rearhand, Contract::new(clubs, true), None).unwrap();
    g.play(c("HK")).unwrap();
    g.play(c("H7")).unwrap();
    let obs = g.observation(Position::Rearhand);
    let v2 = RuleBot::decide_traced(&obs);
    assert_eq!((v2.card, v2.steps.last().unwrap().node), (c("CQ"), "ruff"));
    let v1 = RuleBot::decide_traced_with(&obs, RuleBotConfig::V1);
    assert_eq!(v1.card, c("DJ"));
}

#[test]
fn v4_declarer_ruffs_with_the_trump_ten() {
    // Clubs game, declarer Rearhand with ♦B, ♣10 and ♣D as trumps and no hearts.
    // Forehand leads ♥K, Middlehand follows ♥7. V3 ruffs with the weakest trump (♣D);
    // V4 ruffs with the ♣10 and brings its 10 points home.
    let deal = Deal {
        hands: [
            cs("HK HA H10 S7 S8 S9 D7 D8 D9 C7"),
            cs("H7 H8 H9 HQ C8 C9 CA CK SJ SA"),
            cs("DJ CQ C10 S10 SK SQ DA DK DQ D10"),
        ],
        skat: cs("CJ HJ"),
    };
    let clubs = GameType::Suit(Suit::Clubs);
    let mut g =
        GameState::new(&deal, Position::Rearhand, Contract::new(clubs, true), None).unwrap();
    g.play(c("HK")).unwrap();
    g.play(c("H7")).unwrap();
    let obs = g.observation(Position::Rearhand);
    assert_eq!(
        RuleBot::decide_traced_with(&obs, RuleBotConfig::V3).card,
        c("CQ")
    );
    let v4 = RuleBot::decide_traced_with(&obs, RuleBotConfig::V4);
    assert_eq!((v4.card, v4.steps.last().unwrap().node), (c("C10"), "ruff"));
}

#[test]
fn strict_defender_does_not_cash_a_doubtful_ace() {
    // Diamonds game, declarer Middlehand (picked up the Skat). Forehand leads to the first
    // trick with ♣A ♣K ♣D ♣9 ♣8: only ♣10 and ♣7 are out, so the declarer is void in clubs
    // in many worlds. V4 cashes the Ace blindly in the first round; with the stricter rule
    // (no blind cash, cash only what holds in ≥ 95% of the sampled worlds) it does not.
    let deal = deal_with_forehand("CA CK CQ C9 C8 S9 S8 H9 D7 D8");
    let dis = (deal.hands[1] | deal.skat)
        .iter()
        .filter(|&c| !DIAMONDS.trumps().contains(c))
        .take(2)
        .collect::<CardSet>();
    let g = GameState::new(
        &deal,
        Position::Middlehand,
        Contract::new(DIAMONDS, false),
        Some(dis),
    )
    .unwrap();
    let obs = g.observation(Position::Forehand);
    assert_eq!(
        RuleBot::decide_traced_with(&obs, RuleBotConfig::V4).card,
        c("CA")
    );
    let strict = RuleBotConfig {
        defender_blind_cash: false,
        defender_cash_pct: Some(95),
        ..RuleBotConfig::V4
    };
    let d = RuleBot::decide_traced_with(&obs, strict);
    assert_ne!(d.card, c("CA"));
    let cash = d.steps.iter().find(|s| s.node == "e_cash").unwrap();
    assert_eq!(cash.answer, Some(false));
}

#[test]
fn every_version_traces_valid_paths() {
    for config in [RuleBotConfig::V1, RuleBotConfig::V3, RuleBotConfig::V4] {
        for seed in 0..300u64 {
            let deal = Deal::from_seed(seed);
            let game = heuristic_setup(&deal).start(&deal).unwrap();
            play_out(game, |_, obs| {
                let d = RuleBot::decide_traced_with(obs, config);
                assert_eq!(d.steps[0].node, skat_core::rule_bot::ROOT);
                for w in d.steps.windows(2) {
                    let node = skat_core::rule_bot::tree_node(w[0].node).unwrap();
                    let next = if w[0].answer.unwrap() {
                        node.yes
                    } else {
                        node.no
                    };
                    assert_eq!(
                        next,
                        Some(w[1].node),
                        "{config:?}: bad edge from {}",
                        node.id
                    );
                }
                d.card
            })
            .unwrap();
        }
    }
}

#[test]
fn defender_does_not_smear_when_partner_could_be_trumped() {
    // Spades game, declarer Rearhand. Forehand leads ♥A (top, first round of hearts).
    let deal = Deal {
        hands: [
            cs("HA H9 C7 C8 C9 D7 D8 D9 SJ S7"),
            cs("HK H7 CA C10 CK DA D10 DK DQ S8"),
            cs("HJ H10 H8 HQ CQ CJ DJ SA S10 SK"),
        ],
        skat: cs("SQ S9"),
    };
    let mut g = GameState::new(
        &deal,
        Position::Rearhand,
        Contract::new(GameType::Suit(Suit::Spades), true),
        None,
    )
    .unwrap();
    // Forehand leads ♥A.
    let lead = RuleBot::decide(&g.observation(Position::Forehand));
    assert_eq!(lead, c("HA"));
    g.play(lead).unwrap();
    // Middlehand: partner leads the top heart, but the declarer plays after and could
    // trump if void, so it is not secure: play cheap (♥7).
    assert_eq!(
        RuleBot::decide(&g.observation(Position::Middlehand)),
        c("H7")
    );
    g.play(c("H7")).unwrap();
    // Rearhand (declarer) must follow hearts and can't win: plays cheapest heart.
    assert_eq!(RuleBot::decide(&g.observation(Position::Rearhand)), c("H8"));
}

#[test]
fn defender_smears_when_last_and_partner_wins() {
    // Spades game, declarer Forehand leads ♥7; Middlehand wins with ♥A; Rearhand is void
    // in hearts and should throw its most valuable non-trump (♣A) on the partner's trick.
    let deal = Deal {
        hands: [
            cs("H7 H8 SJ CJ S7 S8 D7 D8 D9 C7"),
            cs("HA H9 HK HQ C8 C9 D10 DK DQ S9"),
            cs("CA C10 CK CQ DA DJ HJ S10 SK SQ"),
        ],
        skat: cs("SA H10"),
    };
    let mut g = GameState::new(
        &deal,
        Position::Forehand,
        Contract::new(GameType::Suit(Suit::Spades), true),
        None,
    )
    .unwrap();
    g.play(c("H7")).unwrap();
    g.play(c("HA")).unwrap();
    assert_eq!(RuleBot::decide(&g.observation(Position::Rearhand)), c("CA"));
}

#[test]
fn bot_is_legal_and_deterministic() {
    for seed in 0..1000u64 {
        let deal = Deal::from_seed(seed);
        let game = heuristic_setup(&deal).start(&deal).unwrap();
        let a = play_out(game, |_, obs| RuleBot::decide(obs)).expect("legal");
        let b = play_out(game, |_, obs| RuleBot::decide(obs)).expect("legal");
        assert_eq!(a, b);
    }
}

/// Mean declarer score and win rate over the same deals.
fn evaluate_roles(rule_decl: bool, rule_def: bool, n: u64) -> (f64, f64) {
    let (mut score, mut wins) = (0.0, 0.0);
    for seed in 0..n {
        let deal = Deal::from_seed(seed);
        let game = heuristic_setup(&deal).start(&deal).unwrap();
        let mut rd = RandomAgent::new(seed);
        let mut rf = RandomAgent::new(!seed);
        let (mut b1, mut b2) = (RuleBot::new(), RuleBot::new());
        let decl: &mut dyn Agent = if rule_decl { &mut b1 } else { &mut rd };
        let def: &mut dyn Agent = if rule_def { &mut b2 } else { &mut rf };
        let r = play_roles(game, decl, def).unwrap().result().unwrap();
        score += r.declarer_score as f64;
        wins += r.declarer_won as u8 as f64;
    }
    (score / n as f64, wins / n as f64)
}

#[test]
fn rule_bot_beats_random() {
    let n = 3000;
    let (rr_score, rr_wins) = evaluate_roles(false, false, n);
    let (br_score, br_wins) = evaluate_roles(true, false, n);
    let (rb_score, rb_wins) = evaluate_roles(false, true, n);
    // As declarer, the bot wins more than a random declarer does.
    assert!(br_wins > rr_wins + 0.05, "{br_wins} vs {rr_wins}");
    assert!(br_score > rr_score);
    // As defenders, the bots beat a random declarer more often than random defenders do.
    assert!(rb_wins < rr_wins - 0.05, "{rb_wins} vs {rr_wins}");
    assert!(rb_score < rr_score);
}

/// Every decision is a valid path through the tree: it starts at the root, follows the
/// yes/no edge matching each answer, and ends at an action that names the played card.
#[test]
fn traces_are_valid_paths_and_cover_the_tree() {
    use std::collections::HashSet;
    let mut visited: HashSet<&str> = HashSet::new();
    for seed in 0..3000u64 {
        let deal = Deal::from_seed(seed);
        let mut setup = heuristic_setup(&deal);
        if seed % 50 == 0 {
            setup.contract.game_type = GameType::Grand;
        }
        let game = setup.start(&deal).unwrap();
        play_out(game, |_, obs| {
            let d = RuleBot::decide_traced(obs);
            assert_eq!(d.steps[0].node, skat_core::rule_bot::ROOT);
            for w in d.steps.windows(2) {
                let node = skat_core::rule_bot::tree_node(w[0].node).unwrap();
                let next = match w[0].answer {
                    Some(true) => node.yes,
                    Some(false) => node.no,
                    None => panic!("action {} is not the last step", node.id),
                };
                assert_eq!(next, Some(w[1].node), "bad edge from {}", node.id);
            }
            let last = d.steps.last().unwrap();
            assert!(skat_core::rule_bot::tree_node(last.node)
                .unwrap()
                .is_action());
            assert_eq!(last.answer, None);
            assert_eq!(d.card, RuleBot::decide(obs));
            visited.extend(d.steps.iter().map(|s| s.node));
            d.card
        })
        .unwrap();
    }
    // Every node is reachable in practice.
    let unvisited: Vec<&str> = DECISION_TREE
        .iter()
        .map(|n| n.id)
        .filter(|id| !visited.contains(id))
        .collect();
    assert!(unvisited.is_empty(), "never visited: {unvisited:?}");
    // Every edge points to an existing node, and ids are unique.
    let ids: HashSet<&str> = DECISION_TREE.iter().map(|n| n.id).collect();
    assert_eq!(ids.len(), DECISION_TREE.len());
    for n in DECISION_TREE {
        assert_eq!(n.yes.is_some(), n.no.is_some());
        for e in [n.yes, n.no].into_iter().flatten() {
            assert!(ids.contains(e), "{} -> {e} missing", n.id);
        }
    }
}

#[test]
fn display_order() {
    let spades = GameType::Suit(Suit::Spades);
    let sorted = spades.sort_for_display(cs("D7 SA HJ CJ C10 S7 HA CA"));
    let s: Vec<String> = sorted.iter().map(|c| c.ascii()).collect();
    assert_eq!(s, ["CJ", "HJ", "SA", "S7", "CA", "C10", "HA", "D7"]);
}
