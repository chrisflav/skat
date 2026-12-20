use skat_core::*;

fn c(s: &str) -> Card {
    s.parse().unwrap()
}

fn cs(s: &str) -> CardSet {
    s.parse().unwrap()
}

fn trick(game: GameType, s: &str) -> usize {
    let v = cs_ordered(s);
    game.trick_winner([v[0], v[1], v[2]])
}

/// Parses cards keeping their order (CardSet would lose it).
fn cs_ordered(s: &str) -> Vec<Card> {
    s.split_whitespace().map(c).collect()
}

const CLUBS: GameType = GameType::Suit(Suit::Clubs);
const SPADES: GameType = GameType::Suit(Suit::Spades);
const HEARTS: GameType = GameType::Suit(Suit::Hearts);
const DIAMONDS: GameType = GameType::Suit(Suit::Diamonds);

// ---------- cards ----------

#[test]
fn parse_and_format_cards() {
    assert_eq!(c("C10"), Card::new(Suit::Clubs, Rank::Ten));
    assert_eq!(c("ct"), Card::new(Suit::Clubs, Rank::Ten));
    assert_eq!(c("♣J"), Card::new(Suit::Clubs, Rank::Jack));
    assert_eq!(c("C10").to_string(), "♣10");
    assert!("X7".parse::<Card>().is_err());
    assert!("C1".parse::<Card>().is_err());
    assert!("CJ CJ".parse::<CardSet>().is_err());
    for card in CardSet::ALL {
        assert_eq!(card.ascii().parse::<Card>().unwrap(), card);
        assert_eq!(card.to_string().parse::<Card>().unwrap(), card);
    }
}

#[test]
fn deck_has_120_points() {
    assert_eq!(CardSet::ALL.len(), 32);
    assert_eq!(CardSet::ALL.points(), 120);
    assert_eq!(cs("CA C10 CK CQ CJ C9").points(), 30);
    let manual: u32 = CardSet::ALL.iter().map(|c| c.points()).sum();
    assert_eq!(manual, 120);
}

#[test]
fn card_set_operations() {
    let a = cs("CJ SA H7");
    assert_eq!(a.len(), 3);
    assert!(a.contains(c("SA")));
    assert_eq!(a - cs("SA"), cs("CJ H7"));
    assert_eq!(a & CardSet::JACKS, cs("CJ"));
    assert_eq!(CardSet::of_suit(Suit::Hearts).len(), 8);
    assert_eq!(a.iter().count(), 3);
}

// ---------- following suit ----------

#[test]
fn suit_game_jacks_are_trump_not_their_suit() {
    let hand = cs("CJ H7 SA S7 D10");
    // Hearts trump.
    assert_eq!(HEARTS.legal_moves(hand, Some(c("SK"))), cs("SA S7"));
    assert_eq!(HEARTS.legal_moves(hand, Some(c("SJ"))), cs("CJ H7"));
    assert_eq!(HEARTS.legal_moves(hand, Some(c("HA"))), cs("CJ H7"));
    assert_eq!(HEARTS.legal_moves(hand, Some(c("D7"))), cs("D10"));
    // ♣J is trump, so the player is void in clubs and may play anything.
    assert_eq!(HEARTS.legal_moves(hand, Some(c("C7"))), hand);
    assert_eq!(HEARTS.legal_moves(hand, None), hand);
}

#[test]
fn grand_only_jacks_are_trump() {
    assert_eq!(
        GameType::Grand.legal_moves(cs("CJ CA"), Some(c("C7"))),
        cs("CA")
    );
    assert_eq!(
        GameType::Grand.legal_moves(cs("CJ CA"), Some(c("HJ"))),
        cs("CJ")
    );
    assert_eq!(
        GameType::Grand.legal_moves(cs("CA S7"), Some(c("DJ"))),
        cs("CA S7")
    );
}

#[test]
fn null_jacks_belong_to_their_suit() {
    assert_eq!(
        GameType::Null.legal_moves(cs("CJ HA"), Some(c("C7"))),
        cs("CJ")
    );
    assert_eq!(
        GameType::Null.legal_moves(cs("CJ HA"), Some(c("HJ"))),
        cs("HA")
    );
}

// ---------- trick winners ----------

#[test]
fn suit_game_trick_winners() {
    assert_eq!(trick(SPADES, "SA CJ S10"), 1);
    assert_eq!(trick(SPADES, "H7 HA S7"), 2); // lowest trump beats ace
    assert_eq!(trick(SPADES, "HK HA DA"), 1); // off-suit ace doesn't count
    assert_eq!(trick(SPADES, "S7 SA DJ"), 2); // any jack beats the trump ace
    assert_eq!(trick(SPADES, "DJ HJ SJ"), 2);
    assert_eq!(trick(SPADES, "CJ SJ HJ"), 0);
    assert_eq!(trick(SPADES, "HK H10 HQ"), 1); // 10 beats K
    assert_eq!(trick(SPADES, "HQ H9 H8"), 0);
    assert_eq!(trick(CLUBS, "D7 D8 C7"), 2);
    assert_eq!(trick(DIAMONDS, "DA D10 DK"), 0);
}

#[test]
fn grand_trick_winners() {
    assert_eq!(trick(GameType::Grand, "SA S10 DJ"), 2);
    assert_eq!(trick(GameType::Grand, "HA CA C10"), 0);
    assert_eq!(trick(GameType::Grand, "S7 SK S10"), 2);
    assert_eq!(trick(GameType::Grand, "HJ CJ SJ"), 1);
}

#[test]
fn null_trick_winners() {
    assert_eq!(trick(GameType::Null, "H10 HJ H9"), 1); // J beats 10
    assert_eq!(trick(GameType::Null, "HA HK CA"), 0);
    assert_eq!(trick(GameType::Null, "H7 H8 H9"), 2);
    assert_eq!(trick(GameType::Null, "CJ C10 CQ"), 2); // Q > J > 10
}

// ---------- matadors and scoring ----------

#[test]
fn matadors_counting() {
    let m = |cards: &str, g| matadors(cs(cards), g).unwrap();
    assert_eq!(
        m("CJ SJ HJ", CLUBS),
        Matadors {
            with: true,
            count: 3
        }
    );
    assert_eq!(
        m("C10 C7", CLUBS),
        Matadors {
            with: false,
            count: 5
        }
    );
    assert_eq!(
        m("CJ SJ HJ DJ", GameType::Grand),
        Matadors {
            with: true,
            count: 4
        }
    );
    assert_eq!(
        m("SA S10", GameType::Grand),
        Matadors {
            with: false,
            count: 4
        }
    );
    assert_eq!(
        m("HJ", DIAMONDS),
        Matadors {
            with: false,
            count: 2
        }
    );
    let all_trumps = "CJ SJ HJ DJ HA H10 HK HQ H9 H8 H7";
    assert_eq!(
        m(all_trumps, HEARTS),
        Matadors {
            with: true,
            count: 11
        }
    );
    assert!(matadors(cs("CJ"), GameType::Null).is_none());
}

fn score(game: GameType, hand: bool, cards: &str, pts: u32, dt: u32, ft: u32) -> GameResult {
    evaluate(
        Contract::new(game, hand),
        Position::Forehand,
        cs(cards),
        pts,
        dt,
        ft,
    )
}

#[test]
fn game_values_and_seeger_fabian() {
    // Clubs with 2: 12 × (2 + 1) = 36.
    let r = score(CLUBS, false, "CJ SJ", 61, 5, 5);
    assert!(r.declarer_won);
    assert_eq!(r.game_value, 36);
    assert_eq!(r.declarer_score, 86);
    assert_eq!(r.score_for(Position::Middlehand), 0);

    // 60 points loses: −2 × 36 − 50, and each defender gets 40.
    let r = score(CLUBS, false, "CJ SJ", 60, 5, 5);
    assert!(!r.declarer_won);
    assert_eq!(r.declarer_score, -122);
    assert_eq!(r.score_for(Position::Rearhand), 40);

    // Schneider when the declarer gets 90.
    let r = score(CLUBS, false, "CJ SJ", 90, 8, 2);
    assert!(r.schneider && !r.schwarz);
    assert_eq!(r.game_value, 48);

    // The declarer is schneidered at 30 points: the game counts as schneider.
    let r = score(CLUBS, false, "CJ SJ", 30, 2, 8);
    assert!(!r.declarer_won && r.schneider);
    assert_eq!(r.declarer_score, -2 * 48 - 50);

    // Schwarz: all tricks.
    let r = score(CLUBS, false, "CJ SJ", 120, 10, 0);
    assert!(r.schneider && r.schwarz);
    assert_eq!(r.game_value, 60);

    // Grand Hand with 4, schneider: 24 × (4 + 1 + 1 + 1) = 168.
    let r = score(GameType::Grand, true, "CJ SJ HJ DJ", 95, 8, 2);
    assert_eq!(r.game_value, 168);

    // Diamonds without 2: 9 × 3 = 27.
    assert_eq!(score(DIAMONDS, false, "HJ", 70, 6, 4).game_value, 27);

    // Null 23, Null Hand 35.
    let r = score(GameType::Null, false, "", 10, 0, 10);
    assert!(r.declarer_won);
    assert_eq!(r.declarer_score, 73);
    let r = score(GameType::Null, true, "", 10, 1, 0);
    assert!(!r.declarer_won);
    assert_eq!(r.declarer_score, -120);
}

// ---------- game flow ----------

/// FH: all clubs + ♦7 ♦8, MH: all hearts + ♦9 ♦10, RH: all spades + ♦J ♦Q, Skat: ♦K ♦A.
fn fixed_deal() -> Deal {
    Deal {
        hands: [
            cs("C7 C8 C9 C10 CJ CQ CK CA D7 D8"),
            cs("H7 H8 H9 H10 HJ HQ HK HA D9 D10"),
            cs("S7 S8 S9 S10 SJ SQ SK SA DJ DQ"),
        ],
        skat: cs("DK DA"),
    }
}

#[test]
fn null_game_ends_when_declarer_takes_a_trick() {
    let mut g = GameState::new(
        &fixed_deal(),
        Position::Forehand,
        Contract::new(GameType::Null, true),
        None,
    )
    .unwrap();
    g.play(c("C7")).unwrap();
    g.play(c("H7")).unwrap();
    let t = g.play(c("S7")).unwrap().expect("trick complete");
    assert_eq!(t.winner, Position::Forehand);
    assert!(g.is_terminal());
    assert!(g.legal_moves().is_empty());
    assert_eq!(g.play(c("C8")), Err(PlayError::GameOver));
    let r = g.result().unwrap();
    assert!(!r.declarer_won);
    assert_eq!(r.declarer_score, -120);
}

#[test]
fn illegal_moves_are_rejected() {
    let mut g = GameState::new(
        &fixed_deal(),
        Position::Middlehand,
        Contract::new(GameType::Grand, true),
        None,
    )
    .unwrap();
    assert_eq!(g.to_move(), Position::Forehand);
    g.play(c("D7")).unwrap();
    assert_eq!(
        g.play(c("SA")),
        Err(PlayError::NotInHand {
            player: Position::Middlehand,
            card: c("SA")
        })
    );
    assert_eq!(
        g.play(c("H7")),
        Err(PlayError::MustFollowSuit {
            player: Position::Middlehand,
            card: c("H7")
        })
    );
    assert_eq!(g.legal_moves(), cs("D9 D10"));
    g.play(c("D10")).unwrap();
    assert_eq!(g.legal_moves(), cs("DQ")); // ♦J is trump in Grand
    let t = g.play(c("DQ")).unwrap().unwrap();
    assert_eq!(t.winner, Position::Middlehand);
    assert_eq!(g.to_move(), Position::Middlehand);
    assert_eq!(g.declarer_trick_points(), 13);
    assert_eq!(g.current_leader(), Position::Middlehand);
}

#[test]
fn setup_validation() {
    let deal = fixed_deal();
    let fh = Position::Forehand;
    let clubs = |hand| Contract::new(CLUBS, hand);
    assert_eq!(
        GameState::new(&deal, fh, clubs(true), Some(cs("D7 D8"))).unwrap_err(),
        SetupError::DiscardInHandGame
    );
    assert_eq!(
        GameState::new(&deal, fh, clubs(false), None).unwrap_err(),
        SetupError::MissingDiscard
    );
    assert!(matches!(
        GameState::new(&deal, fh, clubs(false), Some(cs("H7 D8"))),
        Err(SetupError::InvalidDiscard(_))
    ));
    assert!(matches!(
        GameState::new(&deal, fh, clubs(false), Some(cs("D7"))),
        Err(SetupError::InvalidDiscard(_))
    ));
    let mut bad = deal;
    bad.skat = cs("DK C7");
    assert!(matches!(
        GameState::new(&bad, fh, clubs(true), None),
        Err(SetupError::InvalidDeal(_))
    ));

    // Picking up the Skat and discarding ♦7 ♦8: the declarer keeps ♦K ♦A.
    let g = GameState::new(&deal, fh, clubs(false), Some(cs("D7 D8"))).unwrap();
    assert_eq!(g.hand(fh), cs("C7 C8 C9 C10 CJ CQ CK CA DK DA"));
    assert_eq!(g.skat(), cs("D7 D8"));
    assert_eq!(g.declarer_cards().len(), 12);
}

#[test]
fn observations_hide_private_information() {
    let deal = fixed_deal();
    let g = GameState::new(
        &deal,
        Position::Middlehand,
        Contract::new(HEARTS, false),
        Some(cs("D9 D10")),
    )
    .unwrap();
    let decl = g.observation(Position::Middlehand);
    assert_eq!(decl.skat, Some(cs("D9 D10")));
    assert_eq!(decl.hand, cs("H7 H8 H9 H10 HJ HQ HK HA DK DA"));
    assert!(decl.legal_moves.is_empty()); // Forehand is to move
    let fh = g.observation(Position::Forehand);
    assert_eq!(fh.skat, None);
    assert_eq!(fh.legal_moves, fh.hand);

    let hand_game = GameState::new(
        &deal,
        Position::Middlehand,
        Contract::new(HEARTS, true),
        None,
    )
    .unwrap();
    assert_eq!(hand_game.observation(Position::Middlehand).skat, None);
}

/// Plays random legal games and checks invariants that must always hold.
#[test]
fn random_games_keep_invariants() {
    let mut rng = Rng::new(12345);
    for seed in 0..3000u64 {
        let deal = Deal::from_seed(seed);
        deal.validate().unwrap();
        let mut setup = heuristic_setup(&deal);
        if seed % 5 == 0 {
            // Also cover Null and Hand games.
            setup = Setup {
                declarer: Position::from_index((seed % 3) as usize),
                contract: Contract::new(GameType::Null, true),
                discard: None,
            };
        }
        let mut g = setup.start(&deal).unwrap();
        while !g.is_terminal() {
            let legal = g.legal_moves();
            assert!(!legal.is_empty());
            assert!(legal.is_subset(g.hand(g.to_move())));
            let card = rng.choose(legal).unwrap();
            g.play(card).unwrap();
            assert!(g.played().contains(card));
        }
        let r = g.result().unwrap();
        assert_eq!(r.declarer_card_points + r.defender_card_points, 120);
        if setup.contract.game_type.is_null() {
            assert!(r.declarer_tricks <= 1);
            assert_eq!(r.declarer_won, r.declarer_tricks == 0);
        } else {
            assert_eq!(g.tricks_completed(), 10);
            assert_eq!(r.declarer_tricks + r.defender_tricks, 10);
            assert_eq!(g.played(), CardSet::ALL - g.skat());
            for p in Position::ALL {
                assert!(g.hand(p).is_empty());
            }
            assert_eq!(
                g.declarer_trick_points() + g.defender_trick_points() + g.skat().points(),
                120
            );
            assert_eq!(r.declarer_won, r.declarer_card_points >= 61);
        }
        // Tricks are consistent with the rules.
        for t in g.tricks() {
            let idx = setup.contract.game_type.trick_winner(t.cards);
            assert_eq!(t.winner, t.player_of(idx));
        }
    }
}

#[test]
fn deals_are_reproducible() {
    assert_eq!(Deal::from_seed(7), Deal::from_seed(7));
    assert_ne!(Deal::from_seed(7), Deal::from_seed(8));
    let mut a = Rng::new(99);
    let mut b = Rng::new(99);
    for _ in 0..100 {
        assert_eq!(a.next_u64(), b.next_u64());
    }
    for n in 1..50 {
        assert!(a.below(n) < n);
    }
}

#[test]
fn heuristic_setup_is_valid_and_deterministic() {
    for seed in 0..500u64 {
        let deal = Deal::from_seed(seed);
        let s = heuristic_setup(&deal);
        assert_eq!(s, heuristic_setup(&deal));
        assert!(!s.contract.hand);
        assert!(!s.contract.game_type.is_null());
        s.start(&deal).unwrap();
    }
}
