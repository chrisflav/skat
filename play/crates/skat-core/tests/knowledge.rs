use skat_core::*;

fn c(s: &str) -> Card {
    s.parse().unwrap()
}

fn cs(s: &str) -> CardSet {
    s.parse().unwrap()
}

const CLUBS: EffSuit = EffSuit::Plain(Suit::Clubs);

/// Hearts Hand game, Rearhand declares. Nobody knows the Skat (♣7 ♦Q).
fn hearts_game() -> GameState {
    let deal = Deal {
        hands: [
            cs("CA C10 CK S7 S8 S9 H7 H8 D7 D8"),
            cs("CQ C9 SA S10 SK HA H10 D9 D10 DK"),
            cs("CJ SJ HJ DJ HK HQ H9 C8 SQ DA"),
        ],
        skat: cs("C7 DQ"),
    };
    GameState::new(
        &deal,
        Position::Rearhand,
        Contract::new(GameType::Suit(Suit::Hearts), true),
        None,
    )
    .unwrap()
}

fn play(g: &mut GameState, cards: &str) {
    for card in cards.split_whitespace() {
        g.play(c(card)).unwrap();
    }
}

#[test]
fn effective_suits_and_ranking() {
    let hearts = GameType::Suit(Suit::Hearts);
    assert_eq!(hearts.effective_suit(c("CJ")), EffSuit::Trump);
    assert_eq!(hearts.effective_suit(c("H7")), EffSuit::Trump);
    assert_eq!(hearts.effective_suit(c("C7")), CLUBS);
    assert_eq!(hearts.cards_of(CLUBS), cs("CA C10 CK CQ C9 C8 C7"));
    assert_eq!(hearts.stronger_in_suit(c("CK")), cs("CA C10"));
    assert_eq!(hearts.stronger_in_suit(c("HA")), cs("CJ SJ HJ DJ"));
    assert_eq!(
        hearts.weaker_in_suit(c("HJ")),
        cs("DJ HA H10 HK HQ H9 H8 H7")
    );
    assert_eq!(hearts.highest(cs("H7 HA DJ")), Some(c("DJ")));
    assert_eq!(hearts.effective_suits().len(), 4);
    assert_eq!(GameType::Grand.effective_suits().len(), 5);
    assert_eq!(GameType::Null.effective_suits().len(), 4);
    assert_eq!(GameType::Null.stronger_in_suit(c("CJ")), cs("CQ CK CA"));
}

#[test]
fn top_cards_after_first_trick() {
    let mut g = hearts_game();
    play(&mut g, "CA C9 C8");
    let k = g.knowledge(Position::Forehand);
    assert_eq!(k.top_cards(), cs("C10 CK")); // ♣A is gone, and I hold ♣10 myself
    assert_eq!(k.defender_points(), 11);
}

#[test]
fn shown_void_and_card_tracking() {
    let mut g = hearts_game();
    play(&mut g, "CA C9 C8  C10 CQ H9");
    let k = g.knowledge(Position::Forehand);

    // Rearhand trumped a club, so everyone knows they have no clubs left.
    assert!(k.shown_void(Position::Rearhand, CLUBS));
    assert!(k.is_void(Position::Rearhand, CLUBS));
    assert!(!k.shown_void(Position::Middlehand, CLUBS));

    // Only ♣7 is unaccounted for: it's with Middlehand or in the Skat.
    assert_eq!(k.unseen_in(CLUBS), cs("C7"));
    assert!(!k.possible(Position::Rearhand).contains(c("C7")));
    assert!(k.possible(Position::Middlehand).contains(c("C7")));
    assert!(k.possible_skat().contains(c("C7")));

    assert_eq!(k.top_cards(), cs("CK"));
    assert_eq!(k.declarer_points(), 13);
    assert_eq!(k.defender_points(), 11);
    assert_eq!(k.partner(), Some(Position::Middlehand));
    assert_eq!(k.cards_left(Position::Rearhand), 8);
}

#[test]
fn declarer_view_and_current_trick() {
    let mut g = hearts_game();
    play(&mut g, "CA C9 C8  C10 CQ H9  CJ H7 H10");
    let k = g.knowledge(Position::Rearhand);
    assert!(k.is_declarer());
    assert_eq!(k.partner(), None);
    // ♣J is played, so my other Jacks are top. ♥A is still out, so ♥K isn't.
    assert_eq!(k.top_cards(), cs("SJ HJ DJ DA"));
    assert!(!k.skat_known()); // Hand game

    play(&mut g, "SJ H8");
    let k = g.knowledge(Position::Middlehand);
    assert_eq!(k.lead_suit(), Some(EffSuit::Trump));
    assert_eq!(k.current_winner(), Some((Position::Rearhand, c("SJ"))));
    assert_eq!(k.current_trick_points(), 2);
    // Middlehand must follow trump with ♥A: it's its only trump left.
    assert_eq!(g.legal_moves(), cs("HA"));
}

/// Every deduction must agree with the true hidden hands, for every player at every step.
#[test]
fn deductions_are_sound() {
    let mut rng = Rng::new(777);
    let mut opponent_cards_deduced = 0u64;
    let mut skat_deduced = 0u64;
    for seed in 0..1500u64 {
        let deal = Deal::from_seed(seed);
        let mut setup = heuristic_setup(&deal);
        match seed % 4 {
            1 => {
                setup.contract.hand = true;
                setup.discard = None;
            }
            2 => {
                setup.contract = Contract::new(GameType::Null, seed % 8 == 2);
                if setup.contract.hand {
                    setup.discard = None;
                }
            }
            _ => {}
        }
        let mut g = setup.start(&deal).unwrap();
        loop {
            for me in Position::ALL {
                let k = g.knowledge(me);
                let gt = g.contract().game_type;
                assert_eq!(k.hand(), g.hand(me));
                assert!(g.skat().is_subset(k.possible_skat()));
                if k.skat_known() {
                    assert_eq!(k.possible_skat(), g.skat());
                    if me != g.declarer() || g.contract().hand {
                        skat_deduced += 1;
                    }
                }
                for p in Position::ALL {
                    assert!(g.hand(p).is_subset(k.possible(p)), "seed {seed}");
                    assert!(k.known_cards(p).is_subset(g.hand(p)), "seed {seed}");
                    assert_eq!(k.cards_left(p), g.hand(p).len());
                    if p != me {
                        opponent_cards_deduced += k.known_cards(p).len() as u64;
                    }
                    for &s in &gt.effective_suits() {
                        if k.is_void(p, s) {
                            assert!(g.hand(p).is_disjoint(gt.cards_of(s)));
                        }
                    }
                }
                let [a, b] = k.others();
                for card in k.top_cards() {
                    let beaten_by = gt.stronger_in_suit(card) & (g.hand(a) | g.hand(b));
                    assert!(beaten_by.is_empty(), "seed {seed}: {card} is not top");
                }
                assert_eq!(k.declarer_points(), g.declarer_trick_points());
                assert_eq!(k.defender_points(), g.defender_trick_points());
            }
            if g.is_terminal() {
                break;
            }
            let card = rng.choose(g.legal_moves()).unwrap();
            g.play(card).unwrap();
        }
    }
    // The hand-size reasoning really fires.
    assert!(opponent_cards_deduced > 0);
    assert!(skat_deduced > 0);
}
