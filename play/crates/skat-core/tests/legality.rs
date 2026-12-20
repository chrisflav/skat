//! Checks the engine's move legality and trick winners against a deliberately naive
//! reference implementation of the rules, written independently of the engine
//! (no bitboards, no `follow_set`, no `strength`).

use skat_core::*;

/// Effective suit: 0..4 = printed suit (♦ ♥ ♠ ♣), 4 = trump.
fn ref_suit(game: GameType, card: Card) -> u8 {
    let jack = card.rank() == Rank::Jack;
    match game {
        GameType::Null => card.suit() as u8,
        GameType::Grand => {
            if jack {
                4
            } else {
                card.suit() as u8
            }
        }
        GameType::Suit(trump) => {
            if jack || card.suit() == trump {
                4
            } else {
                card.suit() as u8
            }
        }
    }
}

/// Order within an effective suit, lowest first.
fn ref_rank(game: GameType, card: Card) -> usize {
    use Rank::*;
    let order: &[Rank] = if game == GameType::Null {
        &[Seven, Eight, Nine, Ten, Jack, Queen, King, Ace]
    } else {
        &[Seven, Eight, Nine, Queen, King, Ten, Ace]
    };
    if game != GameType::Null && card.rank() == Jack {
        // Jacks above every other trump: ♦J < ♥J < ♠J < ♣J.
        let jacks = [Suit::Diamonds, Suit::Hearts, Suit::Spades, Suit::Clubs];
        return 100 + jacks.iter().position(|&s| s == card.suit()).unwrap();
    }
    order.iter().position(|&r| r == card.rank()).unwrap()
}

/// You must follow the led effective suit if you can. Otherwise any card is legal.
fn ref_legal(game: GameType, hand: CardSet, lead: Option<Card>) -> CardSet {
    let Some(lead) = lead else { return hand };
    let follow: CardSet = hand
        .iter()
        .filter(|&c| ref_suit(game, c) == ref_suit(game, lead))
        .collect();
    if follow.is_empty() {
        hand
    } else {
        follow
    }
}

/// The highest trump wins, otherwise the highest card of the led suit.
fn ref_winner(game: GameType, cards: [Card; 3]) -> usize {
    let led = ref_suit(game, cards[0]);
    let key = |c: Card| {
        let s = ref_suit(game, c);
        let group = if game != GameType::Null && s == 4 {
            2
        } else if s == led {
            1
        } else {
            0
        };
        (group, ref_rank(game, c))
    };
    (0..3).max_by_key(|&i| key(cards[i])).unwrap()
}

#[test]
fn engine_accepts_exactly_the_legal_cards() {
    let mut rng = Rng::new(2024);
    let mut positions = 0u64;
    for seed in 0..2000u64 {
        let deal = Deal::from_seed(seed);
        let mut setup = heuristic_setup(&deal);
        match seed % 6 {
            0 => setup.contract.game_type = GameType::Grand,
            1 => {
                setup.contract = Contract::new(GameType::Null, true);
                setup.discard = None;
            }
            2 => setup.contract.game_type = GameType::Null,
            3 => {
                setup.contract.hand = true;
                setup.discard = None;
            }
            _ => {}
        }
        let game_type = setup.contract.game_type;
        let mut g = setup.start(&deal).unwrap();

        while !g.is_terminal() {
            positions += 1;
            let player = g.to_move();
            let hand = g.hand(player);
            let lead = g.current_trick().first().copied();
            let legal = ref_legal(game_type, hand, lead);
            assert_eq!(g.legal_moves(), legal, "seed {seed}");
            assert!(!legal.is_empty());

            // Try every card in the deck.
            for card in CardSet::ALL {
                let mut trial = g;
                let res = trial.play(card);
                if legal.contains(card) {
                    let trick = res.unwrap_or_else(|e| panic!("seed {seed}: {card} rejected: {e}"));
                    if let Some(t) = trick {
                        let w = ref_winner(game_type, t.cards);
                        assert_eq!(t.winner, t.player_of(w), "seed {seed}: {:?}", t.cards);
                    }
                } else if hand.contains(card) {
                    assert_eq!(res, Err(PlayError::MustFollowSuit { player, card }));
                    assert_eq!(trial, g, "a rejected card must not change the state");
                } else {
                    assert_eq!(res, Err(PlayError::NotInHand { player, card }));
                    assert_eq!(trial, g, "a rejected card must not change the state");
                }
            }

            let card = rng.choose(legal).unwrap();
            g.play(card).unwrap();
        }

        // Once the game is over, nothing can be played.
        for card in CardSet::ALL {
            let mut trial = g;
            assert_eq!(trial.play(card), Err(PlayError::GameOver));
        }
        assert!(g.legal_moves().is_empty());
    }
    assert!(positions > 40_000);
}
