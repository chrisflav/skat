//! The ported house agent: worlds fit the player's knowledge, play is legal and
//! reproducible, and it clearly beats random play.

use skat_core::house::{draw_worlds, play_league_auction, Sampler, View, HOUSE_PIMC};
use skat_core::*;

fn game(seed: u64) -> GameState {
    let deal = Deal::from_seed(seed);
    heuristic_setup(&deal).start(&deal).unwrap()
}

#[test]
fn sampled_worlds_fit_what_the_player_knows() {
    let mut rng = Rng::new(7);
    for seed in 0..40u64 {
        let mut g = game(seed);
        // play some random cards, then check every seat's sampled worlds
        let steps = rng.below(25) as usize;
        for _ in 0..steps {
            if g.is_terminal() {
                break;
            }
            let c = rng.choose(g.legal_moves()).unwrap();
            g.play(c).unwrap();
        }
        if g.is_terminal() {
            continue;
        }
        for p in Position::ALL {
            let obs = g.observation(p);
            let v = View {
                obs: &obs,
                auction: play_league_auction(obs.declarer),
            };
            let s = Sampler::of_view(&v);
            assert!(s.consistent(), "the true deal is consistent");
            let knowledge = obs.knowledge();
            for _ in 0..20 {
                let w = s.sample(&mut rng);
                assert_eq!(w.hands[p.index()], obs.hand);
                for q in Position::ALL {
                    assert_eq!(w.hands[q.index()].len(), g.hand(q).len(), "hand sizes");
                    assert!(
                        w.hands[q.index()].is_subset(knowledge.possible(q) | g.hand(q) & obs.hand)
                    );
                    if q != p {
                        assert!(w.hands[q.index()].is_disjoint(knowledge.played()));
                    }
                }
                assert_eq!(w.skat.len(), 2);
                if let Some(skat) = obs.skat {
                    assert_eq!(w.skat, skat);
                }
                let all = w.hands[0] | w.hands[1] | w.hands[2] | w.skat | knowledge.played();
                assert_eq!(all, CardSet::ALL, "every card is somewhere");
            }
            let ws = draw_worlds(&HOUSE_PIMC, &v, &mut rng);
            assert_eq!(ws.len(), HOUSE_PIMC.worlds);
        }
    }
}

fn play_house(seed: u64, house_declares: bool) -> GameResult {
    let g = game(seed);
    let decl = g.declarer();
    let mut house = HouseAgent::new(seed);
    let mut random = RandomAgent::new(seed);
    play_out(g, |p, obs| {
        let c = if (p == decl) == house_declares {
            house.choose(obs)
        } else {
            random.choose(obs)
        };
        assert!(obs.legal_moves.contains(c));
        c
    })
    .unwrap()
    .result()
    .unwrap()
}

#[test]
fn house_agent_is_deterministic() {
    for seed in 0..3 {
        let g = game(seed);
        let decl = g.declarer();
        let run = || {
            let mut a = HouseAgent::new(seed);
            let mut b = HouseAgent::new(seed + 100);
            play_out(g, |p, obs| {
                if p == decl {
                    a.choose(obs)
                } else {
                    b.choose(obs)
                }
            })
            .unwrap()
            .plays()
        };
        assert_eq!(run(), run());
    }
}

#[test]
fn house_agent_beats_random() {
    let n = 30;
    let decl_wins = (0..n).filter(|&s| play_house(s, true).declarer_won).count();
    let def_wins = (0..n)
        .filter(|&s| !play_house(s, false).declarer_won)
        .count();
    // random vs random: the declarer wins about 80%
    assert!(decl_wins >= 27, "house declarer won {decl_wins}/{n}");
    assert!(def_wins >= 12, "house defenders won {def_wins}/{n}");
}
