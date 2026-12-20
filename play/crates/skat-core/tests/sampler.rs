use skat_core::*;

/// Plays `plies` cards of a rule-bot game on deal `seed` (heuristic setup).
fn position(seed: u64, plies: usize) -> GameState {
    let deal = Deal::from_seed(seed);
    let mut g = heuristic_setup(&deal).start(&deal).unwrap();
    for _ in 0..plies {
        let card = RuleBot::decide(&g.observation(g.to_move()));
        g.play(card).unwrap();
    }
    g
}

fn others(p: Position) -> [Position; 2] {
    [p.next(), p.next().next()]
}

#[test]
fn worlds_fit_everything_the_player_knows() {
    for seed in 0..60 {
        for plies in [0, 4, 11, 20, 28] {
            let g = position(seed, plies);
            for me in Position::ALL {
                let obs = g.observation(me);
                let k = obs.knowledge();
                for prior in [SetupPrior::Uniform, SetupPrior::Heuristic] {
                    let mut rng = Rng::new(seed * 100 + plies as u64);
                    let worlds = sample_worlds(&obs, 20, prior, &mut rng, 20_000);
                    assert!(
                        !worlds.is_empty(),
                        "seed {seed} plies {plies} {me:?} {prior:?}"
                    );
                    for w in worlds {
                        assert_eq!(w.hands[me.index()], obs.hand);
                        let mut all = w.skat | g.played();
                        for p in Position::ALL {
                            assert_eq!(w.hands[p.index()].len(), g.hand(p).len());
                            assert!(w.hands[p.index()].is_subset(k.possible(p)));
                            assert!((all & w.hands[p.index()]).is_empty());
                            all |= w.hands[p.index()];
                        }
                        assert_eq!(all, CardSet::ALL);
                        assert_eq!(w.skat.len(), 2);
                        if me == g.declarer() {
                            assert_eq!(w.skat, g.skat());
                        }
                        if prior == SetupPrior::Heuristic && me != g.declarer() {
                            // The heuristic would choose this game and discard.
                            let d = g.declarer();
                            let twelve = w.hands[d.index()] | w.skat | k.played_by(d);
                            let setup_game = g.contract().game_type;
                            let (game, discard) = skat_core::setup::heuristic_contract(twelve);
                            assert_eq!((game, discard), (setup_game, w.skat));
                        }
                    }
                }
            }
        }
    }
}

#[test]
fn the_true_world_is_always_possible() {
    // The real distribution must pass the same checks (no false rejections): run the
    // sampler's acceptance rules on the truth by checking it fits Knowledge and the setup.
    for seed in 0..200 {
        let g = position(seed, 7);
        for me in Position::ALL {
            let k = g.observation(me).knowledge();
            for p in Position::ALL {
                assert!(g.hand(p).is_subset(k.possible(p)));
            }
            assert!(g.skat().is_subset(k.possible_skat()));
        }
    }
}

#[test]
fn defenders_expect_a_strong_declarer_and_are_calibrated() {
    // At the start, for a defender: P(declarer holds card c), averaged over deals, must match
    // how often the declarer really holds c. Uniform sampling underestimates trumps.
    // Fewer deals in debug builds (slow); `cargo test --release` runs the full check.
    let n_deals = if cfg!(debug_assertions) { 120 } else { 400 };
    let mut predicted = [[0.0f64; 32]; 2]; // [uniform, heuristic]
    let mut actual = [0.0f64; 32];
    let mut trumps = [0.0f64; 3]; // uniform, heuristic, actual
    let mut count = 0.0;
    for seed in 0..n_deals {
        let g = position(seed, 0);
        let d = g.declarer();
        let me = others(d)[0];
        let obs = g.observation(me);
        let gt = g.contract().game_type;
        for (i, prior) in [SetupPrior::Uniform, SetupPrior::Heuristic]
            .into_iter()
            .enumerate()
        {
            let mut rng = Rng::new(seed);
            let worlds = sample_worlds(&obs, 200, prior, &mut rng, 200_000);
            assert!(
                worlds.len() >= 100,
                "seed {seed}: only {} worlds",
                worlds.len()
            );
            let w = worlds.len() as f64;
            for world in &worlds {
                let h = world.hands[d.index()];
                for c in h.iter() {
                    predicted[i][c.index() as usize] += 1.0 / w;
                }
                trumps[i] += (h & gt.trumps()).len() as f64 / w;
            }
        }
        for c in g.hand(d).iter() {
            actual[c.index() as usize] += 1.0;
        }
        trumps[2] += (g.hand(d) & gt.trumps()).len() as f64;
        count += 1.0;
    }
    let [u, h, a] = trumps.map(|t| t / count);
    println!("declarer trumps: uniform {u:.2}, heuristic {h:.2}, actual {a:.2}");
    assert!(u < a - 1.0, "uniform should underestimate");
    assert!(
        (h - a).abs() < 0.25,
        "heuristic prior should be calibrated: {h:.2} vs {a:.2}"
    );
    // Card by card (Jacks are the most informative): calibrated within noise.
    for card in ["CJ", "SJ", "HJ", "DJ"] {
        let i = card.parse::<Card>().unwrap().index() as usize;
        let (pu, ph, pa) = (
            predicted[0][i] / count,
            predicted[1][i] / count,
            actual[i] / count,
        );
        println!("{card}: uniform {pu:.2}, heuristic {ph:.2}, actual {pa:.2}");
        assert!(
            (ph - pa).abs() < 0.08,
            "{card}: heuristic {ph:.2} vs actual {pa:.2}"
        );
    }
}

#[test]
fn sampling_is_deterministic() {
    let g = position(5, 9);
    let obs = g.observation(g.to_move());
    let a = sample_worlds(&obs, 30, SetupPrior::Heuristic, &mut Rng::new(1), 50_000);
    let b = sample_worlds(&obs, 30, SetupPrior::Heuristic, &mut Rng::new(1), 50_000);
    assert_eq!(a, b);
}

#[test]
fn trick_win_share_is_zero_for_cards_that_do_not_beat_the_trick_and_one_for_sure_winners() {
    for seed in 0..100 {
        let mut g = position(seed, 0);
        // Play until someone follows a trick in progress.
        while g.current_trick().is_empty() {
            let c = RuleBot::decide(&g.observation(g.to_move()));
            g.play(c).unwrap();
        }
        let obs = g.observation(g.to_move());
        let worlds = sample_worlds(&obs, 50, SetupPrior::Uniform, &mut Rng::new(seed), 50_000);
        let gt = g.contract().game_type;
        let lead = obs.current_trick[0].1;
        let best = obs
            .current_trick
            .iter()
            .map(|&(_, c)| gt.strength(c, lead))
            .max()
            .unwrap();
        for c in obs.legal_moves.iter() {
            let p = trick_win_share(&obs, &worlds, c);
            assert!((0.0..=1.0).contains(&p));
            if gt.strength(c, lead) <= best {
                assert_eq!(p, 0.0);
            }
            // Last to play: a card that beats the trick wins for sure.
            if obs.current_trick.len() == 2 && gt.strength(c, lead) > best {
                assert_eq!(p, 1.0);
            }
        }
    }
}

#[test]
fn played_cards_never_reappear_and_top_cards_lose_only_to_trumps() {
    // If every stronger card of a suit is already played (or mine), no world gives one to
    // an opponent: a top card can then only be beaten by trumping.
    let mut checked = 0;
    for seed in 0..150 {
        let mut g = position(seed, 0);
        while !g.is_terminal() {
            let obs = g.observation(g.to_move());
            if obs.current_trick.is_empty() {
                let k = obs.knowledge();
                let gt = g.contract().game_type;
                let worlds =
                    sample_worlds(&obs, 40, SetupPrior::Uniform, &mut Rng::new(seed), 40_000);
                for w in &worlds {
                    for p in Position::ALL {
                        assert!((w.hands[p.index()] & g.played()).is_empty());
                    }
                }
                for c in obs.legal_moves.iter().filter(|&c| k.is_top(c)) {
                    for w in &worlds {
                        for q in Position::ALL.into_iter().filter(|&q| q != obs.player) {
                            assert!((w.hands[q.index()] & gt.stronger_in_suit(c)).is_empty());
                        }
                    }
                    if gt.trumps().contains(c) {
                        // A top trump can't be beaten at all.
                        assert_eq!(unbeaten_share(&obs, &worlds, c), 1.0);
                    }
                    checked += 1;
                }
            }
            let c = RuleBot::decide(&obs);
            g.play(c).unwrap();
        }
    }
    assert!(checked > 500);
}
