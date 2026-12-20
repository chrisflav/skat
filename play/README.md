# Play page

`game.html` of the leaderboard website lets visitors play Skat against bots in the browser, in
German or English. Everything runs client-side: the engine and the bots are compiled to
WebAssembly and run in a Web Worker, so the static GitHub Pages site needs no server.

The bots are the house agent (a Rust port of `Skat/AI/House.lean`: PIMC with 8 worlds per
card), the rule bot `faustregel` and the human-imitation network `stammtisch` (both are also
leaderboard submissions), and a random player. Games are plain suit games: the setup heuristic
proposes declarer, trumps and discard, as in the play league, and the human may declare instead.

| Path | Contents |
| --- | --- |
| `crates/skat-core` | rules engine, rule bot, world sampler, the house agent and open-hand solver port |
| `crates/league-bot` | the human-imitation network in plain Rust (and the protocol adapter of the submissions) |
| `crates/skat-wasm` | the browser table: one JSON request in, one JSON answer out; raw wasm exports |
| `web/` | `play.js` (table, German/English), `worker.js`, `play.css`, card images (CC0) |
| `build.sh` | builds the bundle into `play/dist/` (WebAssembly, page, weights checked by SHA-256) |
| `test_page.py` | browser test: whole games through the page in Chrome (Playwright) |

```sh
rustup target add wasm32-unknown-unknown       # once
play/build.sh                                   # bundle in play/dist/
python3 -m http.server -d play/dist 8000       # standalone page at http://127.0.0.1:8000/
cargo test --release --manifest-path play/Cargo.toml
python3 play/test_page.py play/dist --require-net   # needs: pip install playwright==1.66.1
```

`skat-site --play play/dist` (the default) copies the bundle to `play/` of the website and
`game.html` mounts it. The Leaderboard workflow builds the bundle before the site; CI tests the
crates, builds the bundle and plays whole games with it in Chrome.

No dependencies besides the Rust standard library. The page runs the whole engine in the
visitor's browser, so the hidden cards are in its memory: a casual table, not a rated one.
