# Skat

An implementation of the German card game Skat in [Lean 4](https://lean-lang.org/), following the
international Skat order (ISkO), with a fast open-hand solver, a playing engine and the harness of
the **Skat engine leaderboard**.

## Building

The toolchain is pinned in `lean-toolchain`; with [elan](https://github.com/leanprover/elan)
installed:

```sh
lake build        # all executables
lake test         # skat-test
```

| Executable | Purpose |
| --- | --- |
| `skat` | play against the engine in the terminal (`play`), watch it (`watch`), duplicate matches between agents (`arena`), a table for the haskweb web client (`table`) |
| `skat-test` | the test suite: rules, scoring, the solver against brute force, sampling, games, the protocol |
| `skat-bench` | solver benchmark; the checksum must not change when the solver is optimized |
| `skat-eval` | replay and evaluation against ISS game records, export of training data (`scripts/train.py`) |
| `skat-league` | the harness of the engine leaderboard: leagues, conformance, tournaments and their ratings; play against engines in the browser (`play`) |
| `skat-site` | the leaderboard website, generated from the harness's results |
| `reference-solver`, `skat-house` | the leaderboard entries of this repository (`examples/`) |

The library lives in `Skat/`: cards and rules (`Card`, `Rules`, `Contract`, `State`), the engine
(`Engine`, `Agent`, `Knowledge`), the open-hand solver (`Solver`), duplicate matches (`Arena`), the
AIs (`AI/`: heuristics, PIMC, inference, bidding, value networks), ISS records (`Iss`), the web
table (`Web`), the leaderboard protocol (`Protocol`), SDK (`Sdk`) and harness (`League/`, with
`League/Play` for playing in the browser over the small HTTP server of `Http`).

The Haskell implementation this project started from was removed in favour of the Lean one; it
can be found in the history up to commit `cf8c2bb`.

## Play locally

Play against any two engines of the leaderboard (or the house agent) on your own machine, in the
browser:

```sh
lake build skat-league
.lake/build/bin/skat-league play                      # you against two house agents
.lake/build/bin/skat-league play --engine faustregel --engine builtin:house
.lake/build/bin/skat-league play --path examples/house --path examples/random-python
.lake/build/bin/skat-league play --mode play --games suit,grand   # card play only, as in the play league
```

Run it in the root of the repository. It starts the engines, prints a URL such as
`http://127.0.0.1:41637/?token=4c1f...` and opens it (unless `--no-open`). An engine is a registry
name from `submissions.toml` (fetched at its pinned commit, with its assets, and run in a container
as for `skat-league run`; add `--sandbox none` to run it as a local process), `path:DIR` or
`--path DIR` for a submission directory (a local process unless `--sandbox docker`), or
`builtin:house`. Engines run exactly as in the leagues: a fresh process for every seat of every
deal, with time limits, and the house agent's answer whenever one fails. The Lean engine of this
repository deals, referees and scores; your seat moves on by one every deal. `--deals N` ends the
session after `N` deals, else **Quit** on the page does. The scores are Seeger-Fabian points.

The page (`web/play/`, plain HTML, CSS and JavaScript, in English and German) is just another
player of the protocol: the server forwards your seat's messages to it and its answers back, so
other front ends can be written against [docs/play.md](docs/play.md). The server listens on
`127.0.0.1` only and refuses every request without the random token of the run or with a foreign
`Host` or `Origin`; engines are fixed on the command line.

## Skat engine leaderboard

**Results: <https://chrisflav.github.io/skat/>** (with the methods, and how to submit).

The leaderboard compares Skat engines written in any language. A submission is a program that
speaks a small JSON-lines protocol on stdin and stdout, specified in
[docs/protocol.md](docs/protocol.md) and [docs/protocol.schema.json](docs/protocol.schema.json).
It declares in its handshake

- its **capabilities**: `solve` (open-hand positions), `bidding` (auction, skat and declaration)
  and/or `play` (card play with hidden information): bidding and play can be implemented
  separately, and the harness fills in the other phase with the house agent;
- the **game types** it supports, coarse (`suit`, `grand`, `null`) or fine (`clubs`, `null-plain`,
  `grand-hand`, `suit-ouvert`, ...): it only gets positions and games of those types.

### Leagues and metrics

| League | Needs | What is measured |
| --- | --- | --- |
| open | `solve` | double-dummy positions: correctness against the reference solver `Skat.Solver`, time per position |
| play | `play` | card play in games whose declarer and contract the harness sets, against house agents |
| cross | `bidding` or `play` | bidding × card play (leaderboard only): every bidder with every card player |
| bidding | `bidding` | auction, skat and declaration; the house agent plays the cards (`skat-league run` only, the leaderboard has `cross` instead) |
| full | `bidding`, `play` | whole deals against house agents |

The match leagues are duplicate matches on the same deals (`Skat.Arena`): the submission in each
seat against two house agents and the house agent in each seat against two copies of the
submission. Every seat of every game is played by a fresh process of the submission, so copies of
it never see each other's hands and no process meets a deal twice. The score is the difference of
Seeger-Fabian points per seat-game, with its standard error. Every result is broken down by game type. For every submission the harness also reports the
time per decision (median and 95th percentile), the peak resident memory, the number of invalid
or missing answers, the code size (non-blank lines and gzip-compressed bytes of the source) and,
apart from it, the model size (the bytes of the submission's assets, such as trained weights).

**Tournaments** (`skat-league tournament`, `Skat/League/Tournament.lean`) go further: in every
match league, every pair of participants (the house agent and the submissions that can enter
it) plays a duplicate match on the same deals, and every participant gets a **rating**
(`Skat/League/Rating.lean`): points per seat-game better than the house agent, fitted by least
squares to all pairwise per-deal differences (the score-difference form of Bradley–Terry), with a
95% interval from a seeded bootstrap over deals. The participants are **ranked**
(`Skat/League/Ranking.lean`) by their Copeland score, the opponents beaten minus the opponents
lost to by the 95% interval of the mean difference, and also get a Nash average, the expected lead
against the maximum-entropy equilibrium mix of the participants: unlike the rating, neither
rewards large wins over weak opponents. Ratings are reported per league and per game
type, with a head-to-head table of every pair; deal `i` depends on the seed, league, game type
and `i` only, so a tournament is reproducible and can be split into shards that are merged
afterwards with the same results. The number of deals follows from the spread of the results
and the gaps between the ratings of the previous tournament (`skat-league plan`). The methods
page of the website explains the statistics.

**The leaderboard** (`skat-league queue`, `fill` and `rate`) keeps every game it ever played and
only plays what is missing (`Skat/League/Queue.lean`):

- **play**: the pair matches of a tournament, all line-ups of one or two engines, on every deal. In
  addition line-ups of three different engines, which show how an engine defends next to a different
  partner: a quarter of them per deal.
- **cross**: every seat has a bidder and a card player, which may be different engines. All
  line-ups of bidders that come to the same auction share the games played after it. Every deal has a quarter
  of the line-ups, of bidders and of players. `Skat/League/Cross.lean` fits, in points per seat-game, how
  well an engine **bids**, how well it **plays**, and the **interaction**: what a bidder and a player
  gain together beyond both strengths. The bidders and the players are **ranked** by Copeland score and Nash
  average like the participants of the other leagues, from direct duels in the same games.
- **full**: whole deals, every pair in all six seatings, the same process bidding and playing.

Which quarter it is depends on the engines of a line-up and the number of the deal only, so the store
ends up with the same games in whatever order engines join, leave or are listed. A line-up is played in all its
orders on the same deal, and any four deals in a row have every line-up once: every two engines meet equally often.

New engines and new versions come first: they get the first deals of every league, then catch up
on the deals of the others, playing only the line-ups they are part of, and only then everyone gets
new deals. A league or game type gets no more of them once the 95% interval of every pair is within ±1 point per
seat-game, the margin of equal strength (or 10% of the difference, if that is more), and at most 5000 per game type of the play league and
10,000 of the other two: then there is nothing left to do until an engine changes. No game is ever played twice. A submission catches up on old deals at most every 28 days; until then a newer
version has the first deals only. (New deals everyone plays do not count as catching up.) While an engine has less than half of the deals of the others it
is marked as provisional.

**The store of games** (`Skat/League/Store.lean`) is a directory of text files, one per shard of a
run. A game is its cards, each written as its position among the legal ones: about 10 bytes per game after
gzip, from which `rate` plays it again. So the store has everything for later evaluations, and the
website offers it for download (`data/games.json` lists the files in `data/games/`). It
depends on the engines' versions (for a directory of this repository the git tree of its files and of the `code` its
manifest names) and on `harnessVersion`, which must be raised when a change of the rules, the
deals or the house agent changes games, or when the share of the line-ups per deal changes (`lake test` notices it); the leaderboard then starts anew.
A file holds at most 64 engines.

**Cross-play** (`skat-league crossplay`, `Skat/League/CrossPlay.lean`, a prototype) asks what
the pair matches cannot: in them a participant always defends next to a copy of itself, so
conventions that only copies of an engine share (as self-play can teach) count as skill. Cross-play
plays every deal of the play league with every assignment of the participants to the three seats
(`k³` games per deal for the `k` participants of a game type, copies included) and fits two models
with a fixed effect per deal. The **win model**, logit of the declarer's winning chance
`dec x − def y − def z`, minus a **self-partner bonus** `self y` when both defenders are copies of
`y`, is reported with the pair rating from the pair games among the same games (the tournament's
pair matches on these deals). The **points model**, the declarer's Seeger-Fabian margin
`dec x − def y − def z`, has no self-partner term: a game can be lost only once, so two weak
defenders cost less than twice one in points, which would look like a bonus. Both give declarer,
defender and overall ratings with foreign partners, with 95% intervals from a bootstrap over deals.
A game type is played only by the participants that support all of its pattern; the others are
listed as left out. The results also count, per submission, the invalid or missing answers the
house agent played instead, failures and memory, as `run` does.

The cost grows with the cube of the participants: with the house agent and three submissions,
`--deals 200 --games suit` is 4³ · 200 = 12,800 games, each starting a fresh process (for registry
entries a container) per submission seat. The command prints the number of games first and refuses
more than `--max-games` (default 20,000):

```sh
.lake/build/bin/skat-league crossplay --path ../engine-a --path ../engine-b --path ../engine-c \
  --games suit --deals 200 --parallel 8
```

The **house agent** (`Skat/AI/House.lean`) bids by rules of thumb and plays by perfect
information Monte Carlo with 8 worlds per card; it is deterministic for a seed.

### Submitting

> **Warning.** With `--path` the harness runs the `build` and `run` commands of the given
> directories as local processes, without the sandbox (no network, memory or file isolation):
> use it for your own code only. Registry entries run in containers by default
> (`--sandbox docker`, see [Fair play](#fair-play)).

Submissions live in their authors' own repositories; this repository only keeps the registry
[`submissions.toml`](submissions.toml).

1. Write a program that speaks the protocol. Lean programs can use the SDK `Skat.Sdk`, which turns
   an `Agent` or an open-hand solver into a protocol program
   (see [`examples/house`](examples/house) and [`examples/reference-solver`](examples/reference-solver));
   [`examples/random-python`](examples/random-python) is a complete submission in about 50 lines of Python.
2. Put a `skat-submission.toml` at the root of your repository:

   ```toml
   name = "my-engine"
   author = "Jane Doe"
   language = "Rust"
   protocol = 1
   capabilities = ["bidding", "play"]
   games = ["suit", "grand", "null"]
   # run in the repository root; may use the network to fetch dependencies
   build = "cargo build --release"
   # started with `sh -c` in the repository root
   run = "target/release/my-engine"
   # optional: what counts for the code size (default: the whole repository)
   code = ["src"]
   # optional: the base image of the sandbox, one of python, lean, rust, c, cpp,
   # haskell, go, java (default: guessed from language) ...
   image = "rust"
   # ... or a Dockerfile of your own (then `run` starts in its WORKDIR); no VOLUME and
   # no `syntax` directive (`# syntax=`, `// syntax=`, or a JSON object)
   # dockerfile = "Dockerfile"
   # optional: files of GitHub releases (trained weights, ...), put at `path` before the build
   assets = [
     { path = "weights/net.bin", url = "https://github.com/jane/my-engine/releases/download/v1/net.bin", sha256 = "<64 hex digits>", size = 12345678 },
   ]
   ```

   `capabilities` and `games` must agree with the handshake. For the sandbox, the harness
   builds an image: from your `dockerfile`, or `FROM` the base image of `image`, copying the
   repository to `/submission` and running `build` there (with network access, at most 30
   minutes). `run` then runs in that image (see [Fair play](#fair-play)).

   **Assets** are for files that do not belong in the repository, such as trained network
   weights: attach them to a GitHub release and declare each with its `path` in the
   submission directory, its `url`
   (`https://github.com/<owner>/<repo>/releases/download/<tag>/<file>`, no other host) and its
   `sha256` (`sha256sum FILE`); `size` in bytes is optional. Paths are plain relative paths
   (letters, digits, `.`, `_`, `-`, `+`; no `..`, no absolute path, nothing at that path in the
   repository); at most 32 assets, 100 MiB each and 200 MiB together. The harness downloads them
   before the build (see [Fair play](#fair-play)), so `build` and `run` find them in place;
   `skat-league assets --path ../my-engine` fetches and checks them on their own. They count for
   the model size, not the code size, and the results list every asset with its hash.
3. Test it locally with a checkout of this repository:

   ```sh
   lake build skat-league
   .lake/build/bin/skat-league conformance --path ../my-engine
   .lake/build/bin/skat-league run --path ../my-engine
   ```

   `conformance` runs the conformance suite (handshake, unknown messages, every declared
   capability on every supported game type, time limits, exit after `bye`); `run` runs the leagues
   your program can enter and prints the results table (`--json`, `--markdown` write them to
   files, `skat-league help` lists the options). With Docker installed, add `--sandbox docker`
   to build and run it exactly as on the leaderboard.
4. Open a pull request here that adds one entry to `submissions.toml`, pinned to a full commit:

   ```toml
   [[submission]]
   name = "my-engine"
   repo = "https://github.com/jane/my-engine"
   rev = "0123456789abcdef0123456789abcdef01234567"
   ```

   An update is a pull request that bumps `rev`. The harness checks the commit out (`git fetch` of
   that commit, no submodules, no hooks), builds the image and runs it. The `name` of your
  `skat-submission.toml` must be the entry's `name`. CI runs the conformance
   suite and short leagues for every added or bumped entry in the sandbox and posts the results
   on the pull request (see [CI and security](#ci-and-security)).

### Fair play

Registry entries are built and run in containers (`--sandbox docker`, `Skat/League/Sandbox.lean`;
any runtime with Docker's command line works, `--docker podman`):

- **No network** while the program runs (`--network none`). The build may use the network by
  design, to fetch dependencies; it runs nothing of the leagues.
- **Build**: the base images are pinned by digest (`name:tag@sha256:...`), the Lean image checks
  the elan binary of a fixed release against its SHA-256, and the results record the id of each
  image and its base. An image that declares a `VOLUME` is refused (Docker would mount a
  writable volume despite `--read-only`). Every build runs BuildKit's Dockerfile frontend
  pinned by digest (`--build-arg BUILDKIT_SYNTAX=docker/dockerfile:1@sha256:...`), which wins
  over a `syntax` directive. A Dockerfile that tries to pick its own frontend is refused as well:
  any `#` or `//` comment before the first instruction that mentions `syntax` (in any case), or
  a Dockerfile whose first line that is neither blank nor a comment starts with `{` (BuildKit's
  JSON form); white space includes all of Unicode's and the byte order mark. Containers are removed with their volumes (`docker rm -f -v`).
- **Assets** are downloaded by the harness before the build, outside the submission's control:
  `curl` over HTTPS only (`--proto =https`, no `.curlrc`), every redirect checked by the harness
  and followed only to `github.com` and GitHub's release storage
  (`release-assets.githubusercontent.com`, formerly `objects.githubusercontent.com`), with
  connect and transfer timeouts and the size caps (`--asset-max-mb`, `--assets-max-mb`). The
  size and SHA-256 are checked, the file is cached by its hash (`.league/assets/<sha256>`) and
  copied read-only to its `path`; a path through a symbolic link, one tracked by Git or one
  that exists in the checkout with other content is refused. Any failure fails the submission with the asset's path and the reason.
  The harness's image checks the assets again after `build` (`sha256sum -c`); a submission
  with its own `dockerfile` skips this check, which is fine: it gets the same pinned files and
  controls its image anyway. The run
  containers' filesystem is read-only. Directories of this repository may give a file of the
  repository instead of a URL (`tests/assets/submission`).
- **Limits**: 1 CPU, 2 GiB of memory without swap, 256 processes and threads per container
  (`--cpus`, `--memory-mb`, `--pids`). A program over the memory limit is killed by the kernel;
  the harness reports the out-of-memory kill (`oom_kills`), its answer counts as failed and the
  next request starts it again. The peak memory of the container (cgroup, including page cache)
  is reported.
- **Time**: 10 s per answer, 30 s for the start of the container and the handshake, 30 minutes
  for the build. A program that misses a deadline is stopped with `docker kill` (which stops
  everything in the container), and restarted; its answer is replaced by the house agent's and
  counted as a failure.
- **Isolation**: every seat of every game is a container of its own with a read-only root
  filesystem and a private `/tmp` (`tmpfs`, 256 MiB): copies of a submission at one table, or at
  the same deal in another seating, share no files, memory or processes. All capabilities are
  dropped, `no-new-privileges` is set, Docker's default seccomp profile applies and the program
  runs as user `nobody`. The images are never pulled from a registry (`--pull never`). The open
  league uses one container for all its positions, which is harmless there: they are fully open.
- Deterministic for the `seed` the harness passes in `start`, no state between tables, no
  interference with the harness or other submissions.

`tests/sandbox-probe` checks all of this from inside a container (CI runs it with real Docker),
and `tests/memory-hog` checks the out-of-memory kill. With `--path` the default is
`--sandbox none`: local processes, killed with their process group, and none of these limits.

### Running the leaderboard

```sh
.lake/build/bin/skat-league run --json results.json --markdown results.md
.lake/build/bin/skat-site --runs DIR --out site   # DIR holds one results JSON per run
```

runs every registry entry in every league it can enter, in the sandbox (`--only NAME,...`,
`--leagues`, `--games`, `--positions`, `--deals`, `--seed` narrow it down), and builds the
website from the results. Remote entries are checked out under `.league/`. Docker is needed;
the sandbox narrows what a submission can do, but a container is not a VM: a disposable machine
is still the best place to run other people's code.

A tournament runs the same way, in one piece or in shards:

```sh
.lake/build/bin/skat-league plan --previous last-tournament.json --json plan.json
.lake/build/bin/skat-league tournament --plan plan.json --json results.json   # all at once
.lake/build/bin/skat-league tournament --plan plan.json --shard 0/4 --json shards/0.json  # ...
.lake/build/bin/skat-league merge --shards shards --json results.json --markdown results.md
```

The leaderboard itself works on a store of games:

```sh
.lake/build/bin/skat-league queue --store games                              # what is missing
.lake/build/bin/skat-league fill --store games --minutes 60 --parallel 8 --json games/today.jsonl
.lake/build/bin/skat-league rate --store games --json runs/today.json --markdown results.md
```

`fill` writes a new file of games and changes none; `--shard K/N` splits the queue over machines,
`--growth 0` plays only what is missing, and `--leagues` picks from open, play, cross and full.

`--deals N` (or `--deals-play N`, ...) fixes the deals per pair and game type instead of a plan,
`--chunk` the deals per job and `--boot` the bootstrap replicates; the results are those of
`run` (every submission against the house agent) plus `tournament` with the ratings, and the
site shows them on its league pages. The raw results of a shard have every game: deal, participant
in each seat, declarer, bid, contract, result and points per seat. With `--game-records`, `merge` and
`tournament` put them into the JSON results as `game_records`, one row per game with the columns
`game_columns`. The results published on the site do not have them, as they would grow by 6 games per
deal, pair and game type; the workflow keeps the shards as artifacts for 90 days.

### CI and security

- **`ci.yml`** (every push and pull request, `contents: read`): build, tests (including the site
  generator on `tests/site/runs` and `tests/site/tournaments`, the ratings and the merging of
  tournament shards, the store of games and its queue (also with real processes, `tests/store/test.sh`),
  the fetch of the published history and games, the download of assets
  against a local HTTPS stand-in for GitHub (`tests/assets/test.sh`), the pull request comment (`tests/pr-comment`) and the container path of the harness against the mock
  `tests/mock-docker/docker`, and sessions of `skat-league play` with a scripted browser, in
  `lake test` and in `tests/play/test.sh`), conformance and a smoke run of the examples, a check that a tournament in three shards
  merges to the same results as in one piece, and a job with real
  Docker that runs the examples, `tests/sandbox-probe` and `tests/memory-hog` in the sandbox.
- **`leaderboard.yml`** (nightly, every push to `master` that changes more than documentation,
  which includes the registry, and by hand): the `plan` job, which runs no submission code,
  fetches the games from the site and asks the queue whether there is something to play. A push only
  plays what is missing (nothing, if no engine changed); the nightly run also plays new deals, until the intervals
  are narrow enough. Then one `league` job
  per shard (a matrix of at most 16, below the 20 jobs GitHub runs at once, so that CI is not held up)
  runs the registry entries in the sandbox (`contents: read`, no secrets), starts no deal after
  280 minutes and uploads its games (`fill` also writes them every 5 minutes, so a shard that is stopped keeps them). If a shard fails, the next nightly run plays its deals, unless the results are precise enough without them (the first deals of an engine are always filled in). The `site`
  job, which runs no submission code, adds the games to the store, rates all of it, adds the results to
  the history and builds the site; the `deploy` job, the only one with `pages: write` and `id-token: write`,
  publishes it with `actions/deploy-pages`. The games and the history of results live on the
  published site itself (`data/games.json`, `data/games/*`, `data/runs.json`, `data/runs/*`): CI never
  needs a token that can write to the repository. Neither is dropped by accident:
  `scripts/fetch_published_runs.sh` (tested by `tests/fetch-runs/test.sh`) starts a new history only
  when dispatched with `fresh-history`, or if the site answers 404 for `data/runs.json` and no
  Leaderboard run has succeeded before, and `scripts/fetch_games.sh` (`tests/fetch-games/test.sh`) fails if the site has fewer files of games than
  the latest results were made from. The other jobs check the SHA-256 of the games against an output of `plan`, so
  a job that runs submissions cannot replace the past games. Every request carries the run id as a query, so the CDN of
  GitHub Pages, which caches for 10 minutes, cannot serve an old copy. Each run's results and games
  are also kept as workflow artifacts for 90 days. Runs never overlap: a run waits for the one in
  progress. While one waits, a newer push replaces it (GitHub keeps at most one pending run per
  concurrency group); the next run includes its changes anyway.
- **`submission-pr.yml`** (pull requests that change `submissions.toml`): finds the added and
  bumped entries (`skat-league changed --base`), runs the conformance suite and short leagues for
  them in the sandbox (downloading their assets in the same job, which holds no token) and
  uploads the results as `results.json` (if a step fails before that,
  a `results.json` with `error: true`, shown as a fixed message). It runs untrusted code, so it uses
  `pull_request` (never `pull_request_target`) with a read-only token and no secrets.
- **`submission-pr-comment.yml`** (`workflow_run` after the above): posts the results as a
  comment on the pull request. It has `pull-requests: write` but never checks out or runs code
  of the pull request: it downloads an artifact of at most 1 MB, writes the comment itself from
  `results.json` (names matching `^[A-Za-z0-9][A-Za-z0-9._-]*$`, otherwise only numbers and
  pass/fail), and comments only on an open pull request whose head is the repository and commit
  that were checked.

**One-time setup** of the website: Settings → Pages → Build and deployment → Source:
**GitHub Actions**. The workflow `workflow_run` only runs from the default branch, so the
comment job works once it is merged.

## License

Apache License 2.0, see [LICENSE](LICENSE).
