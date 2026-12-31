#!/bin/sh
# The store of games with real processes: queue, fill (in shards) and rate, an
# engine that joins later, and a run that has nothing to do.
set -eu
repo=$(cd "$(dirname "$0")/../.." && pwd)
cd "$repo"
league=.lake/build/bin/skat-league
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp/games"
python="--path examples/random-python"
both="$python --path examples/house"
# every line-up: two engines on two deals are too few for one part of them
small="--games suit --first 1 --all-lineups --leagues play,full,cross --store $tmp/games"

expect() { # NAME JQ-CONDITION FILE
  if jq -e "$2" "$3" > /dev/null; then echo "ok: $1"; else echo "FAILED: $1"; jq . "$3"; exit 1; fi
}

$league queue $small $python --growth 0 --max-shards 2 --json "$tmp/queue.json" > /dev/null
expect "an engine that never ran is new" '.new == ["random-python"] and .shards == 2' "$tmp/queue.json"

for k in 0 1; do
  $league fill --quiet --no-build $small $python --growth 2 --parallel 2 --shard "$k/2" --json "$tmp/$k.jsonl" 2> "$tmp/log" ||
    { cat "$tmp/log"; exit 1; }
done
cp "$tmp/0.jsonl" "$tmp/1.jsonl" "$tmp/games/"
$league rate $small $python --boot 20 --json "$tmp/one.json" > /dev/null
# 2 deals with the 8 line-ups of 2 engines
expect "both shards together have every line-up" '.store.games == 16' "$tmp/one.json"

$league fill --quiet --no-build $small $both --growth 0 --parallel 2 --json "$tmp/2.jsonl" 2> "$tmp/log" ||
  { cat "$tmp/log"; exit 1; }
cp "$tmp/2.jsonl" "$tmp/games/"
$league rate $small $both --boot 20 --json "$tmp/two.json" > "$tmp/two.md"
# the new engine: 27 - 8 line-ups on each of the 2 deals of the play league; it opens cross and full
expect "a new engine plays its own line-ups" '.tournament.leagues.play.pairs | length == 3 and all(.[]; .deals == 2)' "$tmp/two.json"
expect "the leagues it opens get their first deals" '.config.deals_by_league | .cross == 2 and .full == 2' "$tmp/two.json"
expect "the house agent over the protocol is the house agent" \
  '[.tournament.leagues.cross.values[].rating] == [0, 0, 0, 0]' "$tmp/two.json"

$league queue $small $both --growth 0 --json "$tmp/queue.json" > /dev/null
expect "then there is nothing to do" '.shards == 0 and .new == []' "$tmp/queue.json"

mkdir "$tmp/runs"
cp "$tmp/two.json" "$tmp/runs/two.json"
gzip -9 -n "$tmp"/games/*.jsonl
.lake/build/bin/skat-site --runs "$tmp/runs" --out "$tmp/site" --games "$tmp/games" > /dev/null
expect "the site has the games" 'length == 3' "$tmp/site/data/games.json"
grep -q "Interaction" "$tmp/site/leagues/cross.html" || { echo "FAILED: the cross page"; exit 1; }
echo "ok: the site shows them"
