#!/bin/sh
# Tests of scripts/fetch_games.sh against a local web server.
set -u
here=$(cd "$(dirname "$0")" && pwd)
repo=$(cd "$here/../.." && pwd)
tmp=$(mktemp -d)
site="$tmp/site"
python3 -I "$repo/tests/fetch-runs/server.py" "$site" "$tmp/port" "$tmp/requests.log" &
server=$!
trap 'kill $server 2> /dev/null; rm -rf "$tmp"' EXIT
i=0
while [ ! -f "$tmp/port" ]; do
  i=$((i + 1)); [ $i -lt 100 ] || { echo "the test server did not start"; exit 1; }
  sleep 0.1
done
url="http://127.0.0.1:$(cat "$tmp/port")"
failed=0

publish() { # FILES-OF-THE-LATEST-RUN(or none) FILE...
  rm -rf "$site"; mkdir -p "$site/data/runs" "$site/data/games"
  echo '["2026-12-28-abc.json"]' > "$site/data/runs.json"
  if [ "$1" = none ]; then echo '{}'; else echo "{\"store\": {\"files\": $1}}"; fi > "$site/data/runs/2026-12-28-abc.json"
  shift
  for f in "$@"; do echo "games of $f" | gzip > "$site/data/games/$f"; done
  if [ $# -gt 0 ]; then printf '%s\n' "$@" | jq -R . | jq -s . > "$site/data/games.json"; fi
}

run() { # NAME EXPECTED(ok|fail) FILES [VAR=VALUE...]
  name=$1 expected=$2 files=$3; shift 3
  rm -rf "$tmp/games"
  if env FRESH= BUST=42 "$@" "$repo/scripts/fetch_games.sh" "$url" "$tmp/games" > "$tmp/out" 2>&1; then got=ok; else got=fail; fi
  n=$(find "$tmp/games" -name '*.gz' | wc -l | tr -d ' ')
  if [ "$got" = "$expected" ] && { [ "$got" = fail ] || [ "$n" = "$files" ]; }; then echo "ok: $name"
  else echo "FAILED: $name (expected $expected with $files files, got $got with $n)"; cat "$tmp/out"; failed=1; fi
}

publish 2 a.jsonl.gz b.jsonl.gz
run "all files" ok 2
run "a new store on request" ok 0 FRESH=true
publish 3 a.jsonl.gz b.jsonl.gz
run "fewer files than the latest results used" fail 0
publish none
run "a site from before the store" ok 0
publish 2
run "a list that disappeared" fail 0
publish 1 a.jsonl.gz; echo '["../a.jsonl.gz"]' > "$site/data/games.json"
run "a file name with a path" fail 0
publish 1 a.jsonl.gz; echo 'not gzip' > "$site/data/games/a.jsonl.gz"
run "a damaged file" fail 0
publish 1 a.jsonl.gz; rm "$site/data/games/a.jsonl.gz"
run "a missing file" fail 0
rm -rf "$site"; mkdir -p "$site"
run "an empty site" ok 0
exit $failed
