#!/bin/sh
# Fetches the store of games published on the leaderboard site:
#   fetch_games.sh SITE GAMES_DIR
# downloads SITE/data/games.json and every file it lists into GAMES_DIR
# (*.jsonl.gz, see Skat/League/Store.lean).
#
# Environment:
#   FRESH=true   start a new store (nothing is fetched)
#   BUST         a value unique to this run, sent as a query against caches
#
# The games are never dropped by accident: the latest published run says how
# many files its results came from (store.files), and with fewer than that the
# script fails. A site whose latest run knows no store starts an empty one.
set -eu

site=$1 games=$2
query="run=${BUST:-$(date +%s)}"
mkdir -p "$games"
if [ "${FRESH:-false}" = true ]; then
  echo "fresh history requested: starting a new store"
  exit 0
fi

fetch() { # URL FILE -> HTTP status
  curl -sSL --retry 3 -H 'Cache-Control: no-cache' -H 'Pragma: no-cache' \
    -o "$2" -w '%{http_code}' "$1?$query"
}

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

# the number of files the latest results were made from
expected=0
code=$(fetch "$site/data/runs.json" "$tmp/runs.json") || { echo "cannot reach $site/data/runs.json"; exit 1; }
case "$code" in
  200)
    last=$(jq -r '.[-1] // empty' "$tmp/runs.json")
    if [ -n "$last" ]; then
      printf '%s\n' "$last" | grep -qE '^[A-Za-z0-9][A-Za-z0-9._-]*\.json$' || { echo "invalid run file name: $last"; exit 1; }
      code=$(fetch "$site/data/runs/$last" "$tmp/last.json") || { echo "cannot fetch run $last"; exit 1; }
      [ "$code" = 200 ] || { echo "cannot fetch run $last (HTTP $code)"; exit 1; }
      expected=$(jq '.store.files // 0' "$tmp/last.json")
    fi ;;
  404) ;;
  *) echo "fetching $site/data/runs.json failed with HTTP $code"; exit 1 ;;
esac

code=$(fetch "$site/data/games.json" "$tmp/games.json") || { echo "cannot reach $site/data/games.json"; exit 1; }
case "$code" in
  200) ;;
  404)
    if [ "$expected" -gt 0 ]; then
      echo "$site/data/games.json is missing (404), but the latest results used $expected files of games"
      exit 1
    fi
    echo "no games at $site: starting a new store"
    exit 0 ;;
  *) echo "fetching $site/data/games.json failed with HTTP $code"; exit 1 ;;
esac

jq -e 'type == "array" and all(.[]; type == "string")' "$tmp/games.json" > /dev/null || {
  echo "$site/data/games.json is not a list of file names"; exit 1; }
jq -r '.[]' "$tmp/games.json" > "$tmp/games.txt"
count=0
while read -r f; do
  if ! printf '%s\n' "$f" | grep -qE '^[A-Za-z0-9][A-Za-z0-9._-]*\.jsonl\.gz$'; then
    echo "invalid file name in games.json: $f"; exit 1
  fi
  code=$(fetch "$site/data/games/$f" "$games/$f") || { echo "cannot fetch $f"; exit 1; }
  [ "$code" = 200 ] || { echo "cannot fetch $f (HTTP $code)"; exit 1; }
  gzip -t "$games/$f" || { echo "$f is damaged"; exit 1; }
  count=$((count + 1))
done < "$tmp/games.txt"
if [ "$count" -lt "$expected" ]; then
  echo "the site has $count files of games, but the latest results used $expected: a stale copy?"
  exit 1
fi
echo "fetched $count files of games"
