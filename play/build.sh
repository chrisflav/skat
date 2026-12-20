#!/bin/sh
# Builds the play page bundle into OUT (default play/dist): the engine and bots
# (crates/skat-wasm) as WebAssembly, the page (web/), and the network weights
# of stammtisch, a release asset checked against its SHA-256 (cached in
# target/). skat-site copies the bundle to play/ of the website (--play DIR).
#
#   rustup target add wasm32-unknown-unknown   # once
#   play/build.sh [OUT]
#
# Without the weights (no network) the page offers the other bots; with
# REQUIRE_WEIGHTS=1 (CI) that is an error.
set -eu

WEIGHTS_URL=https://github.com/phaleanopsis/stammtisch/releases/download/v1/stammtisch.bin
WEIGHTS_SHA256=3a4699a530b1cf85b16e5f28a169cfa446b85dd3ee0ad149569b60433eba2859

here=$(cd "$(dirname "$0")" && pwd)
out=${1:-"$here/dist"}

sha256() { # FILE, or standard input without one
  if command -v sha256sum > /dev/null; then sha256sum ${1:+"$1"} | cut -d' ' -f1
  else shasum -a 256 ${1:+"$1"} | cut -d' ' -f1; fi
}

cargo build --release --quiet --manifest-path "$here/Cargo.toml" -p skat-wasm \
  --target wasm32-unknown-unknown

mkdir -p "$out"
rm -rf "$out/cards"
cp -R "$here/web/cards" "$out/cards"
for f in play.js worker.js play.css index.html LICENSES.md; do cp "$here/web/$f" "$out/$f"; done
cp "$here/target/wasm32-unknown-unknown/release/skat_wasm.wasm" "$out/skat.wasm"

weights="$here/target/stammtisch.bin"
if [ ! -f "$weights" ] || [ "$(sha256 "$weights")" != "$WEIGHTS_SHA256" ]; then
  rm -f "$weights"
  if curl -fsSL --retry 3 --max-filesize 10000000 -o "$weights.part" "$WEIGHTS_URL"; then
    mv "$weights.part" "$weights"
  else
    rm -f "$weights.part"
  fi
fi
if [ -f "$weights" ]; then
  if [ "$(sha256 "$weights")" != "$WEIGHTS_SHA256" ]; then
    echo "stammtisch.bin: SHA-256 mismatch" >&2
    rm -f "$weights"
    exit 1
  fi
  cp "$weights" "$out/stammtisch.bin"
else
  rm -f "$out/stammtisch.bin"
  echo "warning: no weights for stammtisch: the page offers the other bots" >&2
  if [ "${REQUIRE_WEIGHTS:-0}" = 1 ]; then exit 1; fi
fi

# The bundle's version: a hash of its files. skat-site links play.js?v=VERSION
# and the page passes it on to every file it loads, so that after a deploy a
# browser never mixes cached files of two versions.
version=$(cd "$out" && for f in play.js worker.js play.css skat.wasm stammtisch.bin cards/*.svg; do
  if [ -f "$f" ]; then echo "$f $(sha256 "$f")"; fi
done | sha256 | cut -c1-16)
echo "$version" > "$out/VERSION"
sed -e "s|\"play.css\"|\"play.css?v=$version\"|" -e "s|\"play.js\"|\"play.js?v=$version\"|" \
  "$here/web/index.html" > "$out/index.html"

echo "play page bundle in $out (version $version)"
