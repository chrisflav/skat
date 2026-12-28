import Skat.League.Site

open Lean (Json)
open Skat.League.Site

/-! `skat-site`: the leaderboard website from the results of `skat-league run --json`. -/

def usage : String :=
  "usage: skat-site --runs DIR --out DIR [--games DIR] [--repo URL] [--methods FILE]

Reads every RUN.json in --runs (results of `skat-league run --json`) and writes
the static site to --out, with the runs copied to OUT/data/runs/ and their list
to OUT/data/runs.json.

options:
  --runs DIR      results, one JSON file per run (names [A-Za-z0-9._-]+.json)
  --out DIR       output directory
  --games DIR     the store of games (*.jsonl.gz), copied to OUT/data/games/ with
                  the list of its files in OUT/data/games.json
  --repo URL      this repository, for links to in-repo submissions
                  (default https://github.com/chrisflav/skat)
  --methods FILE  HTML fragment of the methods page (default docs/site/methods.html)"

structure Options where
  runs : Option String := none
  out : Option String := none
  games : Option String := none
  repo : String := "https://github.com/chrisflav/skat"
  methods : String := "docs/site/methods.html"

def parse : List String → Options → Except String Options
  | [], o => .ok o
  | "--runs" :: v :: rest, o => parse rest { o with runs := some v }
  | "--out" :: v :: rest, o => parse rest { o with out := some v }
  | "--games" :: v :: rest, o => parse rest { o with games := some v }
  | "--repo" :: v :: rest, o => parse rest { o with repo := v }
  | "--methods" :: v :: rest, o => parse rest { o with methods := v }
  | f :: _, _ => .error s!"unknown or incomplete option {f}"

def main (args : List String) : IO UInt32 := do
  let o ← match parse args {} with
    | .ok o => pure o
    | .error e =>
      IO.eprintln e
      IO.eprintln usage
      return 2
  let (some runsDir, some out) := (o.runs, o.out) | IO.eprintln usage; return 2
  let mut runs := #[]
  for e in ← System.FilePath.readDir runsDir do
    if !validRunFile e.fileName then
      if e.fileName.endsWith ".json" then IO.eprintln s!"skipping {e.fileName}: not a valid run name"
      continue
    match Json.parse (← IO.FS.readFile e.path) with
    | .ok j => runs := runs.push { file := e.fileName, json := j }
    | .error err => IO.eprintln s!"skipping {e.fileName}: {err}"
  let methods ← IO.FS.readFile o.methods
  let out : System.FilePath := out
  for (path, content) in generate o.repo runs methods do
    let f := out / path
    if let some d := f.parent then IO.FS.createDirAll d
    IO.FS.writeFile f content
  IO.FS.createDirAll (out / "data" / "runs")
  for r in runs do
    IO.FS.writeFile (out / "data" / "runs" / r.file) (r.json.pretty ++ "\n")
  if let some dir := o.games then
    let names : Array String := (← System.FilePath.readDir dir).map (·.fileName)
    let names := (names.filter fun n => n.endsWith ".jsonl.gz" && Skat.League.validName n).qsort (· < ·)
    IO.FS.createDirAll (out / "data" / "games")
    for n in names do
      IO.FS.writeBinFile (out / "data" / "games" / n) (← IO.FS.readBinFile (System.FilePath.mk dir / n))
    IO.FS.writeFile (out / "data" / "games.json") ((Json.arr (names.map (Json.str ·))).compress ++ "\n")
  IO.println s!"wrote the site of {runs.size} runs to {out}"
  return 0
