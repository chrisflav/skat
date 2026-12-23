import Skat.League.Tournament

/-!
# Cross-play ratings

A tournament (`Skat.League.Tournament`) plays every pair of participants: one
alone against two copies of the other. A participant therefore always defends
next to a copy of itself. Copies of an engine can share conventions that mean
nothing to anyone else (engines trained in self-play learn such conventions
easily), and the pair ratings reward them, although they say nothing about how
the engine defends next to another partner.

Cross-play plays every deal of the play league with **every assignment of the
participants to the three seats**, copies included: `n³` games per deal for `n`
participants. Every participant declares against every pair of defenders and
defends next to every partner. The pair matches of the tournament are among
these games, so the pair ratings can be computed from the same games
(`pairStrata`) and compared.

**Model.** For a game of deal `d` with declarer `x` and defenders `y` and `z`,
let `m` be the declarer's **margin**: the Seeger-Fabian points of the declarer
minus those of one defender (both defenders score the same). Then

`m = μ d + dec x - def y - def z - [y = z] · self y + ε`

* `μ d`, a fixed effect per deal and game type, absorbs the cards (as in a
  duplicate match), so only the differences between the games of a deal count;
* `dec x`: how much more margin `x` makes as declarer than the house agent;
* `def y`: how much margin `y` takes off the declarer as one of the defenders,
  next to any partner, more than the house agent;
* `self y`: how much margin two copies of `y` take off the declarer on top of
  `2 · def y`, the part of the defence that needs a partner that is a copy.
  It holds every departure from additivity of two copies, not only shared
  conventions: a game can be lost only once, so two weak defenders cost less
  than twice one (a random player's bonus is large and positive). Between
  engines of similar strength it mostly measures the conventions.

The house agent has `dec 0 = def 0 = 0`. The self-partner bonuses are
identified with at least three participants (the bonus of the house agent then
follows from the mixed pairs of defenders). With fewer, the house agent's bonus
is fixed at 0 as well and the result says so (`house_self_fixed`). **Overall**
is `(dec + 2 · def) / 3`: margin per seat-game better than the house agent,
with foreign partners, as a participant declares in a third of its seats.

The coefficients are the least-squares fit of all games, the deal effects taken
out by subtracting every deal's means (`dealNormal`). The uncertainty comes from
the same seeded bootstrap over deals as the tournament's ratings: the deals of
every game type are resampled with replacement and the model is fitted again.
-/

namespace Skat.League.CrossPlay

open Lean (Json)
open Protocol AI

structure Settings where
  games : Array String := #["suit", "grand", "null"]
  /-- Deals per game type. -/
  deals : Nat := 20
  seed : Nat := 1
  /-- Bootstrap replicates. -/
  boot : Nat := 1000
deriving Inhabited

/-! ## Games -/

/-- One game of a deal: the participants by seat and the points of the seats. -/
structure GameOut where
  /-- The game type (stratum). -/
  stratum : String
  deal : Nat
  /-- Participant (index) by seat: forehand, middlehand, rearhand. -/
  seats : Array Nat
  /-- Seat of the declarer. -/
  declarer : Nat
  /-- Seeger-Fabian points by seat. -/
  points : Array Int
deriving Inhabited, BEq, Repr

/-- The participant who declared. -/
def GameOut.decl (g : GameOut) : Nat := g.seats[g.declarer]!

/-- The defending participants: the seat after the declarer first. -/
def GameOut.defenders (g : GameOut) : Nat × Nat :=
  (g.seats[(g.declarer + 1) % 3]!, g.seats[(g.declarer + 2) % 3]!)

/-- Points of the declarer minus those of a defender. -/
def GameOut.margin (g : GameOut) : Float :=
  Float.ofInt (g.points[g.declarer]! - g.points[(g.declarer + 1) % 3]!)

def GameOut.json (g : GameOut) : Json :=
  Json.arr (#[Json.str g.stratum, Lean.toJson g.deal] ++ g.seats.map Lean.toJson ++
    #[Lean.toJson g.declarer] ++ g.points.map Lean.toJson)

/-- The game types the participants play, each with its pattern and the participants that
support it (indices); participant `k` narrows the pattern to the kinds all before it support. -/
def strata (games : Array String) (ps : Array Tournament.Participant) : Array (String × Pattern × Array Nat) :=
  games.filterMap fun g => do
    let p0 ← patternOf? g
    let (p, ms) := ps.zipIdx.foldl (init := (p0, (#[] : Array Nat))) fun (p, ms) (q, k) =>
      match q.hello with
      | none => (p, ms.push k)
      | some h => match restrict h p with
        | some p' => (p', ms.push k)
        | none => (p, ms)
    if ms.size < 2 then none else some (g, p, ms)

/-- Every assignment of the participants `ms` to the three seats, copies included. -/
def lineups (ms : Array Nat) : Array (Array Nat) :=
  ms.flatMap fun a => ms.flatMap fun b => ms.map fun c => #[a, b, c]

/-! ## The model -/

/-- The columns of a game: `dec k` at `k`, `def k` at `n + k`, `self k` at `2n + k`. -/
def features (n : Nat) (g : GameOut) : Array Float := Id.run do
  let (y, z) := g.defenders
  let mut x := Array.replicate (3 * n) 0.0
  x := x.modify g.decl (· + 1.0)
  x := x.modify (n + y) (· - 1.0)
  x := x.modify (n + z) (· - 1.0)
  if y == z then x := x.modify (2 * n + y) (· - 1.0)
  return x

/-- The normal equations of some games: `XᵀX`, `Xᵀy`, `yᵀy` and the number of games. -/
structure Normal where
  a : Array (Array Float)
  b : Array Float
  yy : Float := 0.0
  games : Nat := 0
  deals : Nat := 0
deriving Inhabited

def Normal.zero (m : Nat) : Normal :=
  { a := Array.replicate m (Array.replicate m 0.0), b := Array.replicate m 0.0 }

def Normal.add (p q : Normal) : Normal :=
  { a := (p.a.zip q.a).map fun (r, s) => (r.zip s).map fun (x, y) => x + y
    b := (p.b.zip q.b).map fun (x, y) => x + y
    yy := p.yy + q.yy, games := p.games + q.games, deals := p.deals + q.deals }

/-- The normal equations of the games of one deal, with the deal's means taken out. -/
def dealNormal (n : Nat) (gs : Array GameOut) : Normal := Id.run do
  let m := 3 * n
  let xs := gs.map (features n)
  let ys := gs.map (·.margin)
  let k := (max 1 gs.size).toFloat
  let mx := (List.range m).toArray.map fun c => xs.foldl (fun acc x => acc + x[c]!) 0.0 / k
  let my := ys.foldl (· + ·) 0.0 / k
  let mut out := { Normal.zero m with deals := 1 }
  for (x, y) in xs.zip ys do
    let dx := (x.zip mx).map fun (u, v) => u - v
    let dy := y - my
    out := { out with
      a := (out.a.zip dx).map fun (row, u) => (row.zip dx).map fun (r, v) => r + u * v
      b := (out.b.zip dx).map fun (r, u) => r + u * dy
      yy := out.yy + dy * dy, games := out.games + 1 }
  return out

/--
Least squares with the columns `fixed` at 0; `none` if the system is singular.
Columns without data (a participant that never played) are `none`.
-/
def solveNormal (n : Nat) (t : Normal) (fixed : Array Nat) : Option (Array (Option Float)) := do
  let m := 3 * n
  let free := (List.range m).toArray.filter fun c => !fixed.contains c && t.a[c]![c]! > 1e-9
  let x ← Rating.solve (free.map fun r => free.map fun c => t.a[r]![c]!) (free.map (t.b[·]!))
  return (List.range m).toArray.map fun c =>
    if fixed.contains c then some 0.0 else (free.findIdx? (· == c)).map (x[·]!)

/-- The anchors: the house agent's `dec` and `def`, and with `houseSelf` its `self`. -/
def fixedColumns (n : Nat) (houseSelf : Bool) : Array Nat :=
  if houseSelf then #[0, n, 2 * n] else #[0, n]

/-- The coefficients and whether the house agent's self-partner bonus had to be fixed. -/
def fit (n : Nat) (t : Normal) : Option (Array (Option Float) × Bool) :=
  match solveNormal n t (fixedColumns n false) with
  | some c => some (c, false)
  | none => (solveNormal n t (fixedColumns n true)).map (·, true)

/-- Standard deviation of the residuals (deal effects and coefficients fitted). -/
def residualSd (t : Normal) (coef : Array (Option Float)) : Float :=
  let beta := coef.map (·.getD 0.0)
  let params := (coef.filter (·.isSome)).size
  let ab := t.a.map fun row => (row.zip beta).foldl (fun acc (r, x) => acc + r * x) 0.0
  let quad := (beta.zip ab).foldl (fun acc (x, y) => acc + x * y) 0.0
  let lin := (beta.zip t.b).foldl (fun acc (x, y) => acc + x * y) 0.0
  let rss := max 0.0 (t.yy - 2.0 * lin + quad)
  let dof := t.games - t.deals - params
  if dof == 0 then 0.0 else Float.sqrt (rss / dof.toFloat)

/-- A rating with the bootstrap replicates of it. -/
def rated (point : Float) (reps : Array Float) : Rating.Rated :=
  let xs := reps.qsort (· < ·)
  if xs.isEmpty then { rating := point, stderr := 0.0, lo := point, hi := point }
  else { rating := point, stderr := Rating.stdDev xs, lo := Rating.quantile xs 0.025
         hi := Rating.quantile xs 0.975 }

/-- The components of every participant: declarer, defender, self-partner bonus, overall. -/
structure Components where
  dec : Option Rating.Rated
  dfn : Option Rating.Rated
  self : Option Rating.Rated
  overall : Option Rating.Rated
deriving Inhabited

/-- The result of a fit with its bootstrap. -/
structure Result where
  components : Array Components
  houseSelfFixed : Bool
  residualSd : Float
  games : Nat
deriving Inhabited

/--
Fit the deals of every stratum (`strata[s][d]`, the normal equations of deal `d`)
and bootstrap them, `boot` replicates seeded by `seed`.
-/
def rate (n : Nat) (strata : Array (Array Normal)) (boot seed : Nat) : Option Result := do
  let total := strata.foldl (fun t ds => ds.foldl Normal.add t) (Normal.zero (3 * n))
  let (point, houseSelf) ← fit n total
  let fixed := fixedColumns n houseSelf
  let overallOf (c : Array (Option Float)) (k : Nat) : Option Float := do
    let d ← c[k]!
    let f ← c[n + k]!
    return (d + 2.0 * f) / 3.0
  -- replicates: 3n columns, then n overall ratings
  let mut reps : Array (Array Float) := Array.replicate (4 * n) #[]
  let mut g := Rng.ofSeed seed
  for _ in [0:boot] do
    let mut t := Normal.zero (3 * n)
    for ds in strata do
      for _ in [0:ds.size] do
        let (k, g') := g.below (max 1 ds.size)
        g := g'
        t := t.add ds[k]!
    let some c := solveNormal n t fixed | continue
    for col in [0:3 * n] do
      if let some x := c[col]! then reps := reps.modify col (·.push x)
    for k in [0:n] do
      if let some x := overallOf c k then reps := reps.modify (3 * n + k) (·.push x)
  let comp (col : Nat) : Option Rating.Rated := point[col]!.map (rated · reps[col]!)
  let components := (List.range n).toArray.map fun k =>
    { dec := comp k, dfn := comp (n + k), self := comp (2 * n + k)
      overall := (overallOf point k).map (rated · reps[3 * n + k]!) }
  return { components, houseSelfFixed := houseSelf, residualSd := residualSd total point
           games := total.games }

/-! ## The pair ratings of the same games -/

/--
The pair match of `i` and `j` within the games of a deal, as in the tournament:
points per seat-game of `i` minus those of `j` over the six games where one of
them sits alone against two copies of the other; `none` if a game is missing.
-/
def pairDiff (gs : Array GameOut) (i j : Nat) : Option Float := do
  let sel := gs.filter fun g => g.seats.all (fun s => s == i || s == j) &&
    g.seats.contains i && g.seats.contains j
  if sel.size != 6 then none
  let sum (who : Nat) : Int × Nat := sel.foldl (init := (0, 0)) fun (p, c) g =>
    (g.seats.zip g.points).foldl (init := (p, c)) fun (p, c) (s, x) =>
      if s == who then (p + x, c + 1) else (p, c)
  let (pi, ci) := sum i
  let (pj, cj) := sum j
  return Float.ofInt pi / (max 1 ci).toFloat - Float.ofInt pj / (max 1 cj).toFloat

/-- The tournament's strata of pair results, from the games of every deal of every stratum. -/
def pairStrata (members : Array (Array Nat)) (deals : Array (Array (Array GameOut))) :
    Array Rating.Stratum :=
  (members.zip deals).map fun (ms, ds) =>
    let prs := ms.flatMap fun a => (ms.filter (· < a)).filterMap fun b =>
      let diffs := ds.filterMap (pairDiff · a b)
      if diffs.size != ds.size || diffs.isEmpty then none else some (a, b, diffs)
    { deals := ds.size, pairs := prs }

/-! ## Report -/

def ratedJson (r : Option Rating.Rated) : Json :=
  match r with
  | some r => Json.mkObj [("rating", Lean.toJson (round2 r.rating)), ("stderr", Lean.toJson (round2 r.stderr)),
      ("ci_low", Lean.toJson (round2 r.lo)), ("ci_high", Lean.toJson (round2 r.hi))]
  | none => .null

/-- Ratings of the participants from the games of the given strata. -/
def ratingsJson (s : Settings) (names : Array String) (sts : Array (String × Array Nat))
    (gs : Array GameOut) (seed : Nat) : Json := Id.run do
  let n := names.size
  let deals := sts.map fun (st, _) =>
    (List.range s.deals).toArray.filterMap fun i =>
      let d := gs.filter fun g => g.stratum == st && g.deal == i
      if d.isEmpty then none else some d
  let normals := deals.map (·.map (dealNormal n))
  let pairs := Rating.rate n (pairStrata (sts.map (·.2)) deals) s.boot (seed + 1)
  let some r := rate n normals s.boot seed
    | return Json.mkObj [("error", Json.str "the model cannot be fitted to these games")]
  let played (k : Nat) : Nat := gs.foldl (fun acc g => if g.seats.contains k then acc + 1 else acc) 0
  let rows := (List.range n).toArray.filterMap fun k =>
    if played k == 0 then none else
    let c := r.components[k]!
    some (Json.mkObj [("name", Json.str names[k]!), ("games", Lean.toJson (played k)),
      ("pair", ratedJson (pairs[k]?.join)), ("declarer", ratedJson c.dec), ("defender", ratedJson c.dfn),
      ("self_partner", ratedJson c.self), ("overall", ratedJson c.overall)])
  return Json.mkObj [("ratings", Json.arr rows), ("games", Lean.toJson r.games),
    ("residual_sd", Lean.toJson (round2 r.residualSd)), ("house_self_fixed", Lean.toJson r.houseSelfFixed)]

/-- The results of a cross-play run: ratings pooled and by game type, and every game. -/
def report (s : Settings) (names : Array String) (sts : Array (String × Array Nat))
    (gs : Array GameOut) : Json :=
  let seed := (Tournament.fnv s!"{s.seed}/crossplay/bootstrap").toNat
  Json.mkObj [("kind", Json.str "crossplay"),
    ("config", Json.mkObj [("games", Lean.toJson s.games), ("deals", Lean.toJson s.deals),
      ("seed", Lean.toJson s.seed), ("boot", Lean.toJson s.boot)]),
    ("participants", Lean.toJson names),
    ("strata", Json.mkObj (sts.toList.map fun (st, ms) => (st, Lean.toJson (ms.map (names[·]!))))),
    ("ratings", ratingsJson s names sts gs seed),
    ("by_game", if sts.size ≤ 1 then Json.mkObj [] else
      Json.mkObj (sts.toList.map fun (st, ms) =>
        (st, ratingsJson s names #[(st, ms)] gs (seed + 2 + (Tournament.fnv st).toNat % 1000000)))),
    ("game_records", Json.arr (gs.map (·.json)))]

/-! ## Running -/

/--
Play every deal of every stratum with every lineup of its participants; agents
come from `factory k` for participant `k` (the seat `k` agent of a deal gets the
seed `7 · dealSeed + k`, as in the tournament). The deals are the play league's
deals of the tournament with the same seed. Returns the strata (name and
participants) and the games.
-/
def run (s : Settings) (ps : Array Tournament.Participant) (factory : Nat → IO AgentFactory)
    (parallel : Nat) : IO (Array (String × Array Nat) × Array GameOut) := do
  let sts := strata s.games ps
  let items := sts.flatMap fun (g, p, ms) => (List.range s.deals).toArray.map fun i => (g, p, ms, i)
  let done ← IO.mkRef 0
  let res ← Tournament.pool items parallel fun (g, p, ms, i) => do
    let setup := setupFor p (Tournament.dealOf s.seed "play" g i)
    let seed := Tournament.dealSeed s.seed "play" g i
    let mut out : Array GameOut := #[]
    for lu in lineups ms do
      let mk (k : Nat) : IO Agent := do (← factory lu[k]!) (seed * 7 + k)
      let agents : Vector Agent 3 := #v[← mk 0, ← mk 1, ← mk 2]
      let r ← playSetup agents setup
      out := out.push { stratum := g, deal := i, seats := lu, declarer := setup.declarer.val
                        points := r.tournamentPoints }
    let n ← done.modifyGet fun n => (n + 1, n + 1)
    if n % 10 == 0 || n == items.size then
      IO.eprintln s!"  crossplay: {n}/{items.size} deals"
    return out
  return (sts.map fun (g, _, ms) => (g, ms), res.flatten)

/-- The factory of the participants of the play league: the house agent and the entrants. -/
def entrantFactory (ps : Array Tournament.Participant) (entrants : Array Tournament.Entrant) (k : Nat) : IO AgentFactory := do
  let some p := ps[k]? | throw (IO.userError s!"no participant {k}")
  if p.hello.isNone then return houseAgent
  let some e := entrants.find? (·.name == p.name) | throw (IO.userError s!"unknown participant {p.name}")
  let some tally := (e.tallies.find? (·.1 == "play")).map (·.2) | throw (IO.userError "no tally for play")
  return fun seed => do seatAgent e.sub e.hello tally seed (← houseAgent seed) false true

end Skat.League.CrossPlay
