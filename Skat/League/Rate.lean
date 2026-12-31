import Skat.League.Queue
import Skat.League.Cross

/-!
# Results from the store of games

Turns the games of the store (`Skat.League.Store`) into the results the
website shows, in the shape of a tournament (`Skat.League.Tournament.merge`):

* `play` and `full`: the ranking and the ratings of the pair matches, which
  are among the line-ups; for `play` also the ratings as declarer and defender
  from all line-ups (`Skat.League.CrossPlay`), under `roles`;
* `cross`: bidding, card play and their interaction (`Skat.League.Cross`).

Only the engines of the registry at their pinned versions count. An engine
that joined later has fewer deals; until it has half of the house agent's in a
league it is listed there as `provisional`.
-/

namespace Skat.League.Rate

open Lean (Json)
open Protocol
open Store Queue
open Tournament (get natOf strOf arrOf fieldsOf fnv JobOut DealOut GameRecord LeagueCounters Participant houseName)

/-- The bootstrap replicates of the ratings by role, whose fits are slow. -/
def roleBoot (boot : Nat) : Nat := min boot 200

/-- A game of the store with its result. -/
structure Result where
  players : Lineup
  bidding : Nat
  played : Played
deriving Inhabited

/-- What every auction of a deal came to; the play league has one, set up by the harness. -/
def auctionsOf (d : DealGames) (deal : Deal) : IO (Array (Option Auctioned)) := do
  if d.league == "play" then
    let some p := patternOf? d.stratum | throw (IO.userError s!"unknown game type {d.stratum}")
    return #[some (ofSetup (setupFor p deal))]
  d.biddings.mapM fun b => return (← replayBidding deal b).1

/-- The games of a deal between engines of `ids`, played again from their cards. -/
def resultsOf (s : Queue.Settings) (d : DealGames) (ids : Std.HashSet String) : IO (Array Result) := do
  let deal := Tournament.dealOf s.seed d.league d.stratum d.deal
  let auctions ← auctionsOf d deal
  (d.games.filter (·.players.all ids.contains)).mapM fun g => do
    match resultOf deal auctions[g.bidding]! g.cards with
    | .ok p => return { players := g.players, bidding := g.bidding, played := p }
    | .error e => throw (IO.userError s!"{d.key}: {e}")

def recordOf (deal : Nat) (a : String) (r : Result) : GameRecord :=
  let p := r.played
  let g : GameRecord := { deal, seatsA := r.players.map (· == a), points := p.points }
  match p.declarer, p.contract, p.result with
  | some d, some c, some res =>
    { g with declarer := some d.val, bid := p.bid, contract := gameName c, won := res.won
             overbid := res.overbid, cardPoints := res.declarerPoints }
  | _, _, _ => g

/-- The duplicate match of `a` against `b` on a deal; `none` unless all six games are there (none is there twice, `DealGames.unique`). -/
def matchOf (deal : Nat) (rs : Array Result) (a b : String) : Option DealOut := Id.run do
  let six := rs.filter fun r => r.players.all (fun x => x == a || x == b) && r.players.contains a && r.players.contains b
  if six.size != 6 then return none
  let mut out : DealOut := { i := deal, aPoints := 0, bPoints := 0, aSeats := 9, bSeats := 9, passed := 0
                             games := six.map (recordOf deal a) }
  for r in six do
    for (p, x) in r.players.zip r.played.points do
      if p == a then out := { out with aPoints := out.aPoints + x } else out := { out with bPoints := out.bPoints + x }
    match r.played.declarer, r.played.result with
    | some d, some res =>
      let k := kindGroup res.contract.kind
      let won := if res.won then 1 else 0
      if r.players[d.val]! == a then out := { out with aDeclared := out.aDeclared.add k 1 won res.score }
      else out := { out with bDeclared := out.bDeclared.add k 1 won res.score }
    | _, _ => out := { out with passed := out.passed + 1 }
  return some out

/-! ## Bidding × card play -/

/-- The rows of a deal of `cross`: every auction of the current bidders with every line-up of
players. A deal that is passed in, or whose contract cannot be played, ends the same with any
players. -/
def rowsOf (s : Queue.Settings) (g : Group) (d : DealGames) (rs : Array Result) : IO (Array Cross.Row) := do
  let deal := Tournament.dealOf s.seed d.league d.stratum d.deal
  let auctions ← auctionsOf d deal
  let pos (ids : Array String) (l : Lineup) : Array Nat := l.map fun x => (ids.findIdx? (· == x)).getD 0
  let seen := (rs.map (·.players)).toList.eraseDups.toArray
  let players := if seen.isEmpty then g.playLineups s d.deal else seen
  let mut out := #[]
  for (l, k) in d.auctions do
    if !l.all g.bidders.contains then continue
    let bidders := pos g.bidders l
    match auctions[k]! with
    | some a =>
      if playable a then
        for r in rs do
          if r.bidding == k then
            out := out.push { bidders, players := pos g.players r.players, points := r.played.points }
        continue
      let p ← IO.ofExcept (resultOf deal (some a) "")
      for q in players do out := out.push { bidders, players := pos g.players q, points := p.points }
    | none => for q in players do out := out.push { bidders, players := pos g.players q, points := #[0, 0, 0] }
  return out

def ratedFields (r : Rating.Rated) : List (String × Json) :=
  [("rating", Lean.toJson (round2 r.rating)), ("stderr", Lean.toJson (round2 r.stderr)),
   ("ci_low", Lean.toJson (round2 r.lo)), ("ci_high", Lean.toJson (round2 r.hi))]

/-- The `cross` league; `name` of an engine id, `sums` of every deal with `games` rows, `deals` by engine id. The bidders and
the players each have the shape of a league: ranking, ratings, pairs. -/
def crossJson (g : Group) (name : String → String) (sums : Array Cross.DealSum) (games : Nat) (dealsOf : String → Nat)
    (boot seed : Nat) : Json :=
  let named (ids : Array String) := Lean.toJson (ids.map name)
  let head := [("bidders", named g.bidders), ("players", named g.players), ("deals", Lean.toJson sums.size),
    ("games", Lean.toJson games), ("equal_margin", Lean.toJson Ranking.equalMargin)]
  match Cross.rate g.bidders.size g.players.size sums boot seed with
  | none => Json.mkObj (head ++ [("error", Json.str "too few games to tell the engines apart")])
  | some r =>
    let part (ids : Array String) (xs : Array Rating.Rated) (r : Ranking.Ranking) : Json :=
      let nameAt (k : Nat) : Json := Json.str ((ids[k]?.map name).getD "")
      Json.mkObj [("equal_margin", Lean.toJson Ranking.equalMargin),
        ("ranking", Tournament.rankingJson (ids.map fun id => { name := name id, hello := none }) r),
        ("ratings", Json.arr ((ids.zip xs).map fun (id, x) =>
          Json.mkObj ([("name", Json.str (name id)), ("deals", Lean.toJson (dealsOf id))] ++ ratedFields x))),
        ("pairs", Json.arr (r.leads.map fun l => Json.mkObj [("a", nameAt l.i), ("b", nameAt l.j),
          ("mean", Lean.toJson (round2 l.diff.rating)), ("stderr", Lean.toJson (round2 l.diff.stderr)),
          ("ci_low", Lean.toJson (round2 l.diff.lo)), ("ci_high", Lean.toJson (round2 l.diff.hi)),
          ("outcome", Json.str l.outcome.name)]))]
    let grid (xs : Array (Array Rating.Rated)) : Json := Json.arr ((g.bidders.zip xs).flatMap fun (b, row) =>
      (g.players.zip row).map fun (p, x) =>
        Json.mkObj ([("bidder", Json.str (name b)), ("player", Json.str (name p))] ++ ratedFields x))
    Json.mkObj (head ++ [("bidding", part g.bidders r.bidding r.bidRanking), ("play", part g.players r.play r.playRanking),
      ("interaction", grid r.interaction), ("values", grid r.values)])

/-! ## Enough deals -/

/-- Half the 95% interval of a mean that is precise enough: `precision` points per seat-game (by default the
margin of equal strength, `Ranking.equalMargin`), or a tenth of the difference if that is more. The rule looks
at the width only, not at whether the interval contains 0, which would favour chance results. -/
def precise (precision mean halfWidth : Float) : Bool := halfWidth ≤ max precision (0.1 * mean.abs)

/-- The differences of every pair of a group on a deal: the duplicate match, in `cross` the duels. -/
def diffsOf (s : Queue.Settings) (g : Group) (d : DealGames) (rs : Array Result) : IO (Array Float) := do
  if g.league == "cross" then
    let rows ← rowsOf s g d rs
    return Cross.duels g.bidders.size (·.bidders) rows ++ Cross.duels g.players.size (·.players) rows
  return (Array.range g.players.size).flatMap fun i => (Array.range i).map fun j =>
    ((matchOf d.deal rs g.players[i]! g.players[j]!).map (·.diff)).getD Rating.notPlayed

/-- Number, sum and sum of squares of the differences of every pair of a group over the deals of the store. -/
def pairSums (s : Queue.Settings) (g : Group) (idx : Index) (ids : Std.HashSet String) : IO (Array (Float × Float × Float)) := do
  let mine := idx.fold (init := #[]) fun xs _ d => if d.league == g.league && d.stratum == g.stratum then xs.push d else xs
  let mut sums : Array (Float × Float × Float) := #[]
  for d in mine do
    let xs ← diffsOf s g d (← resultsOf s d ids)
    if sums.isEmpty then sums := xs.map fun _ => (0.0, 0.0, 0.0)
    sums := sums.zipWith (fun (n, a, b) x => if x.isNaN then (n, a, b) else (n + 1.0, a + x, b + x * x)) xs
  return sums

/--
The standard error of a pair's mean from its `pairSums`: the standard deviation of the per-deal
differences over the root of their number.

It estimates the same quantity as the bootstrap of the ranking (`Ranking.rank`), whose intervals the website
shows. Both take one number per deal, `diffsOf`, and the plain mean of these numbers; for `cross` that number is
`Cross.duels` in both places. The bootstrap draws whole deals, so it, too, knows only the spread between deals. How
many line-ups a deal averages over changes the spread of its number, not the weight of the deal: the numbers of
different deals stay independent, and their variance includes that they are not equally precise. So the
formula holds with any number of line-ups per deal (`testStandardError` compares the two).
-/
def stdErrorOf (n a b : Float) : Float :=
  let mean := a / n
  Float.sqrt (max 0.0 (b / n - mean * mean) / (n - 1.0))

/-- The leagues and game types whose results are precise, for every pair that has `catchUp` deals; an engine
with less catches up on the old deals first. In `cross` a pair of players meets on at least one deal in `thin`. -/
def settled (s : Queue.Settings) (ms : Array Member) (idx : Index) (precision : Float) : IO (Array String) := do
  let ids : Std.HashSet String := Std.HashSet.ofArray (ms.map (·.id))
  let mut out := #[]
  for g in groups s ms do
    let sums ← pairSums s g idx ids
    let least := s.catchUp * weight g.league / (if g.league == "cross" then max 1 s.thin else 1)
    let enough := sums.filter fun (n, _, _) => n ≥ (max 2 least).toFloat
    if !enough.isEmpty && enough.all fun (n, a, b) => precise precision (a / n) (1.96 * stdErrorOf n a b) then
      out := out.push g.key
  return out

/-! ## The results -/

/-- The participants of the registry entries `entries` (name and version) as the store knows
them, the house agent first. Entries that never ran, or failed, do not take part. -/
def membersOf (files : Array File) (entries : Array Engine) : Array Member :=
  #[{ engine := house }] ++ entries.filterMap fun e => do
    let j ← lastEntry files e
    if get j ["error"] != .null then none else some { engine := e, hello := some (← Tournament.helloOf j) }

/-- The results of the store for the entries of the registry. -/
def results (s : Queue.Settings) (files : Array File) (entries : Array Engine) (boot : Nat)
    (date commit : String) : IO Json := do
  let ms := membersOf files entries
  let idx := index files
  let ids : Std.HashSet String := Std.HashSet.ofArray (ms.map (·.id))
  let name (id : String) : String := ((ms.find? (·.id == id)).map (·.engine.name)).getD id
  let gs := groups s ms
  let mut outs : Array JobOut := #[]
  let mut seats : Array CrossPlay.GameOut := #[]
  let mut cross : List (String × Json) := []
  let mut deals : Array (String × Nat) := #[]
  let mut provisional : List (String × Json) := []
  let ps := ms.filter (·.can "play") |>.map (·.id)
  for g in gs do
    let mine := (idx.fold (init := #[]) fun xs _ d =>
      if d.league == g.league && d.stratum == g.stratum then xs.push d else xs).qsort (·.deal < ·.deal)
    let count (id : String) : Nat := (mine.filter fun d => d.players.contains id || d.bidders.contains id).size
    let most := count house.id
    deals := if deals.any (·.1 == g.league) then deals.map fun (l, n) => (l, if l == g.league then max n most else n)
      else deals.push (g.league, most)
    let late := (g.players ++ g.bidders.filter (!g.players.contains ·)).filter fun id => 2 * count id < most
    if !late.isEmpty then
      provisional := provisional ++ [(s!"{g.league}|{g.stratum}", Lean.toJson (late.map name))]
    let mut sums : Array Cross.DealSum := #[]
    let mut games := 0
    let mut pairs : Array (String × String × Array DealOut) := #[]
    for j in [1:g.players.size] do
      for i in [0:j] do pairs := pairs.push (g.players[j]!, g.players[i]!, #[])
    for d in mine do
      let rs ← resultsOf s d ids
      if g.league == "cross" then
        let r ← rowsOf s g d rs
        if !r.isEmpty then
          sums := sums.push (Cross.dealSum g.bidders.size g.players.size r)
          games := games + r.size
        continue
      pairs := pairs.map fun (a, b, ds) => match matchOf d.deal rs a b with
        | some x => (a, b, ds.push x)
        | none => (a, b, ds)
      if g.league == "play" then
        seats := seats ++ rs.map fun r =>
          { stratum := g.stratum, deal := d.deal, seats := r.players.map fun x => (ps.findIdx? (· == x)).getD 0
            declarer := (r.played.declarer.map (·.val)).getD 0, points := r.played.points }
    if g.league == "cross" then
      cross := [("cross", crossJson g name sums games count boot (fnv s!"{s.seed}/cross/bootstrap").toNat)]
    outs := outs ++ pairs.filterMap fun (a, b, ds) => if ds.isEmpty then none else
      some { job := { league := g.league, stratum := g.stratum, a := name a, b := name b, hi := ds.size }, deals := ds }
  let t : Tournament.Settings := { leagues := #["open", "play", "full"], games := s.games, deals, seed := s.seed, boot }
  let part (l : String) : Array Participant :=
    (ms.filter (·.can l)).map fun m => { name := m.engine.name, hello := m.hello }
  let mut leagues : List (String × Json) := []
  for l in ["play", "full"] do
    if !gs.any (·.league == l) then continue
    let mut j := Tournament.leagueJson t l (part l) outs
    if l == "play" then
      let cs : CrossPlay.Settings := { games := s.games, seed := s.seed, boot := roleBoot boot }
      let sts := (gs.filter (·.league == "play")).map fun g =>
        (g.stratum, g.players.map fun x => (ps.findIdx? (· == x)).getD 0)
      let seed := (fnv s!"{s.seed}/crossplay/bootstrap").toNat
      let names := ps.map name
      -- nearly all of the time goes into the bootstrap of the win model, so the ratings of all game types
      -- and of each one are fitted at the same time; every one has its own seed
      let games := seats
      let overall := Task.spawn fun _ => CrossPlay.ratingsJson cs names sts games seed
      let byGame := (if sts.size ≤ 1 then [] else sts.toList).map fun st => (st.1, Task.spawn fun _ =>
        CrossPlay.ratingsJson cs names #[st] games (seed + 3 + (fnv st.1).toNat % 1000000))
      j := j.setObjVal! "roles" (Json.mkObj [("ratings", overall.get),
        ("by_game", Json.mkObj (byGame.map fun (g, r) => (g, r.get)))])
    leagues := leagues ++ [(l, j)]
  -- the submissions: what the last run found, the counters of all runs with this version
  let subs := entries.map fun e =>
    match lastEntry files e with
    | none => Json.mkObj [("name", Json.str e.name), ("version", Json.str e.version),
      ("error", Json.str "not run yet"), ("capabilities", Json.arr #[]), ("games", Json.arr #[])]
    | some last =>
    if get last ["error"] != .null then last else
    let all := files.flatMap fun f => f.header.submissions.filter fun x =>
      strOf (get x ["name"]) == e.name && strOf (get x ["version"]) == e.version && get x ["error"] == .null
    let sum (k : String) : Nat := all.foldl (fun acc x => acc + natOf (get x [k])) 0
    let top (k : String) : Nat := all.foldl (fun acc x => max acc (natOf (get x [k]))) 0
    let hello := Tournament.helloOf last
    let counters (l : String) : LeagueCounters :=
      all.foldl (fun c x => c.merge (LeagueCounters.ofJson (get x ["leagues", l]))) {}
    let solved := all.reverse.findSome? fun x => match get x ["open"] with
      | .null => none
      | o => some ("open", o)
    let plays := Queue.leagues.toList.filterMap fun l =>
      if !gs.any (fun g => g.league == l && (g.players ++ g.bidders).contains e.id) then none
      else if l == "cross" then
        let c := counters l
        some (l, Json.mkObj [("invalid", Lean.toJson c.invalid), ("invalid_examples", Json.arr c.invalidExamples),
          ("delegated", Lean.toJson c.delegated), ("time_bidding", c.bidding.timing), ("time_play", c.play.timing)])
      else if hello.any (capableOf · l) then
        some (l, Tournament.vsHouse l (Tournament.strata t l) outs e.name (counters l))
      else none
    let keep := (fieldsOf last).filter fun (k, _) =>
      !["leagues", "open", "peak_memory_kb", "oom_kills", "failures"].contains k
    Json.mkObj (keep ++ [("peak_memory_kb", Lean.toJson (top "peak_memory_kb")),
      ("oom_kills", Lean.toJson (sum "oom_kills")), ("failures", Lean.toJson (sum "failures")),
      ("leagues", Json.mkObj (solved.toList ++ plays))])
  let config := ((files.back?.map (·.header.config)).getD .null)
  let games := idx.fold (init := 0) fun n _ d => n + d.games.size
  let play := ((deals.find? (·.1 == "play")).map (·.2)).getD 0
  return Json.mkObj [("kind", Json.str "tournament"), ("protocol", Lean.toJson version),
    ("lean", Json.str Lean.versionString), ("date", Json.str date), ("commit", Json.str commit),
    ("config", Json.mkObj (fieldsOf config ++ [("leagues", Lean.toJson #["open", "play", "cross", "full"]),
      ("games", Lean.toJson s.games), ("seed", Lean.toJson s.seed), ("boot", Lean.toJson boot),
      ("deals", Lean.toJson play),
      ("deals_by_league", Json.mkObj (deals.toList.map fun (l, n) => (l, Lean.toJson n)))])),
    ("store", Json.mkObj [("games", Lean.toJson games), ("harness", Lean.toJson harnessVersion),
      ("files", Lean.toJson files.size), ("duplicates", Lean.toJson (duplicates files idx))]),
    ("submissions", Json.arr subs),
    ("tournament", Json.mkObj [("boot", Lean.toJson boot), ("provisional", Json.mkObj provisional),
      ("leagues", Json.mkObj (leagues ++ cross))])]

end Skat.League.Rate
