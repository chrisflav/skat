import Skat.League.Store
import Skat.League.CrossPlay

/-!
# What to play next

The leaderboard plays whatever its store of games (`Skat.League.Store`) lacks,
the most useful first, until its time is up.

**Leagues.**

* `play`: card play in games the harness sets up, one stratum per game type.
  Every line-up of the participants that support all of the game type.
* `cross`: bidding × card play. Every seat has a bidder and a player, which may
  be different engines. Three bidders hold the auction, and all line-ups of
  bidders that come to the same auction (the same answers, contract and
  discard) share the games played after it.
* `full`: whole deals, every pair of engines in all six seatings. The same
  process bids and plays, as in a real game.

**Line-ups.** All `n³` of them are too many for many engines, so every deal has
one part in `thin` of them (`lineups`). Whether a line-up is played on a deal
depends on its engines and the number of the deal only, never on who else takes
part: engines can join, leave or change places in the registry, and the store
still ends up with the same games as if all had been there from the start. The
six orders of a line-up are played on the same deal, so on every deal each of
its engines is equally often in every seat; and any `thin` deals in a row have
every line-up exactly once, so every two engines meet equally often. The play
league always has the line-ups of at most two engines, which its pair ratings
need. In `cross` the bidders take turns with the deal and the players with every
`thin`-th deal, so that `thin²` deals have every line-up of bidders with every
line-up of players.

**New engines.** A deal remembers which engines are done with it. A new engine
(or version) plays the line-ups it is part of on deals the others have
finished, so it is compared on the same cards, and no game is ever played again.

**Order.** First every engine gets the `first` deals of every league; then
engines that joined late catch up, up to `catchUp` deals; then new deals for
everyone, until the results are precise enough (`Skat.League.Rate.settled`) or `target` is
reached; then the late engines get the rest of the old deals. Within a step the leagues advance together, `cross` and `full` twice
as fast as a game type of `play`. A submission that already caught up with
another version within `restDays` only gets the first deals until then, so
that frequent updates do not use up the time of the others. Only playing old
deals of the others counts as catching up (`caughtUp`), not taking part in new
ones: the first update of an engine that was there all along catches up at once.

**Deals that a failed shard did not play** are new deals again for the next run
that plays new ones. Once a league is settled they are not needed, and are left
out; only the first deals are always filled in.
-/

namespace Skat.League.Queue

open Lean (Json)
open Protocol AI
open Store
open Tournament (natOf strOf arrOf fieldsOf fnv dealSeed)

def leagues : Array String := #["play", "cross", "full"]

structure Settings where
  /-- The leagues to play. -/
  leagues : Array String := leagues
  /-- Game types of the play league. -/
  games : Array String := #["suit", "grand", "null"]
  seed : Nat := 1
  /-- Deals every new engine gets first (`cross` and `full`: twice as many). -/
  first : Nat := 50
  /-- Deals up to which a new engine catches up with the others (`cross` and `full`: twice). -/
  catchUp : Nat := 500
  /-- New deals (`cross` and `full`: twice); 0: only what is missing, which in a league without any
  games is its first deals. -/
  growth : Nat := 5000
  /-- Deals after which there are no new ones in any case (`cross` and `full`: twice). -/
  target : Nat := 5000
  /-- Leagues and game types that get no new deals (`Group.key`), as their results are precise. -/
  settled : Array String := #[]
  restDays : Nat := 28
  /-- One part in `thin` of the line-ups is played on a deal; 1: all of them. What a deal of the store
  has follows from it (`DealGames.covers`), so a store must be filled with the same number throughout:
  raise `Store.harnessVersion` when the default changes. -/
  thin : Nat := 4
deriving Inhabited

/-- How fast a league advances. -/
def weight (league : String) : Nat := if league == "play" then 1 else 2

/-! ## Participants -/

/-- An engine that takes part: the house agent (`hello = none`) or a submission. -/
structure Member where
  engine : Engine
  hello : Option Hello := none
deriving Inhabited

def Member.id (m : Member) : String := m.engine.id

/-- A league and game type with its participants. -/
structure Group where
  league : String
  stratum : String
  /-- The harness sets up games of this pattern (`play`). -/
  pattern : Option Pattern := none
  bidders : Array String := #[]
  players : Array String
deriving Inhabited

def Group.key (g : Group) : String := s!"{g.league}|{g.stratum}"

def Member.can (m : Member) (league : String) : Bool := m.hello.all (capableOf · league)

def Member.supports (m : Member) (p : Pattern) : Bool := m.hello.all (CrossPlay.supportsAll · p)

/-- The groups in which there is something to compare. `ms`: the house agent first. -/
def groups (s : Settings) (ms : Array Member) : Array Group :=
  let play := s.games.filterMap fun g => (patternOf? g).map fun p =>
    { league := "play", stratum := g, pattern := some p
      players := (ms.filter fun m => m.can "play" && m.supports p).map (·.id) : Group }
  let everything := #["suit", "grand", "null"].filterMap patternOf?
  let cross : Group :=
    { league := "cross", stratum := "deals", bidders := (ms.filter (·.can "bidding")).map (·.id)
      players := (ms.filter fun m => m.can "play" && everything.all m.supports).map (·.id) }
  let full : Group := { league := "full", stratum := "deals", players := (ms.filter (·.can "full")).map (·.id) }
  (play ++ #[cross, full]).filter fun g => s.leagues.contains g.league && (g.players.size ≥ 2 || g.bidders.size ≥ 2)

/-! ## Line-ups -/

/-- When it is a line-up's turn: a hash of its engines, the same for all their orders. The upper bits,
because the lowest ones of `fnv` are little more than a parity. -/
def turnOf (l : Lineup) : Nat := (fnv (" ".intercalate (l.qsort (· < ·)).toList) >>> 32).toNat

/-- The line-ups of `ids` whose turn it is in round `round`, one part in `thin`, and those that satisfy `keep`. -/
def lineups (ids : Array String) (thin round : Nat) (keep : Lineup → Bool := fun _ => false) : Array Lineup :=
  let n := ids.size
  (Array.range (n * n * n)).filterMap fun k =>
    let l := #[ids[k / (n * n)]!, ids[k / n % n]!, ids[k % n]!]
    if thin ≤ 1 || keep l || (turnOf l + round) % thin == 0 then some l else none

/-- The number of different engines. -/
def distinct (l : Lineup) : Nat := l.toList.eraseDups.length

/-- The line-ups of players of a group on a deal. -/
def Group.playLineups (s : Settings) (g : Group) (deal : Nat) : Array Lineup :=
  match g.league with
  | "play" => lineups g.players s.thin deal (distinct · ≤ 2)
  | "cross" => lineups g.players s.thin (deal / max 1 s.thin)
  | _ => (lineups g.players 1 deal).filter (distinct · == 2)

/-- The line-ups of bidders (`cross`). -/
def Group.bidLineups (s : Settings) (g : Group) (deal : Nat) : Array Lineup :=
  lineups g.bidders s.thin deal

/-! ## The queue -/

/-- A deal to play, for these participants. -/
structure Item where
  group : Group
  deal : Nat
  /-- 0: the first deals of new engines, 1: catching up, 2: new deals, 3: catching up on the rest. -/
  step : Nat
  /-- Order within the step. -/
  rank : Nat
deriving Inhabited

def Item.key (i : Item) : String := s!"{i.group.league}|{i.group.stratum}|{i.deal}"

/-- Are there line-ups on the deal that were not played? -/
def Group.missing (g : Group) (d : DealGames) : Bool := !d.covers g.bidders g.players

/-- Days since 0000-03-01 of a date `YYYY-MM-DD...`. -/
def dayOf (date : String) : Option Nat := do
  let [y, m, d] := (((date.take 10).toString.splitOn "-").filterMap (·.toNat?)) | none
  let (y, m) := if m ≤ 2 then (y - 1, m + 9) else (y, m - 3)
  some (365 * y + y / 4 - y / 100 + y / 400 + (153 * m + 2) / 5 + d - 1)

/-- The engines that played beyond the first deals. -/
def beyondFirst (s : Settings) (files : Array File) : Std.HashSet String :=
  Std.HashSet.ofArray <| files.flatMap fun f => f.deals.flatMap fun d =>
    if d.deal < s.first * weight d.league then #[] else d.players ++ d.bidders

/-- The engines that catch up in a run which plays `deals` (for `Header.caughtUp`): they are new, that is
not beyond the first deals of the store yet, and play deals after those that the store has without them. New deals
do not count, and neither does an engine that only missed a run. -/
def caughtUp (s : Settings) (files : Array File) (idx : Index) (deals : Array DealGames) : Array String :=
  let old := beyondFirst s files
  let late := deals.flatMap fun d =>
    if d.deal < s.first * weight d.league then #[] else match idx[d.key]? with
      | some e => (d.players ++ d.bidders).filter fun x => !old.contains x && !e.players.contains x && !e.bidders.contains x
      | none => #[]
  (Std.HashSet.ofArray late).toArray.qsort (· < ·)

/-- The engines that have to wait: another version of the submission caught up (`Header.caughtUp`)
less than `restDays` before `today`. -/
def resting (s : Settings) (files : Array File) (ms : Array Member) (today : String) : Array String :=
  let recent := files.filter fun f => match dayOf f.header.date, dayOf today with
    | some a, some b => a + s.restDays > b
    | _, _ => false
  let late : Std.HashSet String := Std.HashSet.ofArray (recent.flatMap (·.header.caughtUp))
  let known : Array Engine := recent.flatMap (·.header.engines)
  -- a version that played beyond the first deals before is not new
  let old := beyondFirst s files
  (ms.filter fun m => m.hello.isSome && !old.contains m.id &&
    known.any fun e => e.name == m.engine.name && e.version != m.engine.version && late.contains e.id).map (·.id)

/-- Everything there is to play, in order. -/
def items (s : Settings) (ms : Array Member) (idx : Index) (rest : Array String := #[]) : Array Item := Id.run do
  let mut out := #[]
  for g in groups s ms do
    let w := weight g.league
    let awake : Group := { g with players := g.players.filter (!rest.contains ·)
                                  bidders := g.bidders.filter (!rest.contains ·) }
    let mut news := 0
    let mut deal := 0
    -- past the last deal of the store there are only new ones
    let stored := idx.fold (init := 0) fun n _ d =>
      if d.league == g.league && d.stratum == g.stratum then max n (d.deal + 1) else n
    let growth := if stored == 0 then max s.growth s.first else if s.settled.contains g.key then 0 else s.growth
    while deal < stored || (news < growth * w && deal < s.target * w) do
      let key := s!"{g.key}|{deal}"
      match idx[key]? with
      | some d =>
        if deal < s.first * w then
          if g.missing d then out := out.push { group := g, deal, step := 0, rank := deal / w }
        else if awake.missing d then
          if deal < s.catchUp * w then out := out.push { group := awake, deal, step := 1, rank := deal / w }
          else if s.growth > 0 then out := out.push { group := awake, deal, step := 3, rank := deal / w }
      | none =>
        if deal < s.first * w && stored > 0 then
          out := out.push { group := g, deal, step := 0, rank := deal / w }
        else if news < growth * w && deal < s.target * w then
          -- a resting engine has the first deals only
          let who := if deal < s.first * w then g else awake
          if who.players.size ≥ 2 || who.bidders.size ≥ 2 then
            out := out.push { group := who, deal, step := 2, rank := news / w }
          news := news + 1
      deal := deal + 1
  -- a stable order: step, rank, then as listed
  return (out.zipIdx.qsort fun (a, i) (b, j) =>
    a.step < b.step || (a.step == b.step && (a.rank < b.rank || (a.rank == b.rank && i < j)))).map (·.1)

/-- The items of shard `k` of `n`: from the item alone, so that shards agree even if a submission
failed to start in one of them. -/
def shard (all : Array Item) (k n : Nat) : Array Item :=
  all.filter fun i => (fnv i.key).toNat % max 1 n == k

/-! ## Playing -/

/-- Makes the agent of a seat in a league: engine, does it bid, does it play, seed. -/
abbrev Factory := String → Bool → Bool → Nat → IO Agent

def seatsOf (mk : Factory) (l : Lineup) (bids plays : Bool) (seed : Nat) : IO (Vector Agent 3) :=
  return #v[← mk l[0]! bids plays (seed * 7), ← mk l[1]! bids plays (seed * 7 + 1),
    ← mk l[2]! bids plays (seed * 7 + 2)]

/-- Can the contract be played at all (`playAuctioned`)? -/
def playable (a : Auctioned) : Bool := !(a.contract.kind == .null && a.contract.baseValue < a.bid)

/-- Play what is missing on a deal; `old` is what the store has. -/
def Item.play (s : Settings) (i : Item) (old : Option DealGames) (mk : Factory) : IO DealGames := do
  let g := i.group
  let seed := dealSeed s.seed g.league g.stratum i.deal
  let deal := Tournament.dealOf s.seed g.league g.stratum i.deal
  let played (bidders players : Lineup) : Bool := old.any (·.covers bidders players)
  let mut out : DealGames := { league := g.league, stratum := g.stratum, deal := i.deal
                               players := g.players, bidders := g.bidders }
  match g.league with
  | "play" =>
    let some p := g.pattern | throw (IO.userError s!"no pattern in {i.key}")
    let setup := setupFor p deal
    for l in g.playLineups s i.deal do
      if played #[] l then continue
      let r ← playSetup (← seatsOf mk l false true seed) setup
      out := { out with games := out.games.push { players := l, cards := ← IO.ofExcept (cardsOf (ofSetup setup) r) } }
  | "full" =>
    for l in g.playLineups s i.deal do
      if played #[] l then continue
      let agents ← seatsOf mk l true true seed
      let (a, b, _) ← recordBidding agents deal
      let cards ← match a with
        | some a => do IO.ofExcept (cardsOf a (← playAuctioned agents deal a))
        | none => pure ""
      let k := (out.biddings.findIdx? (· == b)).getD out.biddings.size
      if k == out.biddings.size then out := { out with biddings := out.biddings.push b }
      out := { out with games := out.games.push { bidding := k, players := l, cards } }
  | _ =>
    -- the auctions of bidders that did not meet yet
    for l in g.bidLineups s i.deal do
      if played l #[] then continue
      let agents ← seatsOf mk l true false seed
      let (_, b, _) ← recordBidding agents deal
      for k in [0:3] do agents[seatOf k].stop
      let k := (out.biddings.findIdx? (· == b)).getD out.biddings.size
      if k == out.biddings.size then out := { out with biddings := out.biddings.push b }
      out := { out with auctions := out.auctions.push (l, k) }
    -- auctions of the store that bidders still taking part came to: new players play them, too
    if let some old := old then
      for (l, k) in old.auctions do
        if l.all g.bidders.contains && !out.biddings.contains old.biddings[k]! then
          out := { out with biddings := out.biddings.push old.biddings[k]! }
    for (b, k) in out.biddings.zipIdx do
      let (some a, events) ← replayBidding deal b | continue
      if !playable a then continue
      -- the line-ups of bidders that came to this auction before
      let before : Array Lineup := match old with
        | some o => (o.auctions.filter fun (_, j) => o.biddings[j]? == some b).map (·.1)
        | none => #[]
      for l in g.playLineups s i.deal do
        if before.any (played · l) then continue
        let agents ← seatsOf mk l false true seed
        for k in [0:3] do
          agents[seatOf k].newDeal (seatOf k) deal.hands[seatOf k]
          for e in events do agents[seatOf k].observe e
        let r ← playAuctioned agents deal a
        out := { out with games := out.games.push { bidding := k, players := l, cards := ← IO.ofExcept (cardsOf a r) } }
  return out

/--
Play the items in order, `parallel` at a time, and start none after `deadline` (milliseconds of
the monotonic clock). An item that was started is finished, so slow deals are as likely in the
results as fast ones.
-/
def run (s : Settings) (todo : Array Item) (idx : Index) (mk : String → Factory) (parallel : Nat)
    (deadline : Option Nat := none) (progress : Nat → DealGames → IO Unit := fun _ _ => pure ()) : IO (Array DealGames) := do
  let done ← IO.mkRef 0
  let res ← Tournament.pool todo parallel fun i => do
    if let some t := deadline then
      if (← IO.monoMsNow) ≥ t then return none
    let d ← i.play s idx[i.key]? (mk i.group.league)
    progress (← done.modifyGet fun n => (n + 1, n + 1)) d
    return some d
  return res.filterMap id

end Skat.League.Queue
