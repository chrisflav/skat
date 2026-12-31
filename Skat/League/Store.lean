import Skat.League.Tournament

/-!
# The store of games

The leaderboard keeps every game it played, so that a run only plays what is
missing (`Skat.League.Queue`) and the ratings use all of it. The store is a
directory of files, one per shard of a run, that are only ever added.

**A file** has one JSON object per line. The first line is the header
(`Header`): format, harness version, seed, date, commit, the engines of the
file (name and version) and what the run found out about every submission
(code size, times, invalid answers, the open league), and the engines that caught
up with the others in it. Every other line holds
games of one deal (`DealGames`). An engine is written as one character, its
position in the header, so a file has at most 64 engines (`maxEngines`).

**A game** is its cards and nothing else: the deal follows from the seed and
the number of the deal, and whose turn it is, the tricks, the points and the
winner follow from the rules. A card is its position among the `k` cards the
player may play, and the game is the mixed radix number of these digits in
base 64 (`encodeGame`). A forced card costs nothing.

**An auction** is the answers of the players in order (`18`: a bid, `p`: no
bid, `+` and `-`: held or not), the contract and the two cards put away. The
line-ups of a deal that come to the same auction share it.

**Versions.** An engine is a name and a version (the pinned commit, or the git
tree of a directory), and a new version is a new engine. `harnessVersion`
covers everything else a result depends on: the rules, the deals and the house
agent. It must go up when, and only when, a change of them changes games; the
games of other harness versions and other seeds are ignored. The tests pin a
few games of the house agent to notice such a change.
-/

namespace Skat.League.Store

open Lean (Json)
open Protocol
open Tournament (get natOf strOf arrOf fieldsOf)

/-- Raise this when a change of the rules, the deals or the house agent changes games. -/
def harnessVersion : Nat := 1

def formatVersion : Nat := 1

/-! ## Numbers and games as text -/

def digits64 : Array Char :=
  "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz-_".toList.toArray

/-- Engines in a file, the house agent included: one digit each. For more the format needs two digits
per engine (and a new `formatVersion`). -/
def maxEngines : Nat := digits64.size

def digitOf (c : Char) : Option Nat := digits64.findIdx? (· == c)

/-- Base 64, the lowest digit first; 0 is empty. -/
def toText (n : Nat) : String := Id.run do
  let mut n := n
  let mut out := ""
  while n > 0 do
    out := out.push digits64[n % 64]!
    n := n / 64
  return out

def ofText (s : String) : Option Nat :=
  s.toList.reverse.foldlM (init := 0) fun acc c => (digitOf c).map (64 * acc + ·)

/-- The cards of a game from the state `st`, in the order of play. -/
def encodeGame (st : PlayState) (cards : Array Card) : Except String String := do
  let mut st := st
  let mut digits : Array (Nat × Nat) := #[]
  for c in cards do
    let legal := st.legalMoves.toArray
    let some i := legal.findIdx? (· == c) | throw s!"{cardName c} is not legal"
    digits := digits.push (i, legal.size)
    st := st.play c
  if !st.isOver then throw "the game is not over"
  return toText (digits.foldr (fun (i, k) n => n * k + i) 0)

/-- Play an encoded game from `st` to its end. -/
def decodeGame (st : PlayState) (text : String) : Except String PlayState := do
  let some n := ofText text | throw s!"bad game {text}"
  let mut n := n
  let mut st := st
  for _ in [0:30] do
    if st.isOver then break
    let legal := st.legalMoves.toArray
    if legal.isEmpty then throw "no legal card"
    st := st.play legal[n % legal.size]!
    n := n / legal.size
  if !st.isOver || n != 0 then throw s!"bad game {text}"
  return st

/-! ## Auctions -/

/-- How a deal was bid and declared; without a contract if all passed. -/
structure Bidding where
  /-- The answers in order: `18+20-`, `ppp`. -/
  answers : String
  /-- The contract, e.g. `clubs-hand`, and the cards put away (or the untouched skat). -/
  declared : Option (String × CardSet) := none
deriving BEq, Inhabited, Repr

def answerOf : Event → String
  | .bid _ _ (some v) => toString v
  | .bid _ _ none => "p"
  | .hold _ _ true => "+"
  | .hold _ _ false => "-"
  | _ => ""

/-- An answer in an auction. -/
inductive Answer where
  | bid (value : Option Nat)
  | hold (held : Bool)
deriving BEq, Inhabited, Repr

def parseAnswers (s : String) : Except String (List Answer) := do
  let mut out := #[]
  let mut num : Option Nat := none
  for c in s.toList do
    if c.isDigit then
      num := some (10 * num.getD 0 + (c.toNat - '0'.toNat))
      continue
    if let some n := num then
      out := out.push (.bid (some n))
      num := none
    if c == 'p' then out := out.push (.bid none)
    else if c == '+' then out := out.push (.hold true)
    else if c == '-' then out := out.push (.hold false)
    else throw s!"bad auction {s}"
  if let some n := num then out := out.push (.bid (some n))
  return out.toList

/-- Run `bidDeal` and note the answers and the events of the auction. -/
def recordBidding (agents : Vector Agent 3) (deal : Deal) :
    IO (Option Auctioned × Bidding × Array Event) := do
  let events ← IO.mkRef (#[] : Array Event)
  let first := agents[0]
  let noting := { first with observe := fun e => do events.modify (·.push e); first.observe e }
  let a ← bidDeal #v[noting, agents[1], agents[2]] deal
  let es ← events.get
  return (a, { answers := String.join (es.toList.map answerOf)
               declared := a.map fun a => (gameName a.contract, a.skat) }, es)

/-- The auction of a deal again, from its answers: what came out of it and its events. -/
def replayBidding (deal : Deal) (b : Bidding) : IO (Option Auctioned × Array Event) := do
  let script ← IO.mkRef (← IO.ofExcept (parseAnswers b.answers))
  let bad {α : Type} : IO α := throw (IO.userError s!"the auction {b.answers} does not fit the deal")
  let next : IO Answer := do
    match ← script.get with
    | [] => bad
    | x :: xs => script.set xs; return x
  let contract : IO Contract := match b.declared.bind fun (g, _) => gameOf? g with
    | some c => pure c
    | none => bad
  let agent : Agent :=
    { name := "script"
      bid := fun _ _ => do match ← next with | .bid v => return v | .hold _ => bad
      hold := fun _ _ => do match ← next with | .hold h => return h | .bid _ => bad
      playHand := fun _ _ => return (← contract).hand
      discard := fun _ _ _ => match b.declared with | some (_, d) => return d | none => bad
      declare := fun _ _ _ => contract
      play := fun _ => bad }
  let (a, again, events) ← recordBidding #v[agent, agent, agent] deal
  if again != b || !(← script.get).isEmpty then bad
  return (a, events)

/-! ## The games of a deal -/

/-- Engines (`Engine.id`) by seat: forehand, middlehand, rearhand. -/
abbrev Lineup := Array String

structure Game where
  /-- The auction it was played after (`DealGames.biddings`); 0 in the play league. -/
  bidding : Nat := 0
  players : Lineup
  /-- `encodeGame`. -/
  cards : String
deriving BEq, Inhabited, Repr

/-- Games of one deal of a league (`play`, `cross` or `full`) and game type. -/
structure DealGames where
  league : String
  stratum : String
  deal : Nat
  /-- The engines whose games on this deal are complete with this entry, as bidders (`cross` only)
  and as players. -/
  bidders : Array String := #[]
  players : Array String := #[]
  biddings : Array Bidding := #[]
  /-- `cross`: the auction three bidders came to. -/
  auctions : Array (Lineup × Nat) := #[]
  games : Array Game := #[]
  /-- Of an entry put together from several (`merge`): the bidders and players of each. -/
  parts : Array (Array String × Array String) := #[]
deriving BEq, Inhabited, Repr

/-- Were the line-ups of these bidders and players played, all of them in the same entry? Two engines that
are both done with the deal but never took part together have not met on it. -/
def DealGames.covers (d : DealGames) (bidders players : Array String) : Bool :=
  (if d.parts.isEmpty then #[(d.bidders, d.players)] else d.parts).any fun (bs, ps) =>
    bidders.all bs.contains && players.all ps.contains

structure Engine where
  name : String
  version : String
deriving BEq, Inhabited, Repr

def Engine.id (e : Engine) : String := s!"{e.name}@{e.version}"

/-- The house agent; `harnessVersion` is its version. -/
def house : Engine := { name := Tournament.houseName, version := toString harnessVersion }

structure Header where
  harness : Nat := harnessVersion
  seed : Nat := 1
  date : String := ""
  commit : String := ""
  engines : Array Engine := #[]
  /-- The engines (`Engine.id`) that caught up with the others in this run (`Queue.caughtUp`). -/
  caughtUp : Array String := #[]
  /-- What the run found out about the submissions, in the shape of a shard's `submissions`. -/
  submissions : Array Json := #[]
  /-- Settings of the run (sandbox, time limits). -/
  config : Json := .null
deriving Inhabited

structure File where
  header : Header
  deals : Array DealGames
deriving Inhabited

/-! ## Reading and writing -/

def biddingJson (b : Bidding) : Json :=
  Json.arr <| #[Json.str b.answers] ++ match b.declared with
    | some (g, d) => #[Json.str g, Json.str (" ".intercalate (d.toArray.map cardName).toList)]
    | none => #[]

def biddingOf (j : Json) : Except String Bidding := do
  let xs := (arrOf j).map strOf
  let some answers := xs[0]? | throw "bad auction"
  match xs[1]?, xs[2]? with
  | some g, some d =>
    let some cards := (d.splitOn " ").mapM cardOf? | throw s!"bad cards {d}"
    if (gameOf? g).isNone then throw s!"bad contract {g}"
    return { answers, declared := some (g, CardSet.ofArray cards.toArray) }
  | _, _ => return { answers }

def dealJson (engines : Array Engine) (d : DealGames) : Except String Json := do
  let code (id : String) : Except String String := do
    let some i := engines.findIdx? (·.id == id) | throw s!"engine {id} is not in the header"
    let some c := digits64[i]? | throw s!"more than {maxEngines} engines in a file"
    return c.toString
  let codes (ids : Array String) : Except String String := return String.join (← ids.mapM code).toList
  let games ← d.games.mapM fun g => return (g.bidding, (← codes g.players) ++ g.cards)
  -- the games after an auction under its number
  let byBidding := (games.map (·.1)).toList.eraseDups.map fun b =>
    (toString b, Json.str (" ".intercalate ((games.filter (·.1 == b)).map (·.2)).toList))
  let auctions ← d.auctions.mapM fun (l, k) => return s!"{← codes l}{k}"
  let players ← codes d.players
  let bidders ← codes d.bidders
  return Json.mkObj ([("l", Json.str d.league), ("s", Json.str d.stratum), ("d", Lean.toJson d.deal),
      ("p", Json.str players), ("g", Json.mkObj byBidding)] ++
    (if bidders.isEmpty then [] else [("b", Json.str bidders)]) ++
    (if d.biddings.isEmpty then [] else [("o", Json.arr (d.biddings.map biddingJson))]) ++
    (if auctions.isEmpty then [] else [("a", Json.str (" ".intercalate auctions.toList))]))

def dealOf (engines : Array Engine) (j : Json) : Except String DealGames := do
  let ids := engines.map (·.id)
  let engine (c : Char) : Except String String := do
    let some e := (digitOf c).bind (ids[·]?) | throw s!"unknown engine {c}"
    return e
  let engs (s : String) : Except String (Array String) := return (← s.toList.mapM engine).toArray
  let words (k : String) (j : Json) : List String := ((strOf (get j [k])).splitOn " ").filter (· != "")
  -- three engines and the rest
  let split (w : String) : Except String (Lineup × String) := do
    let cs := w.toList
    if cs.length < 3 then throw s!"bad entry {w}"
    return ((← (cs.take 3).mapM engine).toArray, String.ofList (cs.drop 3))
  let biddings ← (arrOf (get j ["o"])).mapM biddingOf
  let auctions ← (words "a" j).mapM fun w => do
    let (l, k) ← split w
    let some k := k.toNat? | throw s!"bad entry {w}"
    if k ≥ biddings.size then throw s!"no auction {k}"
    return (l, k)
  let mut games := #[]
  let numbers ← (fieldsOf (get j ["g"])).mapM fun (b, _) => do
    let some n := b.toNat? | throw s!"bad auction number {b}"
    return n
  for b in numbers.toArray.qsort (· < ·) do
    if b ≥ max 1 biddings.size then throw s!"no auction {b}"
    for w in words (toString b) (get j ["g"]) do
      let (players, cards) ← split w
      games := games.push { bidding := b, players, cards }
  let some deal := (get j ["d"]).getNat?.toOption | throw "a line without a deal"
  return { league := strOf (get j ["l"]), stratum := strOf (get j ["s"]), deal
           players := ← engs (strOf (get j ["p"])), bidders := ← engs (strOf (get j ["b"]))
           biddings, auctions := auctions.toArray, games }

def File.text (f : File) : Except String String := do
  let h := f.header
  let head := Json.mkObj [("format", Lean.toJson formatVersion), ("harness", Lean.toJson h.harness),
    ("seed", Lean.toJson h.seed), ("date", Json.str h.date), ("commit", Json.str h.commit),
    ("engines", Json.arr (h.engines.map fun e => Json.arr #[Json.str e.name, Json.str e.version])),
    ("caught_up", Lean.toJson h.caughtUp), ("submissions", Json.arr h.submissions), ("config", h.config)]
  let lines ← f.deals.mapM fun d => return (← dealJson h.engines d).compress
  return "\n".intercalate (head.compress :: lines.toList) ++ "\n"

/-- Read a file. Of another harness version or seed than `seed` only the header is read. -/
def File.parse (text : String) (seed : Nat) : Except String File := do
  let first :: rest := (text.splitOn "\n").filter (· != "") | throw "an empty file"
  let j ← Json.parse first
  if natOf (get j ["format"]) != formatVersion then throw s!"unknown format {(get j ["format"]).compress}"
  let engines := (arrOf (get j ["engines"])).map fun e =>
    let xs := arrOf e
    ({ name := strOf (xs[0]?.getD .null), version := strOf (xs[1]?.getD .null) } : Engine)
  let header : Header := { harness := natOf (get j ["harness"]), seed := natOf (get j ["seed"])
                           date := strOf (get j ["date"]), commit := strOf (get j ["commit"]), engines
                           caughtUp := (arrOf (get j ["caught_up"])).map strOf
                           submissions := arrOf (get j ["submissions"]), config := get j ["config"] }
  if header.harness != harnessVersion || header.seed != seed then return { header, deals := #[] }
  let deals ← rest.mapM fun l => do dealOf engines (← Json.parse l)
  return { header, deals := deals.toArray }

/-- The files of a store (`*.jsonl`) that belong to the harness version and the seed, by date and
name; a missing directory is an empty store. -/
def load (dir : System.FilePath) (seed : Nat) : IO (Array File) := do
  if !(← dir.pathExists) then return #[]
  let names : Array String := ((← dir.readDir).map (·.fileName)).filter (·.endsWith ".jsonl")
  let files ← names.mapM fun (n : String) => do
    match File.parse (← IO.FS.readFile (dir / n)) seed with
    | .ok f => pure (n, f)
    | .error e => throw (IO.userError s!"{dir / n}: {e}")
  let ours := files.filter fun (_, f) => f.header.harness == harnessVersion && f.header.seed == seed
  return (ours.qsort fun (n, f) (m, g) =>
    f.header.date < g.header.date || (f.header.date == g.header.date && n < m)).map (·.2)

/-! ## Results -/

/-- What a stored game came to; empty for a passed deal. -/
structure Played where
  declarer : Option Seat := none
  bid : Nat := 0
  contract : Option Contract := none
  result : Option GameResult := none
deriving Inhabited

/-- Seeger-Fabian points by seat. -/
def Played.points (p : Played) : Array Int := (p.result.map (·.tournamentPoints)).getD #[0, 0, 0]

/-- The result of a game after an auction. -/
def resultOf (deal : Deal) (a : Option Auctioned) (cards : String) : Except String Played := do
  let some a := a | if cards.isEmpty then return {} else throw "cards in a passed deal"
  let twelve := deal.hands[a.declarer] ∪ deal.skat
  let done (r : GameResult) : Played :=
    { declarer := some a.declarer, bid := a.bid, contract := some a.contract, result := some r }
  -- never played, see `playAuctioned`
  if a.contract.kind == .null && a.contract.baseValue < a.bid then
    if !cards.isEmpty then throw "cards in a game that is not played"
    return done (invalidNullResult a.contract a.declarer a.bid twelve)
  let st ← decodeGame (.init a.contract a.declarer a.hands a.skat) cards
  return done (scoreGame a.contract a.declarer a.bid twelve st.outcome)

/-- The cards of a finished game for the store. -/
def cardsOf (a : Option Auctioned) (r : DealRecord) : Except String String := do
  let some a := a | return ""
  if r.tricks.isEmpty then return ""
  encodeGame (.init a.contract a.declarer a.hands a.skat) (r.tricks.flatMap (·.cards))

/-- A game the harness set up, in the shape of an auction. -/
def ofSetup (s : Setup) : Auctioned :=
  { declarer := s.declarer, bid := setupBid, contract := s.contract, hands := s.hands, skat := s.skat
    history := (#v[0, 0, 0] : Vector Nat 3).set s.declarer setupBid }

/-! ## All games of a deal -/

/-- League, game type and number of a deal. -/
def DealGames.key (d : DealGames) : String := s!"{d.league}|{d.stratum}|{d.deal}"

/-- Two entries of the same deal as one: equal auctions become one auction. -/
def DealGames.merge (d e : DealGames) : DealGames := Id.run do
  let mut biddings := d.biddings
  let mut place : Array Nat := #[]
  for b in e.biddings do
    match biddings.findIdx? (· == b) with
    | some k => place := place.push k
    | none =>
      place := place.push biddings.size
      biddings := biddings.push b
  let union (xs ys : Array String) := xs ++ ys.filter (!xs.contains ·)
  let at_ (k : Nat) : Nat := place[k]?.getD k
  let parts (x : DealGames) := if x.parts.isEmpty then #[(x.bidders, x.players)] else x.parts
  return { d with parts := parts d ++ parts e
                  bidders := union d.bidders e.bidders
                  players := union d.players e.players, biddings
                  auctions := d.auctions ++ e.auctions.map fun (l, k) => (l, at_ k)
                  games := d.games ++ e.games.map fun g => { g with bidding := at_ g.bidding } }

/-- Every game and every auction once, the first one counts. The queue plays nothing twice, but two runs that
started from the same store (an old copy of the site) would. A game is the same if its players are, in `cross`
after the same auction. -/
def DealGames.unique (d : DealGames) : DealGames := Id.run do
  let mut seen : Std.HashSet (Nat × Lineup) := {}
  let mut games := #[]
  for g in d.games do
    let k := (if d.league == "cross" then g.bidding else 0, g.players)
    if !seen.contains k then
      seen := seen.insert k
      games := games.push g
  let mut bid : Std.HashSet Lineup := {}
  let mut auctions := #[]
  for (l, k) in d.auctions do
    if !bid.contains l then
      bid := bid.insert l
      auctions := auctions.push (l, k)
  return { d with games, auctions }

/-- The deals of the store by `DealGames.key`. -/
abbrev Index := Std.HashMap String DealGames

def index (files : Array File) : Index :=
  let all : Index := files.foldl (init := {}) fun m f => f.deals.foldl (init := m) fun m d =>
    m.alter d.key fun
      | some old => some (old.merge d)
      | none => some d
  all.fold (init := {}) fun m k d => m.insert k d.unique

/-- The games of the files that `index` drops because the store has them already. -/
def duplicates (files : Array File) (idx : Index) : Nat :=
  files.foldl (fun n f => f.deals.foldl (fun n d => n + d.games.size) n) 0 - idx.fold (fun n _ d => n + d.games.size) 0

/-- What the store knows about an engine: the entry of a submission in the latest header where it
ran. A version that failed to build or start in one shard still ran in the others, so an entry with an
error only counts if there is no other. -/
def lastEntry (files : Array File) (e : Engine) : Option Json :=
  let find (ok : Json → Bool) : Option Json := files.reverse.findSome? fun f => f.header.submissions.find? fun s =>
    strOf (get s ["name"]) == e.name && strOf (get s ["version"]) == e.version && ok s
  (find (get · ["error"] == .null)).or (find fun _ => true)

end Skat.League.Store
