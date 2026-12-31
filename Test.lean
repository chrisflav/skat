import Skat
import Skat.League.Manifest
import Skat.League.Client
import Skat.League.Site
import Skat.League.Tournament
import Skat.League.Ranking
import Skat.League.CrossPlay
import Skat.League.Rate
import Skat.League.Assets
import Skat.League.Sandbox
import Skat.League.Play

open Skat Skat.Solver

/-! Test suite: rules, scoring, solver against brute force, sampling and full games. -/

structure Tally where
  passed : Nat := 0
  failed : Nat := 0

abbrev TestM := StateT Tally IO

def check (name : String) (ok : Bool) (detail : String := "") : TestM Unit := do
  if ok then modify fun t => { t with passed := t.passed + 1 }
  else
    modify fun t => { t with failed := t.failed + 1 }
    IO.println s!"FAIL {name} {detail}"

def card! (s : String) : Card := (Card.parse? s).getD default

def cards! (s : String) : CardSet := CardSet.ofList ((s.splitOn " ").map card!)

/-- Brute-force minimax over a position: final declarer points (points mode). -/
partial def bruteForcePoints (p : Position) : Nat :=
  if p.isOver then p.declarerPoints
  else
    let vals := p.legalMoves.toArray.map fun c => bruteForcePoints (p.play c)
    if p.toMove == p.declarer then vals.foldl max 0 else vals.foldl min 120

/-- Brute force: does the side named by the mode take a trick under best play? -/
partial def bruteForceTrick (p : Position) : Bool :=
  let taken : Bool := match Mode.ofContract p.contract with
    | .declarerTrick => p.declarerTricks > 0
    | _ => p.defenderTricks > 0
  if taken then true
  else if p.isOver then false
  else
    let vals := p.legalMoves.toArray.map fun c => bruteForceTrick (p.play c)
    let defMax := p.toMove != p.declarer
    if defMax then vals.any id else vals.all id

/-- A random position with `k` complete tricks left (plus a partial trick). -/
def randomPosition (g : Rng) (k : Nat) : Position × Rng := Id.run do
  let (deal, g) := Deal.random g
  let (kindIdx, g) := g.below 6
  let (decl, g) := g.below 3
  let kind := GameKind.all[kindIdx]!
  let contract : Contract := { kind }
  let declarer := seatOf decl
  let s := PlayState.init contract declarer deal.hands deal.skat
  let mut p := Position.ofState s
  let mut g := g
  let (extra, g') := g.below 3
  g := g'
  for _ in [0:(10 - k) * 3 + extra] do
    let moves := p.legalMoves.toArray
    let (i, g') := g.below moves.size
    g := g'
    p := p.play moves[i]!
  -- keep null positions where the declarer has not yet taken a trick interesting
  return (p, g)

def testRules : TestM Unit := do
  let spades := Rules.of (.suit .spades)
  let grand := Rules.of .grand
  let null := Rules.of .null
  check "jack beats trump ace" (spades.beats (card! "DJ") (card! "SA"))
  check "club jack highest" (spades.beats (card! "CJ") (card! "SJ"))
  check "trump beats plain ace" (spades.beats (card! "S7") (card! "HA"))
  check "ten beats king" (spades.beats (card! "H10") (card! "HK"))
  check "off suit loses" (!spades.beats (card! "DA") (card! "H7"))
  check "grand: suit ace not trump" (!grand.isTrump (card! "SA"))
  check "null: king beats ten" (null.beats (card! "HK") (card! "H10"))
  check "null: jack follows its suit" (null.groupOf (card! "HJ") == null.groupOf (card! "H7"))
  -- the Haskell version compared jacks by suit in null games regardless of the lead
  check "null: off suit jack loses" (!null.beats (card! "CJ") (card! "HJ"))
  check "null: no trumps" (null.trumps.isEmpty)
  let hand := cards! "SJ S7 HA H10"
  check "must follow trump with jack" (spades.legal hand (some (card! "SA")) == cards! "SJ S7")
  check "jack is not a heart" (spades.legal (cards! "HJ D7") (some (card! "HA")) == cards! "HJ D7")
  check "trick winner" (spades.trickWinner (card! "HA") (card! "H10") (card! "S7") == 2)
  check "32 cards" (Card.all.size == 32 && CardSet.full.points == 120)
  check "parse" ((Card.parse? "c10").map toString == some "♣10")

def testScoring : TestM Unit := do
  -- with 2 (clubs, spades jacks), game 3, hand 4: clubs hand = 4 * 12 = 48
  let cards := cards! "CJ SJ CA C10 C7 HA H10 DA D10 D7 S7 S8"
  check "matadors with 2" (matadors (.suit .clubs) cards == 2)
  check "matadors without 4" (matadors .grand (cards! "CA C10 DA") == 4)
  let r := scoreGame { kind := .suit .clubs, hand := true } 0 18 cards
    { declarerPoints := 70, declarerTricks := 6, defenderTricks := 4 }
  check "clubs hand value" (r.won && r.value == 48 && r.score == 48) s!"{repr r}"
  let r := scoreGame { kind := .grand } 1 18 (cards! "CA C10 DA")
    { declarerPoints := 95, declarerTricks := 8, defenderTricks := 2 }
  check "grand without 4 schneider" (r.won && r.value == (4 + 2) * 24) s!"{repr r}"
  let r := scoreGame { kind := .suit .diamonds } 0 36 (cards! "CJ DA")
    { declarerPoints := 70, declarerTricks := 6, defenderTricks := 4 }
  check "overbid" (!r.won && r.overbid && r.value == 36 && r.score == -72) s!"{repr r}"
  let r := scoreGame { kind := .null } 2 23 ∅
    { declarerPoints := 0, declarerTricks := 0, defenderTricks := 10 }
  check "null won" (r.won && r.score == 23)
  check "lost game tournament points"
    ((scoreGame { kind := .null } 2 23 ∅
      { declarerPoints := 2, declarerTricks := 1, defenderTricks := 0 }).tournamentPoints
      == #[40, 40, -96])
  -- worked examples of the ISkO
  let all10 := { declarerPoints := 120, declarerTricks := 10, defenderTricks := 0 : PlayOutcome }
  let r := scoreGame (Contract.normalize { kind := .suit .clubs, hand := true, ouvert := true }) 0
    18 (cards! "CJ SJ CA") all10
  check "5.2.6 clubs ouvert with 2" (r.won && r.value == 108) s!"{repr r}"
  let r := scoreGame (Contract.normalize { kind := .grand, hand := true, ouvert := true }) 0 18
    (cards! "CJ SJ HJ DJ") all10
  check "5.2.6 grand ouvert with 4" (r.won && r.value == 264) s!"{repr r}"
  let won70 := { declarerPoints := 70, declarerTricks := 6, defenderTricks := 4 : PlayOutcome }
  let r := scoreGame { kind := .suit .hearts } 0 50 (cards! "CJ HA") won70
  check "5.4.1 hearts with 1 overbid" (r.overbid && r.score == -100) s!"{repr r}"
  let r := scoreGame { kind := .suit .clubs } 0 59 (cards! "SJ CA") won70
  check "5.4.1 clubs without 1 overbid" (r.overbid && r.score == -120) s!"{repr r}"
  let r := scoreGame { kind := .suit .hearts, hand := true } 0 36 (cards! "CJ HA") won70
  check "5.4.2 hearts hand overbid" (r.overbid && r.score == -80) s!"{repr r}"
  let c := Contract.normalize { kind := .suit .spades, hand := true, schneiderAnnounced := true }
  let r := scoreGame c 0 18 (cards! "CJ SA") won70
  check "schneider announced, not reached" (!r.won && r.value == 55 && r.score == -110)
    s!"{repr r}"
  let r := scoreGame c 0 18 (cards! "CJ SA") all10
  check "schneider announced, schwarz reached" (r.won && r.value == 66) s!"{repr r}"
  let c := Contract.normalize { kind := .grand, hand := true, schwarzAnnounced := true }
  let oneTrick := { declarerPoints := 110, declarerTricks := 9, defenderTricks := 1 : PlayOutcome }
  check "schwarz announced lost on one trick" (!(scoreGame c 0 18 (cards! "CJ") oneTrick).won)
  check "schwarz implies schneider announced" c.schneiderAnnounced
  let r := invalidNullResult { kind := .null } 0 30 (cards! "CA D7")
  check "3.4.4 null below the bid" (!r.won && r.score == -120 && r.contract.kind == .suit .clubs)
    s!"{repr r}"
  check "bid values" (bidValues.take 6 == #[18, 20, 22, 23, 24, 27] && bidValues.back? == some 264)

def testSolver : TestM Unit := do
  let mut g := Rng.ofSeed 7
  for i in [0:1000] do
    let k := 2 + i % 3
    let (p, g') := randomPosition g k
    g := g'
    match Mode.ofContract p.contract with
    | .points =>
      let expected := bruteForcePoints p
      let (got, _) := runFresh (exactPoints p)
      check "solver exact" (got == expected) s!"{p.contract} k={k}: {got} vs {expected}"
      for t in [31, 61, 90] do
        let (b, _) := runFresh (atLeast p t)
        check "solver threshold" (b == decide (expected ≥ t)) s!"{p.contract} t={t}"
      -- several searches sharing one table must agree
      let ((a, b, c), _) := runFresh do
        let a ← atLeast p 61
        let b ← exactPoints p
        let c ← atLeast p 90
        pure (a, b, c)
      check "shared table"
        (a == decide (expected ≥ 61) && b == expected && c == decide (expected ≥ 90))
    | _ =>
      let expected := bruteForceTrick p
      let (got, _) := runFresh (takesTrick p)
      check "solver trick" (got == expected) s!"{p.contract} k={k}"

/-- Play a random deal with random agents and return the record. -/
def randomGame (seed : Nat) : IO DealRecord := do
  let (deal, _) := Deal.random (Rng.ofSeed seed)
  let agents : Vector Agent 3 := #v[
    ← AI.simpleAgent "a" .random (seed + 1),
    ← AI.simpleAgent "b" .random (seed + 2),
    ← AI.simpleAgent "c" .random (seed + 3)]
  playDeal agents deal

def testEngine : TestM Unit := do
  let mut played := 0
  for seed in [0:200] do
    let r ← randomGame seed
    let some res := r.result | continue
    played := played + 1
    let some c := r.contract | continue
    let cards := r.tricks.foldl (fun acc t => acc ∪ CardSet.ofArray t.cards) ∅
    let n := r.tricks.foldl (fun acc t => acc + t.cards.size) 0
    check "no card played twice" (cards.size == n)
    if c.kind != .null then
      check "all tricks played" (r.tricks.size == 10)
      check "cards conserved" ((cards ∪ r.skat).size == 32) s!"{cards.size} + {r.skat}"
      let teamPts := 120 - res.declarerPoints
      check "points conserved" (res.declarerPoints + teamPts == 120 && res.declarerPoints ≤ 120)
    check "tournament points" ((r.tournamentPoints.foldl (· + ·) 0) ==
      (if res.won then res.score + 50 else res.score - 50 + 80))
  check "some games were played" (played > 20) s!"{played}"

/-- Scripted bidder: says and holds values up to a limit. -/
def limitAgent (limit : Nat) : Agent :=
  { name := s!"limit {limit}"
    bid := fun _ v => pure (if v ≤ limit then some v else none)
    hold := fun _ v => pure (v ≤ limit)
    playHand := fun _ _ => pure true, discard := fun _ _ _ => pure ∅
    declare := fun _ _ _ => pure { kind := .grand }
    play := fun v => pure v.legalMoves.min }

def testAuction : TestM Unit := do
  let hands : Vector CardSet 3 := #v[∅, ∅, ∅]
  let (w, _) ← auction #v[limitAgent 20, limitAgent 30, limitAgent 0] hands none
  check "middlehand outbids forehand" (w == some (1, 22)) s!"{w}"
  let (w, _) ← auction #v[limitAgent 30, limitAgent 20, limitAgent 24] hands none
  check "forehand holds, rearhand passes later" (w == some (0, 24)) s!"{w}"
  let (w, _) ← auction #v[limitAgent 18, limitAgent 0, limitAgent 0] hands none
  check "forehand plays at 18" (w == some (0, 18)) s!"{w}"
  let (w, _) ← auction #v[limitAgent 0, limitAgent 0, limitAgent 0] hands none
  check "all pass" (w == none)
  -- jump bids: middlehand opens with 30, forehand only holds up to 27
  let jumper : Agent := { limitAgent 40 with bid := fun _ v => pure (some (max v 30)) }
  let (w, h) ← auction #v[limitAgent 27, jumper, limitAgent 0] hands none
  check "jump bid" (w == some (1, 30) && h[1] == 30) s!"{w}"
  let odd : Agent := { limitAgent 40 with bid := fun _ v => pure (some (max v 31)) }
  let (w, _) ← auction #v[limitAgent 0, odd, limitAgent 0] hands none
  check "invalid bid rounded up" (w == some (1, 33)) s!"{w}"

/-- A view for a seat after playing `k` random cards of a random suit game. -/
def randomView (g : Rng) (k : Nat) : PlayView × World × Rng := Id.run do
  let (deal, g) := Deal.random g
  let (kindIdx, g) := g.below 6
  let (seatIdx, g) := g.below 3
  let contract : Contract := { kind := GameKind.all[kindIdx]!, hand := kindIdx % 2 == 0 }
  let mut s := PlayState.init contract 0 deal.hands deal.skat
  let mut g := g
  for _ in [0:k] do
    if s.isOver then break
    let moves := s.legalMoves.toArray
    let (i, g') := g.below moves.size
    g := g'
    s := s.play moves[i]!
  let seat := seatOf seatIdx
  let v : PlayView :=
    { seat, hand := s.hands[seat], declarer := 0, contract, bid := 18, tricks := s.tricks
      trick := s.trick, skat := if seat == 0 && !contract.hand then some deal.skat else none
      openHand := none, auction := #v[18, 0, 0] }
  return (v, { hands := s.hands, skat := deal.skat }, g)

def testSampler : TestM Unit := do
  let mut g := Rng.ofSeed 11
  for i in [0:200] do
    let (v, truth, g') := randomView g (i % 28)
    g := g'
    let sampler := Sampler.ofView v
    check "true world is possible" sampler.consistent
    let shown := v.shownOut
    for _ in [0:5] do
      let (w, g') := sampler.sample g
      g := g'
      let all := w.hands[0] ∪ w.hands[1] ∪ w.hands[2] ∪ w.skat ∪ v.played
      let sizes := (w.hands[0].size + w.hands[1].size + w.hands[2].size + w.skat.size
        + v.played.size)
      check "world covers all cards once" (all.size == 32 && sizes == 32)
      check "own hand kept" (w.hands[v.seat] == v.hand)
      check "hand sizes" ((Array.range 3).all fun k =>
        w.hands[seatOf k].size == truth.hands[seatOf k].size)
      check "skat size" (w.skat.size == 2)
      check "voids respected" ((Array.range 3).all fun k =>
        (w.hands[seatOf k] ∩ shown[seatOf k]).isEmpty)
  -- uniformity: two hidden cards, one place forbidden for one of them
  let sampler := Sampler.create
    #[{ target := 1, capacity := 1, forbidden := cards! "HA" },
      { target := 3, capacity := 2, forbidden := ∅ }]
    { hands := #v[∅, ∅, ∅], skat := ∅ } (cards! "HA S7 D7")
  let mut counts := #[0, 0]
  for _ in [0:3000] do
    let (w, g') := sampler.sample g
    g := g'
    if w.hands[1] == cards! "S7" then counts := counts.modify 0 (· + 1)
    if w.hands[1] == cards! "D7" then counts := counts.modify 1 (· + 1)
  check "uniform sampling"
    (counts[0]! + counts[1]! == 3000 && counts[0]! > 1350 && counts[1]! > 1350)
    s!"{counts}"

/-- A record of the ISS archive (game 9 of 2007): Clubs Hand with 2, lost with 56 points. -/
def issRecord : String :=
  "(;GM[Skat]PC[Internet Skat Server]CO[]SE[53]ID[9]DT[2007-10-29/04:58:00/UTC]P0[jeff]" ++
  "P1[Montana]P2[vaun]R0[0.0]R1[0.0]R2[0.0]MV[w S7.ST.CA.DT.CQ.S8.C8.D9.HT.SQ.HQ.DK.H9.DJ.HK." ++
  "HJ.C9.DQ.HA.H8.SA.CJ.CK.DA.H7.C7.S9.CT.SK.D7.SJ.D8 1 18 0 p 2 20 1 p 2 CH 0 SQ 1 H9 2 SA " ++
  "2 SK 0 ST 1 HK 0 D9 1 DQ 2 DA 2 D7 0 DT 1 DK 0 HT 1 H8 2 H7 0 S8 1 HQ 2 S9 2 C7 0 CA 1 DJ " ++
  "1 C9 2 CT 0 C8 2 CK 0 CQ 1 HJ 1 HA 2 CJ 0 S7 ]R[d:2 loss v:-96 m:2 bidok p:56 t:5 s:0 z:0 " ++
  "p0:0 p1:0 p2:0 l:-1 to:-1 r:0] ;)"

def testIss : TestM Unit := do
  check "parse contracts" ((Iss.parseContract? "NOH").map (·.1) ==
    some { kind := .null, hand := true, ouvert := true })
  check "parse pickup" ((Iss.parseContract? "G.HT.H7").map (·.2.size) == some 2)
  let some g := Iss.parseGame? issRecord | check "parse record" false
  check "record players" (g.players == #["jeff", "Montana", "vaun"])
  check "record auction" (g.bid == 20 && g.declarer == some 2 && g.auction == #v[0, 18, 20])
  check "record contract" (g.contract == some { kind := .suit .clubs, hand := true })
  let some s := g.stateBefore g.plays.size | check "replay" false
  let (some d, some c) := (g.declarer, g.contract) | check "declarer" false
  let r := scoreGame c d g.bid (g.deal.hands[d] ∪ g.deal.skat) s.outcome
  check "replayed score matches ISS" (s.isOver && r.score == -96 && g.value == some (-96))
    s!"{repr r}"
  check "view before a card" ((g.viewBefore 3).map (·.seat) == some 2)
  let some v := g.viewBefore 0 | check "first view" false
  let w := AI.encodeView v
  check "encoded view" (w.size == AI.featureWords && w[0]! == (AI.canonical c.kind v.hand).bits)
  check "encoded auction" (w[14]! == (0 ||| (18 <<< 9) ||| (20 <<< 18)).toUInt32)

def testFeatures : TestM Unit := do
  let parse (s : String) := CardSet.ofList ((s.splitOn " ").filterMap Card.parse?)
  check "trump suit becomes clubs"
    (AI.canonical (.suit .hearts) (parse "H7 CJ SA DT") == parse "C7 HJ SA DT")
  check "clubs games unchanged" (AI.canonical (.suit .clubs) (parse "H7 CJ") == parse "H7 CJ")
  check "grand unchanged" (AI.canonical .grand (parse "H7 CJ") == parse "H7 CJ")

/-- Little-endian bytes of a matrix in the weights file format. -/
def matrixBytes (rows cols : Nat) (xs : Array Float) : ByteArray := Id.run do
  let mut b := ByteArray.empty
  for w in #[rows.toUInt32, cols.toUInt32] do
    for k in [0:4] do b := b.push (w >>> (8 * k).toUInt32).toUInt8
  for x in xs do
    for k in [0:8] do b := b.push (x.toBits >>> (8 * k).toUInt64).toUInt8
  return b

def testNetworks : TestM Unit := do
  -- 2 inputs → 2 hidden units (rectified) → 1 output
  let bytes := matrixBytes 2 2 #[1.0, -1.0, 2.0, 1.0] ++ matrixBytes 1 2 #[0.0, 0.5] ++
    matrixBytes 2 1 #[1.0, 2.0] ++ matrixBytes 1 1 #[-1.0]
  match AI.Network.parse bytes with
  | .error e => check "parse network" false e
  | .ok m =>
    check "network layers" (m.layers.size == 2)
    -- hidden: relu(3 * 1 + 1 * 2, 3 * -1 + 1 * 1 + 0.5) = (5, 0); output 5 - 1
    let y := m.forward (FloatArray.mk #[3.0, 1.0])
    check "network forward" (y.size == 1 && y[0]! == 4.0) s!"{y}"
  -- a value model with all logits zero predicts every outcome with probability 1/4
  let zero := matrixBytes 72 48 (Array.replicate (72 * 48) 0.0) ++
    matrixBytes 1 48 (Array.replicate 48 0.0)
  let .ok vm := AI.Network.parse zero | check "parse value model" false
  let hand := CardSet.ofList
    (["CJ", "SJ", "HJ", "CA", "CT", "CK", "CQ", "C9", "SA", "HA"].filterMap Card.parse?)
  let opts := AI.valueOptions vm { seat := 0, hand, history := #v[0, 0, 0] } false
  check "value options" (opts.size == 18)
  let clubs := opts.find? (·.contract == { kind := .suit .clubs })
  let near (x y : Float) : Bool := (x - y).abs < 1e-9
  check "value option weights" ((clubs.map fun o => near o.totalWeight 1.0) == some true)
  check "value option win rate" ((clubs.map fun o => near o.winRate 0.5) == some true)
  -- calibrated: lost schneider, lost, won, won schneider win 0, 0.5, 1, 1 of the time
  let rates := #[0.0, 0.5, 1.0, 1.0].flatMap (Array.replicate 12)
  let .ok cm := AI.Network.parse (zero ++ matrixBytes 4 12 rates ++
    matrixBytes 1 12 (Array.replicate 12 0.0)) | check "parse calibrated model" false
  let opts := AI.valueOptions cm { seat := 0, hand, history := #v[0, 0, 0] } false
  let clubs := opts.find? (·.contract == { kind := .suit .clubs })
  check "calibrated win rate" ((clubs.map fun o => near o.winRate 0.625) == some true)
  check "calibrated weights" ((clubs.map fun o => near o.totalWeight 1.0) == some true)


def trickEq (a b : Trick) : Bool := a.leader == b.leader && a.cards == b.cards

open Protocol in
def testProtocol : TestM Unit := do
  -- cards
  let names := Card.all.map cardName
  check "card names distinct" (names.toList.eraseDups.length == 32)
  check "card names round trip" (Card.all.all fun c => cardOf? (cardName c) == some c)
  check "card notation" (cardName (card! "CJ") == "CJ" && cardName (card! "HT") == "H10"
    && cardName (card! "D7") == "D7")
  check "strict card notation" ((cardOf? "c10").isNone && (cardOf? "HT").isNone && (cardOf? "C1").isNone)
  -- game types
  let games := allGames.map gameName
  check "29 game types" (games.size == 29 && games.toList.eraseDups.length == 29) s!"{games}"
  check "game types round trip" (allGames.all fun c => gameOf? (gameName c) == some c.normalize)
  check "game type names" (gameName { kind := .suit .clubs, hand := true, schneiderAnnounced := true }
      == "clubs-hand-schneider" && gameName { kind := .grand, hand := true, ouvert := true } == "grand-ouvert"
    && gameName { kind := .null, hand := true, ouvert := true } == "null-hand-ouvert"
    && gameName { kind := .suit .diamonds } == "diamonds"
    && gameName { kind := .grand, schneiderAnnounced := true } == "grand")
  check "game type parsing" ((gameOf? "grand-hand-schwarz").map (·.schneiderAnnounced) == some true
    && (gameOf? "Grand").isNone && (gameOf? "null-schneider").isNone)
  -- patterns
  let m (p g : String) : Bool := match patternOf? p, gameOf? g with
    | some p, some g => p.matches g
    | _, _ => false
  check "pattern suit" (m "suit" "clubs-hand" && m "suit" "hearts" && !m "suit" "grand")
  check "pattern plain" (m "null-plain" "null" && !m "null-plain" "null-hand" && m "null" "null-hand-ouvert")
  check "pattern variants" (m "suit-hand" "hearts-hand" && !m "suit-hand" "hearts"
    && m "grand-ouvert" "grand-ouvert" && m "spades" "spades-ouvert" && !m "spades" "clubs")
  check "invalid patterns" ((patternOf? "null-schneider").isNone && (patternOf? "foo").isNone
    && (patternOf? "grand-hand-ouvert").isNone)
  -- views, positions and events survive the JSON round trip
  let mut g := Rng.ofSeed 21
  for k in [0:30] do
    let (v, _, g') := randomView g k
    g := g'
    let j := Lean.Json.mkObj (playFields v)
    match playView? (Lean.Json.parse j.compress |>.toOption.getD .null) v.seat with
    | none => check "play view round trip" false j.compress
    | some w =>
      check "play view round trip" (w.hand == v.hand && w.declarer == v.declarer
        && w.contract == v.contract.normalize && w.bid == v.bid && w.skat == v.skat
        && w.tricks.size == v.tricks.size && (w.tricks.zip v.tricks).all (fun (a, b) => trickEq a b)
        && trickEq w.trick v.trick && w.auction == v.auction) j.compress
  for _ in [0:20] do
    let (p, g') := randomPosition g 3
    g := g'
    let r : SolveRequest := { position := p, skat := ∅ }
    match solveRequest? (Lean.Json.mkObj (solveFields r)) with
    | none => check "solve request round trip" false
    | some q =>
      let p' := q.position
      check "solve request round trip" (p'.hands.toArray == p.hands.toArray && p'.leader == p.leader
        && p'.table == p.table && p'.declarer == p.declarer && p'.declarerPoints == p.declarerPoints
        && p'.declarerTricks == p.declarerTricks && p'.defenderTricks == p.defenderTricks)
    let expected := match goalOf p.contract with
      | .points => bruteForcePoints p
      | _ => if bruteForceTrick p then 0 else 1
    check "solve value" (solveValue p == expected) s!"{solveValue p} vs {expected}"
  let events : List Event := [.bid 1 0 (some 18), .bid 2 1 none, .hold 1 0 true, .passedIn,
    .declared 0 { kind := .null, ouvert := true } (some (cards! "C7 C8")), .played 2 (card! "SA")]
  for e in events do
    let back := event? (Lean.Json.mkObj (eventFields e))
    check "event round trip" ((back.map fun b => (Lean.Json.mkObj (eventFields b)).compress)
      == some (Lean.Json.mkObj (eventFields e)).compress)

open Skat.League in
def testRegistry : TestM Unit := do
  let manifest := "# comment\nname = \"x\" # trailing\nauthor = \"A # B\"\nlanguage = \"Rust\"\n" ++
    "protocol = 1\ncapabilities = [\"play\",\n  \"bidding\"]\ngames = [\"suit\"]\nrun = \"./x\"\n"
  match Manifest.parse manifest with
  | .error e => check "manifest" false e
  | .ok m =>
    check "manifest" (m.name == "x" && m.author == "A # B" && m.capabilities == #["play", "bidding"]
      && m.build.isNone && m.code == #["."] && m.protocol == 1)
  check "manifest needs run" (Manifest.parse "name = \"x\"" |>.toOption |>.isNone)
  let sha := "0123456789abcdef0123456789abcdef01234567"
  let reg := s!"[[submission]]\nname = \"a\"\nrepo = \"https://github.com/o/r\"\nrev = \"{sha}\"\n\n" ++
    "[[submission]]\nname = \"b\"\npath = \"examples/b\"\n"
  match parseRegistry reg with
  | .error e => check "registry" false e
  | .ok es =>
    check "registry" (es.size == 2 && es[0]!.name == "a" && es[1]!.name == "b"
      && (es[0]!.source matches .repo _ _) && (es[1]!.source matches .path _))
  let bad (r : String) := (parseRegistry s!"[[submission]]\nname = \"a\"\n{r}").toOption.isNone
  check "registry needs a full sha" (bad "repo = \"https://github.com/o/r\"\nrev = \"0123abc\"")
  check "registry needs a GitHub repo" (bad s!"repo = \"https://example.com/o/r\"\nrev = \"{sha}\"")
  check "registry needs one source" (bad s!"path = \"x\"\nrepo = \"https://github.com/o/r\"\nrev = \"{sha}\"")

  -- names become file names
  for name in ["../x", "a/b", ".", "..", "", ".hidden", "-x", "a b"] do
    check s!"registry rejects the name {name.quote}"
      (parseRegistry s!"[[submission]]\nname = {name.quote}\npath = \"x\"\n").toOption.isNone
    check s!"manifest rejects the name {name.quote}"
      (Manifest.parse (manifest.replace "name = \"x\"" s!"name = {name.quote}")).toOption.isNone
  for name in ["a", "my-engine_2.0", "X1"] do
    check s!"accepts the name {name}" (validName name)

/-- Run a shell command, ignoring its output. -/
def sh (cmd : String) : IO Unit := do
  let _ ← IO.Process.output { cmd := "sh", args := #["-c", cmd] }

/-- Does `s` contain `t`? -/
def has (s t : String) : Bool := (s.splitOn t).length > 1

open Skat.League in
/-- `assets` of `skat-submission.toml`: parsing and strict validation. -/
def testAssetManifest : TestM Unit := do
  let base := "name = \"x\"\nauthor = \"a\"\nlanguage = \"Rust\"\nprotocol = 1\ncapabilities = [\"play\"]\n" ++
    "games = [\"suit\"]\nrun = \"./x\"\n"
  let sha := "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  let url := "https://github.com/jane/my-engine/releases/download/v1.0+1/joint.bin"
  let one (path url sha : String) (extra : String := "") : String :=
    s!"\{ path = {path.quote}, url = {url.quote}, sha256 = {sha.quote}{extra} }"
  let parse (assets : String) (limits : AssetLimits := {}) :=
    Manifest.parse (base ++ s!"assets = {assets}\n") limits
  match parse s!"[\n  {one "weights/joint.bin" url sha ", size = 1234"},\n  {one "book.txt" "data/book.txt" sha} ,\n]" with
  | .error e => check "assets: parse" false e
  | .ok m =>
    check "assets: parse" (m.assets.size == 2 && m.assets[0]!.path == "weights/joint.bin" &&
      m.assets[0]!.url == url && m.assets[0]!.sha256 == sha && m.assets[0]!.size == some 1234 &&
      m.assets[1]!.size.isNone && m.assets[1]!.isLocalSource && !m.assets[0]!.isLocalSource)
  check "assets: none by default" ((Manifest.parse base).toOption.map (·.assets.size) == some 0)
  check "assets: empty array" ((parse "[]").toOption.map (·.assets.size) == some 0)
  check "assets: upper-case hash"
    ((parse s!"[{one "a" url sha.toUpper}]").toOption.map (·.assets[0]!.sha256) == some sha)
  let rejects (name assets : String) (limits : AssetLimits := {}) :=
    check s!"assets: rejects {name}" ((parse assets limits).toOption.isNone)
  for p in ["/etc/passwd", "../x", "a/../../x", "a//b", "./a", "a/./b", "a/", "", ".git/hooks/x",
      "a/.GIT/x", "a b", "a\\b", "~/x", "a:b", "é"] do
    rejects s!"the path {p.quote}" s!"[{one p url sha}]"
  for u in ["http://github.com/jane/e/releases/download/v1/x",
      "https://example.com/jane/e/releases/download/v1/x",
      "https://github.com.evil.com/jane/e/releases/download/v1/x",
      "https://github.com@evil.com/jane/e/releases/download/v1/x",
      "https://github.com/jane/e/archive/v1.tar.gz", "https://github.com/jane/e/releases/download/v1/x?y=1",
      "https://github.com/jane/e/releases/download/../x",
      "https://github.com/jane/e/releases/download/v1/../../x",
      "https://github.com/jane/e/releases/download/v1/", "https://objects.githubusercontent.com/x",
      "https://github.com/jane/e/releases/download/v1/x#y", "/etc/passwd", "../x", "file:///etc/passwd", ""] do
    rejects s!"the url {u.quote}" s!"[{one "a" u sha}]"
  rejects "a missing hash" s!"[\{ path = \"a\", url = {url.quote} }]"
  rejects "a missing url" s!"[\{ path = \"a\", sha256 = {sha.quote} }]"
  rejects "a missing path" s!"[\{ url = {url.quote}, sha256 = {sha.quote} }]"
  rejects "a short hash" s!"[{one "a" url (sha.drop 1).toString}]"
  rejects "a hash that is not hex" s!"[{one "a" url ((sha.drop 1).toString ++ "g")}]"
  rejects "an unknown key" s!"[{one "a" url sha ", mode = \"755\""}]"
  rejects "a string size" s!"[{one "a" url sha ", size = \"1\""}]"
  rejects "a negative size" s!"[{one "a" url sha ", size = -1"}]"
  rejects "a duplicate key" s!"[{one "a" url sha ", path = \"b\""}]"
  rejects "duplicate paths" s!"[{one "a" url sha}, {one "a" url sha}]"
  rejects "nested paths" s!"[{one "w" url sha}, {one "w/x" url sha}]"
  rejects "a list of strings" "[\"a\"]"
  rejects "a string" "\"a\""
  rejects "a file over the cap" s!"[{one "a" url sha ", size = 101"}]" { maxFileBytes := 100 }
  rejects "assets over the total cap" s!"[{one "a" url sha ", size = 60"}, {one "b" url sha ", size = 60"}]"
    { maxFileBytes := 100, maxTotalBytes := 100 }
  rejects "too many assets" s!"[{one "a" url sha}, {one "b" url sha}]" { maxCount := 1 }
  check "assets: caps are configurable"
    ((parse s!"[{one "a" url sha ", size = 300000000"}]"
      { maxFileBytes := 400000000, maxTotalBytes := 400000000 }).toOption.isSome)
  check "assets: default caps" ((parse s!"[{one "a" url sha ", size = 104857601"}]").toOption.isNone &&
    (parse s!"[{one "a" url sha ", size = 104857600"}]").toOption.isSome)
  -- the hosts of downloads and redirects
  for (u, ok) in [("https://github.com/o/r/releases/download/v1/x", true),
      ("https://release-assets.githubusercontent.com/github-production-release-asset/1/2?sp=r&sig=x", true),
      ("https://objects.githubusercontent.com/x", true), ("https://GitHub.com/x", true),
      ("http://release-assets.githubusercontent.com/x", false), ("https://evil.com/x", false),
      ("https://github.com.evil.com/x", false), ("https://github.com@evil.com/x", false),
      ("https://github.com:8443/x", false), ("https://evil.com/github.com", false),
      ("https://evil.com?github.com", false), ("ftp://github.com/x", false), ("", false)] do
    check s!"assets: download from {u.quote} allowed: {ok}" (allowedUrl u == ok)
  -- the harness's image checks the assets after the build
  let a : Asset := { path := "weights/joint.bin", url, sha256 := sha }
  match dockerfileFor "python" (some "make") "" #[a] with
  | .ok f =>
    let lines := (f.splitOn "\n").toArray
    let idx (p : String) := lines.findIdx? (·.startsWith p)
    check "assets: the image checks them after the build"
      (has f s!"'{sha}  weights/joint.bin'" && has f "sha256sum -c" &&
       ((idx "RUN [\"sh\", \"-c\", \"make\"]").getD 99) < ((idx "RUN [\"sh\", \"-c\", \"printf").getD 0)) f
  | .error e => check "assets: the image checks them after the build" false e
  check "assets: no check without assets" (!has ((dockerfileFor "python" none "").toOption.getD "") "sha256sum")

open Skat.League in
/-- Placing assets from local sources (no network): cache by hash, mismatches, existing paths, links. -/
def testAssetPlacement : TestM Unit := do
  let tmp ← IO.FS.createTempDir
  let q := tmp.toString.quote
  sh s!"cd {q} && mkdir -p repo/data sub cache && printf 'weights 1\\n' > repo/data/w.bin"
  let sha ← sha256File (tmp / "repo/data/w.bin")
  let cfg : AssetConfig := { cache := tmp / "cache" }
  let mk (assets : Array Asset) : Manifest :=
    { name := "x", author := "a", language := "Python", protocol := 1, capabilities := #["play"],
      games := #["suit"], build := none, run := "true", code := #["."], assets }
  let a : Asset := { path := "weights/w.bin", url := "data/w.bin", sha256 := sha, size := some 10 }
  let root := tmp / "repo"
  let err (m : Manifest) (d : System.FilePath) (local_ : Bool := true) (c : AssetConfig := cfg) :
      IO String := do
    match ← (placeAssets c root d local_ m).toBaseIO with
    | .ok _ => return ""
    | .error e => return toString e
  match ← (placeAssets cfg root (tmp / "sub") true (mk #[a])).toBaseIO with
  | .ok ps =>
    check "assets: placed" (ps.size == 1 && ps[0]!.bytes == 10 &&
      (← IO.FS.readFile (tmp / "sub/weights/w.bin")) == "weights 1\n")
    check "assets: cached by hash" (← (tmp / "cache" / sha).pathExists)
    let mode ← IO.Process.output { cmd := "stat", args := #["-c", "%a", (tmp / "sub/weights/w.bin").toString] }
    check "assets: placed read-only" (mode.stdout.trimAscii.toString == "444") mode.stdout
    let j := (assetsJson ps).compress
    check "assets: results" (has j "\"bytes\":10" && has j sha && has j "\"path\":\"weights/w.bin\"" &&
      has j "\"url\":\"data/w.bin\"") j
  | .error e => check "assets: placed" false (toString e)
  let e ← err (mk #[a]) (tmp / "sub")
  check "assets: an earlier run's file is kept" e.isEmpty e
  -- from the cache: the source is gone
  sh s!"rm -f {q}/repo/data/w.bin"
  let e ← err (mk #[a]) (tmp / "sub2")
  check "assets: from the cache" (e.isEmpty && (← (tmp / "sub2/weights/w.bin").pathExists)) e
  -- a corrupted cache entry is not used (and here the source is gone)
  sh s!"chmod u+w {q}/cache/{sha}; printf 'x' > {q}/cache/{sha}"
  let e ← err (mk #[a]) (tmp / "sub3")
  check "assets: a corrupted cache entry is not used" (has e "no such file") e
  sh s!"printf 'weights 2\\n' > {q}/repo/data/w.bin"
  let e ← err (mk #[a]) (tmp / "sub3")
  check "assets: a hash mismatch fails with a clear message"
    (has e "asset weights/w.bin" && has e "SHA-256" && has e s!"expected {sha}") e
  check "assets: nothing placed after a mismatch" !(← (tmp / "sub3/weights/w.bin").pathExists)
  check "assets: nothing cached after a mismatch"
    ((← (tmp / "cache").readDir).all fun f => f.fileName == sha)
  let sha2 ← sha256File (tmp / "repo/data/w.bin")
  let b : Asset := { a with sha256 := sha2, size := none }
  let e ← err (mk #[{ b with size := some 11 }]) (tmp / "sub3")
  check "assets: a size mismatch fails" (has e "expected size 11") e
  let e ← err (mk #[b]) (tmp / "sub3")
  check "assets: without size" e.isEmpty e
  let e ← err (mk #[{ b with path := "w3.bin" }]) (tmp / "sub5") (c := { cfg with limits.maxFileBytes := 5 })
  check "assets: over the file cap" (has e "limit") e
  let e ← err (mk #[{ b with path := "w3.bin" }, { b with path := "w4.bin" }]) (tmp / "sub5")
    (c := { cfg with limits.maxTotalBytes := 15 })
  check "assets: over the total cap" (has e "in total") e
  let e ← err (mk #[{ b with path := "w4.bin" }]) (tmp / "sub5") (local_ := false)
  check "assets: no local source for remote submissions" (has e "not a GitHub release download") e
  -- existing paths and links
  sh s!"mkdir -p {q}/sub4/out && printf 'mine' > {q}/sub4/w.bin && ln -s {q}/sub4/out {q}/sub4/link && \
    ln -s /nonexistent {q}/sub4/dangling"
  for p in ["w.bin", "link/w.bin", "dangling", "link"] do
    let e ← err (mk #[{ b with path := p }]) (tmp / "sub4")
    check s!"assets: refuses the existing or linked path {p}" (has e s!"asset {p}") e
  check "assets: nothing written through a link" (← (tmp / "sub4/out").readDir).isEmpty
  -- assets are not code
  sh s!"printf 'a\\nb\\n' > {q}/sub3/main.py"
  let size ← codeSize (tmp / "sub3") #["."] false #["weights/w.bin"]
  check "assets: not counted as code" (size.files == 1 && size.lines == 2) s!"{size.files} files"
  sh s!"chmod -R u+w {q}; rm -rf {q}"

/--
The elan step of the Lean image, run with a fake `uname` and `curl` (which
returns a tarball with a fake `elan-init`): it installs only a binary with the
pinned SHA-256, on a known architecture.
-/
def testElanSetup : TestM Unit := do
  let dir ← IO.FS.createTempDir
  let q := dir.toString.quote
  sh s!"cd {q} && mkdir bin pkg && printf '#!/bin/sh\\ntouch {q}/ran\\n' > pkg/elan-init && \
    chmod +x pkg/elan-init && tar -czf fake.tar.gz -C pkg elan-init && \
    printf '#!/bin/sh\\nwhile [ $# -gt 0 ]; do [ \"$1\" = -o ] && cp {q}/fake.tar.gz \"$2\"; shift; done\\n' > bin/curl && \
    chmod +x bin/curl && sha256sum fake.tar.gz | cut -d' ' -f1 > fake.sha"
  let fakeSha := (← IO.FS.readFile (dir / "fake.sha")).trimAscii.toString
  -- the last RUN of the setup, with its lines joined and its files in `dir`
  let step := ((Skat.League.leanSetup.splitOn "RUN ").getLast!).replace "\\\n" " " |>.replace "/tmp" dir.toString
  let run (arch script : String) : IO (UInt32 × Bool) := do
    sh s!"rm -f {q}/ran && printf '#!/bin/sh\\necho {arch}\\n' > {q}/bin/uname && chmod +x {q}/bin/uname"
    let path := s!"{(dir / "bin").toString}:/usr/bin:/bin"
    let out ← IO.Process.output { cmd := "sh", args := #["-c", script], env := #[("PATH", some path)] }
    return (out.exitCode, ← (dir / "ran").pathExists)
  let (code, ran) ← run "x86_64" step
  check "sandbox: an elan binary with another SHA-256 does not run" (code != 0 && !ran)
  let (code, ran) ← run "mips" step
  check "sandbox: no elan binary for an unknown architecture" (code != 0 && !ran)
  let pinned := (Skat.League.elanSha256.lookup "x86_64").getD ""
  let (_, ran) ← run "x86_64" (step.replace pinned fakeSha)
  check "sandbox: the elan binary with the pinned SHA-256 runs" ran
  sh s!"rm -rf {q}"

open Skat.League in
def testCodeSize : TestM Unit := do
  let dir ← IO.FS.createTempDir
  let q := dir.toString.quote
  sh s!"cd {q} && mkdir src && printf 'a\\nb\\n\\nc\\n' > src/main.x && ln -s . src/loop && \
    ln -s /dev/zero src/zero && ln -s /etc/passwd passwd && mkfifo src/fifo && ln -s / root && \
    head -c 2000000 /dev/zero | tr '\\0' 'a' > src/big"
  let start ← IO.monoMsNow
  let size ← (some <$> codeSize dir #["."] false).toBaseIO
  let ms := (← IO.monoMsNow) - start
  match size with
  | .ok (some s) =>
    check "code size skips links, devices, pipes and big files" (s.files == 1 && s.lines == 3)
      s!"{s.files} files, {s.lines} lines"
  | _ => check "code size skips links, devices, pipes and big files" false "error"
  check "code size is quick" (ms < 5000) s!"{ms} ms"
  for c in ["root/etc", "/etc", "../x", "passwd"] do
    let r ← (codeSize dir #[c] false).toBaseIO
    check s!"code path {c} must stay inside a remote submission" (r matches .error _)
  sh s!"rm -rf {q}"

/-- A submission written in `sh`, in a temporary directory. -/
def shSubmission (body : String) : IO Skat.League.Command := do
  let dir ← IO.FS.createTempDir
  IO.FS.writeFile (dir / "main.sh") (
    "hello() { printf '{\"id\":%s,\"protocol\":1,\"name\":\"t\",\"capabilities\":[\"play\"],\"games\":[\"suit\"]}\\n' \"$1\"; }\n" ++
    "idof() { printf '%s' \"$1\" | sed -n 's/.*\"id\":\\([0-9]*\\).*/\\1/p'; }\n" ++ body)
  return { run := "sh main.sh", dir }

/-- Is the process with this id gone (or a zombie)? -/
def processGone (pid : String) : IO Bool := do
  try
    let s ← IO.FS.readFile s!"/proc/{pid}/status"
    return (s.splitOn "\n").any fun l => l.startsWith "State:" && (l.splitOn "Z").length > 1
  catch _ => return true

/-- Wait until the process with this id is gone, for at most `ms` milliseconds. -/
partial def waitGone (pid : String) (ms : Nat := 10000) : IO Bool := do
  let deadline := (← IO.monoMsNow) + ms
  let rec loop : IO Bool := do
    if ← processGone pid then return true
    if (← IO.monoMsNow) ≥ deadline then return false
    IO.sleep 50
    loop
  loop

/-- The ids in `main.pid` and `sleep.pid` of a test submission, once both are written. -/
partial def waitPids (dir : System.FilePath) (ms : Nat := 5000) : IO (List String) := do
  let deadline := (← IO.monoMsNow) + ms
  let rec loop : IO (List String) := do
    let read (f : String) : IO String := do
      try return (← IO.FS.readFile (dir / f)).trimAscii.toString catch _ => return ""
    let pids ← ["main.pid", "sleep.pid"].mapM read
    if pids.all (!·.isEmpty) || (← IO.monoMsNow) ≥ deadline then return pids
    IO.sleep 50
    loop
  loop

open Skat.League in
def testClient : TestM Unit := do
  let limits : Limits := { helloMs := 3000, requestMs := 300, graceMs := 100, maxLineBytes := 1000 }
  -- a stray line before the first answer: the harness restarts the process to resynchronise
  let stray ← shSubmission "while IFS= read -r line; do
  case \"$line\" in *bye*) exit 0;; esac
  id=$(idof \"$line\"); [ -z \"$id\" ] && continue
  case \"$line\" in *'\"hello\"'*) hello \"$id\"; continue;; esac
  [ -e strayed ] || { touch strayed; echo 'stray line'; }
  printf '{\"id\":%s,\"ok\":true}\\n' \"$id\"
done"
  let (c, hello) ← Client.start "stray" stray limits (← Stats.new)
  check "client: handshake" (hello matches .ok _)
  let r1 ← c.request "x" []
  let r2 ← c.request "x" []
  check "client: a stray line is a failure" (r1 matches .error _)
  check "client: the next request is answered after a restart" (r2 matches .ok _) (match r2 with | .error e => e | .ok j => j.compress)
  check "client: exits after bye" (← c.close)
  -- an answer line over the limit
  let long ← shSubmission "while IFS= read -r line; do
  case \"$line\" in *bye*) exit 0;; esac
  id=$(idof \"$line\"); [ -z \"$id\" ] && continue
  case \"$line\" in *'\"hello\"'*) hello \"$id\"; continue;; esac
  head -c 5000 /dev/zero | tr '\\0' 'a'; echo
done"
  let (c, _) ← Client.start "long" long limits (← Stats.new)
  let r ← c.request "x" []
  check "client: a long line is a failure" (match r with | .error e => (e.splitOn "longer").length > 1 | _ => false)
  let _ ← c.close
  -- ignores SIGTERM, never answers, and leaves a descendant in a session of its own that keeps
  -- stdout open
  let hang ← shSubmission "trap '' TERM
while IFS= read -r line; do
  id=$(idof \"$line\"); [ -z \"$id\" ] && continue
  case \"$line\" in *'\"hello\"'*) hello \"$id\"; continue;; esac
  setsid sh -c 'echo $$ > escaped.pid; trap \"\" TERM; while :; do sleep 1; done' &
  while :; do sleep 1; done
done"
  let (c, _) ← Client.start "hang" hang limits (← Stats.new)
  let start ← IO.monoMsNow
  let r ← c.request "x" []
  let ms := (← IO.monoMsNow) - start
  check "client: a hanging submission times out" (match r with | .error e => e.startsWith "no answer" | _ => false)
  check "client: the timeout is kept" (ms < 2000) s!"{ms} ms"
  let pid := ((← IO.FS.readFile (hang.dir / "escaped.pid")).trimAscii.toString)
  check "client: escaped descendants are killed" (← waitGone pid) pid
  let start ← IO.monoMsNow
  let _ ← c.close
  check "client: close returns" ((← IO.monoMsNow) - start < 5000)
  -- does not read its input: writes block
  let deaf ← shSubmission "IFS= read -r line; hello \"$(idof \"$line\")\"
while :; do sleep 1; done"
  let (c, _) ← Client.start "deaf" deaf limits (← Stats.new)
  let start ← IO.monoMsNow
  c.notify (Lean.Json.mkObj [("type", "x"), ("pad", Lean.Json.str (String.ofList (List.replicate 1000000 'a')))])
  let r ← c.request "x" []
  let ms := (← IO.monoMsNow) - start
  check "client: blocked writes time out" ((r matches .error _) && ms < 3000) s!"{ms} ms"
  let _ ← c.close
  -- abort while the process is being closed: it ignores bye, EOF and SIGTERM, so `close` waits
  let linger ← shSubmission "trap '' TERM
IFS= read -r line; hello \"$(idof \"$line\")\"
sleep 1000 & echo $! > sleep.pid
echo $$ > main.pid
wait"
  let (c, _) ← Client.start "linger" linger limits (← Stats.new)
  let closing ← IO.asTask (prio := .dedicated) c.close
  let pids ← waitPids linger.dir
  IO.sleep 300
  let start ← IO.monoMsNow
  c.abort
  let gone := pids.all (!·.isEmpty) && (← pids.allM (waitGone · 1000))
  check "client: abort kills a process that is being closed" (gone && (← IO.monoMsNow) - start < 1500) s!"{pids}"
  let _ ← IO.wait closing
  -- abort while the process is starting: it never answers the handshake
  let slow ← shSubmission "trap '' TERM
sleep 1000 & echo $! > sleep.pid
echo $$ > main.pid
wait"
  let c ← Client.new "slow" slow limits (← Stats.new)
  let starting ← IO.asTask (prio := .dedicated) c.connect
  let pids ← waitPids slow.dir
  let start ← IO.monoMsNow
  c.abort
  let gone := pids.all (!·.isEmpty) && (← pids.allM (waitGone · 1000))
  check "client: abort kills a process in its handshake" (gone && (← IO.monoMsNow) - start < 1500) s!"{pids}"
  check "client: the handshake fails" ((← IO.wait starting) matches .ok (.error _))
  check "client: an aborted client starts no process" ((← c.connect) matches .error _)
  for cmd in [stray, long, hang, deaf, linger, slow] do sh s!"rm -rf {cmd.dir.toString.quote}"

open Skat.League in
def testSandbox : TestM Unit := do
  let ct : Container := { config := {}, image := "skat-league/x-1", workdir := some "/submission/a" }
  let args := runArgs ct "skat-league-n" "/tmp/n.cid" "m" "python3 main.py"
  let pair (a b : String) : Bool := Id.run do
    for i in [0:args.size - 1] do
      if args[i]! == a && args[i + 1]! == b then return true
    return false
  for (a, b) in [("--network", "none"), ("--cap-drop", "ALL"), ("--security-opt", "no-new-privileges"),
      ("--user", "65534:65534"), ("--memory", "2048m"), ("--memory-swap", "2048m"),
      ("--pids-limit", "256"), ("--cpus", "1"), ("--tmpfs", "/tmp:rw,nosuid,nodev,size=256m"),
      ("--entrypoint", "sh"), ("--workdir", "/submission/a"), ("--cidfile", "/tmp/n.cid"),
      ("--pull", "never")] do
    check s!"sandbox: docker run {a} {b}" (pair a b) (" ".intercalate args.toList)
  check "sandbox: read-only root" (args.contains "--read-only")
  check "sandbox: no privileged flags"
    (!args.any fun a => a == "--privileged" || has a "seccomp" || has a "unconfined" || a == "--network=host")
  check "sandbox: image, then the run command" (args.toList.drop (args.size - 3) == ["skat-league/x-1", "-c", "python3 main.py"])
  let m : Manifest := { name := "My.Engine", author := "a", language := "Python 3", protocol := 1
                        capabilities := #["play"], games := #["suit"], build := some "make \"x\" && echo 'y'"
                        run := "sh main.sh", code := #["."] }
  for (lang, img) in [("Python 3", some "python"), ("python3", some "python"), ("Lean 4", some "lean"),
      ("C++", some "cpp"), ("C", some "c"), ("Go", some "go"), ("Rust", some "rust"),
      ("Haskell", some "haskell"), ("Java", some "java"), ("Brainfuck", none), ("Coq", none)] do
    check s!"sandbox: base image of {lang}" ((baseImageOf { m with language := lang }).toOption == img)
  check "sandbox: image must be on the allow-list"
    ((baseImageOf { m with image := some "ubuntu:latest" }).toOption.isNone)
  check "sandbox: image tags are lower case" (imageTag "My.Engine" == (imageTag "My.Engine").toLower
    && (imageTag "My.Engine").startsWith "skat-league/my-engine-")
  check "sandbox: image tags have only a-z, 0-9 and -"
    (((imageTag "A_b.C-9").drop "skat-league/".length).all fun c => c.isLower || c.isDigit || c == '-')
  check "sandbox: image tags keep different names apart" (imageTag "a.b" != imageTag "a_b")
  check "sandbox: base images are pinned by digest"
    (baseImages.all fun (_, i, _) => has i ":" && has i "@sha256:" && (i.splitOn "@sha256:")[1]!.length == 64)
  check "sandbox: the frontend is pinned by digest"
    (dockerfileFrontend.startsWith "docker/dockerfile:1@sha256:" && (dockerfileFrontend.splitOn "@sha256:")[1]!.length == 64)
  check "sandbox: the elan binary is pinned and checked"
    (has leanSetup s!"/releases/download/{elanVersion}/elan-$arch-unknown-linux-gnu.tar.gz"
      && has leanSetup "| sha256sum -c -" && !has leanSetup "latest" && !has leanSetup "elan-init.sh"
      && elanSha256.all fun (a, h) => h.length == 64 && has leanSetup s!"{a}) sha={h} ;;")
  for (f, d) in [("# syntax=docker/dockerfile:1\nFROM x\n", true), ("#SYNTAX = foo/bar\nFROM x\n", true),
      ("  # syntax=x\n", true), ("FROM x\n# escape=`\nRUN true\n", false), ("FROM x\nRUN echo syntax=1\n", false),
      ("\uFEFF# syntax=x\nFROM x\n", true), ("\uFEFF\uFEFF  #syntax=x\n", true),
      ("#!/usr/bin/env docker\n# syntax=x\nFROM x\n", true), ("// syntax=x\nFROM x\n", true),
      ("\uFEFF//SYNTAX = x\r\nFROM x\r\n", true), ("{\"syntax\": \"x\"}\n", true),
      ("\uFEFF \n{\"Syntax\": \"x\"}", true), ("FROM x\n// a comment\nRUN true\n", false),
      ("FROM x\n# syntaxes are fine\n", false), ("FROM x\nRUN echo '{\"syntax\": 1}'\n", false),
      -- a `#!` line before the JSON form, and white space that only Unicode knows
      ("#!/x\n{\"syntax\":\"evil/frontend\"}", true), ("\uFEFF#!/x\n{\"syntax\":\"evil/frontend\"}", true),
      ("#!/x\r\n \u00A0{\"syntax\":\"x\"}", true), ("#\x0Csyntax=evil/fe\nFROM x", true),
      ("\x0B//\u2003syntax=evil/fe\nFROM x", true), ("# syntax\x0C=evil/fe\nFROM x", true),
      ("\u3000#\u0085syntax\u00A0=x\nFROM x", true), ("\u0085\n\u2028{\"syntax\":\"x\"}", true),
      ("# check=error=true\n#\u200Bsyntax=x\nFROM x", true), ("# a comment about SyNtAx\nFROM x", true),
      ("#!/usr/bin/env docker\nFROM x\n", false), ("\uFEFF# escape=`\n\nFROM x\n", false)] do
    check s!"sandbox: syntax directive in {f.quote}" (hasSyntaxDirective f == d)
  testElanSetup
  match dockerfileFor "python" m.build "sub" with
  | .ok f => check "sandbox: Dockerfile" (has f "FROM python:3.12-slim@sha256:" && has f "WORKDIR /submission/sub"
      && has f "RUN [\"sh\", \"-c\", \"make \\\"x\\\" && echo 'y'\"]") f
  | .error e => check "sandbox: Dockerfile" false e
  let r ← (buildContainer {} { m with context := "../.." } "." false (build := false)).toBaseIO
  check "sandbox: the context of a remote submission stays inside" (r matches .error _)
  let r ← (buildContainer {} { m with dockerfile := some "/etc/Dockerfile" } "." false (build := false)).toBaseIO
  check "sandbox: the Dockerfile of a remote submission stays inside" (r matches .error _)
  -- the container path of the client, with tests/mock-docker/docker in place of Docker
  let state ← IO.FS.createTempDir
  let mock ← IO.FS.realPath "tests/mock-docker/docker"
  let wrapper (name env : String) : IO String := do
    let f := state / name
    IO.FS.writeFile f s!"#!/bin/sh\nMOCK_DOCKER_STATE={state.toString.quote} {env} exec {mock.toString.quote} \"$@\"\n"
    sh s!"chmod +x {f.toString.quote}"
    return f.toString
  let cfg : SandboxConfig := { runtime := ← wrapper "docker" "" }
  let echo ← shSubmission "while IFS= read -r line; do
  case \"$line\" in *bye*) exit 0;; esac
  id=$(idof \"$line\"); [ -z \"$id\" ] && continue
  case \"$line\" in *'\"hello\"'*) hello \"$id\"; continue;; *crash*) exit 1;; esac
  case \"$line\" in *hang*) while :; do sleep 1; done;; esac
  printf '{\"id\":%s,\"ok\":true}\\n' \"$id\"
done"
  let ct ← buildContainer cfg m echo.dir false
  let calls : IO String := IO.FS.readFile (state / "calls")
  check "sandbox: builds the image with the pinned frontend"
    (has (← calls) s!"build -t {imageTag m.name} --build-arg BUILDKIT_SYNTAX={dockerfileFrontend} -f -")
  check "sandbox: the image id is recorded" (ct.imageId.startsWith "sha256:" && ct.base.isSome)
  -- an image with a VOLUME is refused
  IO.FS.writeFile (echo.dir / "Dockerfile") "FROM scratch\nVOLUME /data\n"
  let r ← (buildContainer cfg { m with dockerfile := some "Dockerfile" } echo.dir false (name := "vol")).toBaseIO
  check "sandbox: an image with a VOLUME is refused"
    (match r with | .error e => has (toString e) "VOLUME" | _ => false)
  IO.FS.writeFile (echo.dir / "Dockerfile") "FROM scratch\n"
  let r ← (buildContainer cfg { m with dockerfile := some "Dockerfile" } echo.dir false (name := "novol")).toBaseIO
  check "sandbox: an image without a VOLUME is accepted" (r matches .ok _)
  IO.FS.writeFile (echo.dir / "Dockerfile") "# syntax=evil/frontend\nFROM scratch\n"
  let r ← (buildContainer cfg { m with dockerfile := some "Dockerfile" } echo.dir false (name := "syn")).toBaseIO
  check "sandbox: a Dockerfile with its own frontend is refused" (r matches .error _)
  IO.FS.removeFile (echo.dir / "Dockerfile")
  let limits : Limits := { helloMs := 3000, requestMs := 300, graceMs := 100, stderr := false }
  let cmd : Command := { echo with container := some ct }
  let (c, hello) ← Client.start "c" cmd limits (← Stats.new)
  check "sandbox: handshake through docker run" (hello matches .ok _)
  check "sandbox: answers" ((← c.request "x" []) matches .ok _)
  check "sandbox: runs with the limits" (has (← calls) "--network none")
  let r ← c.request "hang" []
  check "sandbox: a hanging container times out" (match r with | .error e => e.startsWith "no answer" | _ => false)
  check "sandbox: the container is stopped with docker kill" (has (← calls) "kill --signal KILL skat-league-")
  check "sandbox: the container is removed with its volumes" (has (← calls) "rm -f -v skat-league-")
  check "sandbox: restarted after the timeout" ((← c.request "x" []) matches .ok _)
  check "sandbox: exits after bye" (← c.close)
  let left ← System.FilePath.readDir (state / "containers")
  check "sandbox: no container left" left.isEmpty s!"{left.size}"
  -- out of memory: the mock reports every container as OOM-killed
  let oomCfg : SandboxConfig := { cfg with runtime := ← wrapper "docker-oom" "MOCK_DOCKER_OOM=1" }
  let stats ← Stats.new
  let (c, _) ← Client.start "c" { cmd with container := some { ct with config := oomCfg } } limits stats
  let r ← c.request "crash" []
  check "sandbox: an out-of-memory kill is reported"
    (match r with | .error e => has e "out of memory" | _ => false) (match r with | .error e => e | _ => "")
  check "sandbox: out-of-memory kills are counted" ((← stats.oomKills.get) == 1)
  let _ ← c.close
  -- the build time limit
  let slow : SandboxConfig := { cfg with runtime := ← wrapper "docker-slow" "MOCK_DOCKER_BUILD_SLEEP=5"
                                         buildTimeoutS := 1 }
  let start ← IO.monoMsNow
  let r ← (buildContainer slow m echo.dir false).toBaseIO
  let ms := (← IO.monoMsNow) - start
  check "sandbox: the build time limit" ((r matches .error _) && ms < 3000) s!"{ms} ms"
  -- the manifest of a registry entry carries the entry's name
  check "registry name: same name" (checkRegistryName (some "My.Engine") m matches .ok _)
  check "registry name: another name is refused" (checkRegistryName (some "other") m matches .error _)
  check "registry name: no check for --path" (checkRegistryName none m matches .ok _)
  sh s!"rm -rf {state.toString.quote} {echo.dir.toString.quote}"

open Skat.League Site in
def testSite : TestM Unit := do
  let dir : System.FilePath := "tests/site/runs"
  let mut runs : Array Run := #[]
  for e in ← dir.readDir do
    match Lean.Json.parse (← IO.FS.readFile e.path) with
    | .ok j => runs := runs.push { file := e.fileName, json := j }
    | .error err => check s!"site fixture {e.fileName}" false err
  runs := runs.push { file := "../evil.json", json := runs[0]!.json }
  let files := generate "https://github.com/chrisflav/skat" runs "<p>METHODS</p>"
  let file (p : String) : String := ((files.find? (·.1 == p)).map (·.2)).getD ""
  let index := file "index.html"
  let all := String.join (files.toList.map (·.2))
  check "site: pages" (["index.html", "runs.html", "methods.html", "style.css", "sort.js",
    "data/runs.json", "submissions/house.html", "submissions/evil.html",
    "submissions/random-python.html"].all fun p => files.any (·.1 == p))
  check "site: only safe file names" (files.all fun (p, _) => !has p ".." && !p.startsWith "/")
  check "site: runs in date order, invalid names skipped"
    (file "data/runs.json" == "[\"2026-12-01-3b4553b.json\",\"2026-12-19-ea95d0b.json\"]\n")
  check "site: methods" (has (file "methods.html") "<p>METHODS</p>")
  check "site: leagues" (["id=\"open\"", "id=\"play\"", "id=\"bidding\"", "id=\"full\""].all (has index))
  check "site: the latest run" (has index "2026-12-19T21:15:09Z" && !has index "2026-12-01T10:00:00Z")
  check "site: strength with standard error" (has index "-22.11</span> ± 0")
  let play := ((index.splitOn "id=\"play\"")[1]?).getD ""
  check "site: the strongest first"
    (((play.splitOn "house.html").headD "").length < ((play.splitOn "random-python.html").headD "").length)
  check "site: escapes untrusted strings" (!has all "<script>alert" && !has all "<img src=x"
    && has index "&lt;script&gt;alert(1)&lt;/script&gt;" && has index "&quot;&gt;&lt;img src=x")
  check "site: no javascript links" (!has all "javascript:")
  check "site: links remote submissions at their commit"
    (has index "https://github.com/jane/evil-engine/tree/0123456789abcdef0123456789abcdef01234567")
  check "site: links in-repo submissions at the run's commit"
    (has index "https://github.com/chrisflav/skat/tree/ea95d0b1a01c1b4c013611e239ba571bf9f16a44/examples/house")
  check "site: a failed submission" (has index "did not run: build:")
  let house := file "submissions/house.html"
  check "site: history of a submission" (has house "2026-12-01T10:00:00Z" && has house "2026-12-19T21:15:09Z"
    && has house "-1.5</span> ± 2.25")
  check "site: capabilities on the submission page" (has house "bidding, play" && has house "suit, grand, null")
  check "site: peak memory" (has index ">176<")
  check "site: code size" (has house "lines")
  check "site: model size" (has index ">12.3 MB<" && has index "data-v=\"12345678")
  check "site: assets on the submission page" (has house "12.3 MB (12345678 bytes) in 2 assets" &&
    has house "weights/joint.bin" && has house "abababababababababababababababababababababababababababababababab" &&
    has house "href=\"https://github.com/chrisflav/skat/releases/download/weights-v1/joint.bin\"")
  check "site: asset paths and URLs are escaped" (has house "weights/&lt;b&gt;x.bin" &&
    !has house "href=\"https://evil.example" && has house "<code>https://evil.example/&lt;i&gt;x.bin</code>")
  check "site: no assets" (has (file "submissions/random-python.html") "<dd>no assets</dd>")
  check "site: size text" (sizeText 999 == "999 B" && sizeText 1500 == "1.5 kB" &&
    sizeText 12345678 == "12.3 MB" && sizeText 200000000 == "200 MB" && sizeText 1000000 == "1 MB")
  check "site: league pages without tournaments" (has (file "leagues/play.html") "No tournament yet")
  -- tournaments: ratings, by game type, head to head, history
  let tdir : System.FilePath := "tests/site/tournaments"
  let mut truns := runs.pop
  for e in ← tdir.readDir do
    match Lean.Json.parse (← IO.FS.readFile e.path) with
    | .ok j => truns := truns.push { file := e.fileName, json := j }
    | .error err => check s!"site fixture {e.fileName}" false err
  -- an untrusted name in the ratings and pairs of the tournaments (readDir has no fixed order)
  let evil := "<script>alert(2)</script>"
  let rename (j : Lean.Json) : Lean.Json :=
    Lean.Json.parse ((j.compress.replace "\"random-python\"" s!"\"{evil}\"")) |>.toOption |>.getD j
  truns := truns.map fun r => { r with json := rename r.json }
  let tfiles := generate "https://github.com/chrisflav/skat" truns "<p>METHODS</p>"
  let tfile (p : String) : String := ((tfiles.find? (·.1 == p)).map (·.2)).getD ""
  let tindex := tfile "index.html"
  let tplay := tfile "leagues/play.html"
  check "site: ratings on the overview" (has tindex "95% interval" && has tindex "leagues/play.html"
    && has tindex "id=\"play-house\"")
  check "site: league page" (has tplay "Ratings by game type" && has tplay "Head to head"
    && has tplay "id=\"history\"" && has tplay "<polyline" && has tplay "Against the house agent")
  -- the fixtures are older than the ranking: by rating, without a ranking section
  check "site: a tournament without a ranking" (!has tplay "id=\"ranking\"")
  let place (name : String) (rank : Nat) (score : Int) : Lean.Json := Lean.Json.mkObj [("name", Lean.Json.str name),
    ("rank", Lean.toJson rank), ("copeland", Lean.toJson score), ("undecided", Lean.toJson (1 : Nat)),
    ("nash", Lean.Json.mkObj [("score", Lean.toJson (-3.25 : Float)), ("weight", Lean.toJson (0.5 : Float))])]
  let rankedLg := (League.Site.tournamentLeague (truns.back!).json "play")
    |>.setObjVal! "ranking" (Lean.Json.arr #[place evil 1 2, place "house agent" 2 0, place "house" 3 (-2)])
    |>.setObjVal! "equal_margin" (Lean.toJson (1.0 : Float))
  let rankedHtml := League.Site.rankingBlurb "" rankedLg ++ League.Site.rankingTable "" rankedLg
  check "site: ranking" (has rankedHtml "Copeland" && has rankedHtml "-3.25" && !has rankedHtml evil)
  check "site: ratings in the order of the ranking" ((League.Site.rankedOf rankedLg).map
    (fun r => League.Site.str (League.Site.get r ["name"])) == #[evil, "house agent", "house"])
  check "site: intervals drawn" (has tplay "class=\"forest\"" && has tplay "class=\"ci\"")
  check "site: the history of every tournament" (has tplay "2026-12-13T03:17:00Z" && has tplay "2026-12-20T03:17:00Z")
  check "site: tournaments escape untrusted names" (!has (String.join (tfiles.toList.map (·.2))) "<script>alert(2)"
    && has tplay "&lt;script&gt;alert(2)&lt;/script&gt;")
  check "site: runs of both kinds" (has (tfile "runs.html") ">tournament<" && has (tfile "runs.html") ">run<")
  check "site: ratings on the submission page" (has (tfile "submissions/house.html") "Play league: rating")
  check "site: model size with the ratings" (has tplay "Model size" && has tplay ">4.5 MB<"
    && has tindex ">4.5 MB<")
  check "site: assets of a tournament on the submission page"
    (has (tfile "submissions/house.html") "model/tables.bin"
      && has (tfile "submissions/house.html") "cdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcd")

section Ratings
open Skat.League Skat.League.Rating Skat.League.Tournament

def near (x y : Float) (eps : Float := 1e-6) : Bool := (x - y).abs < eps

def testRatings : TestM Unit := do
  let x := (solve #[#[2.0, 1.0], #[1.0, 3.0]] #[3.0, 5.0]).getD #[]
  check "rating: solve" (x.size == 2 && near x[0]! 0.8 && near x[1]! 1.4)
  check "rating: singular" (solve #[#[1.0, 2.0], #[2.0, 4.0]] #[1.0, 2.0]).isNone
  -- consistent pair means are recovered exactly
  let r := fit 3 #[{ i := 1, j := 0, n := 10, mean := 5.0 }, { i := 2, j := 0, n := 10, mean := -3.0 },
    { i := 2, j := 1, n := 10, mean := -8.0 }]
  check "rating: exact fit" (r.size == 3 && near (r[0]!.getD 1) 0 && near (r[1]!.getD 0) 5 && near (r[2]!.getD 0) (-3))
  -- inconsistent means: least squares, weighted by deals
  let r := fit 3 #[{ i := 1, j := 0, n := 1, mean := 3.0 }, { i := 2, j := 0, n := 1, mean := 0.0 },
    { i := 2, j := 1, n := 1, mean := 0.0 }]
  check "rating: least squares" (near (r[1]!.getD 0) 2 && near (r[2]!.getD 0) 1) s!"{repr r}"
  let r := fit 3 #[{ i := 1, j := 0, n := 4, mean := 2.5 }]
  check "rating: unconnected participants have none" (near (r[1]!.getD 0) 2.5 && r[2]!.isNone)
  -- with the house agent as the only opponent the rating is the mean difference
  let ds := #[3.0, -1.0, 4.0, 1.0, -5.0, 9.0, 2.0, 6.0]
  let st : Stratum := { deals := 8, pairs := #[(1, 0, ds)] }
  let rated := rate 2 #[st] 500 7
  let some a := rated[1]! | check "rating: rated" false
  check "rating: mean against the reference" (near a.rating (mean ds))
  check "rating: interval around the rating" (a.lo ≤ a.rating && a.rating ≤ a.hi && a.lo < a.hi)
  check "rating: bootstrap s.e. near the analytic one" ((a.stderr - stdError ds).abs < 0.3 * stdError ds)
    s!"{a.stderr} vs {stdError ds}"
  check "rating: bootstrap is seeded" ((repr (rate 2 #[st] 500 7)).pretty == (repr rated).pretty)
  check "rating: another seed, another bootstrap" ((repr (rate 2 #[st] 500 8)).pretty != (repr rated).pretty)
  let flat := rate 2 #[{ deals := 3, pairs := #[(1, 0, #[2.0, 2.0, 2.0])] }] 100 1
  check "rating: no spread, no uncertainty" (flat[1]!.any fun r => near r.stderr 0 && near r.lo 2 && near r.hi 2)
  check "rating: quantile" (quantile #[1.0, 2.0, 3.0, 4.0] 0.5 == 2.0 && quantile #[1.0, 2.0, 3.0, 4.0] 0.975 == 4.0)
  check "deals for a target s.e." (dealsFor 30.0 2.0 10 1000 == 225 && dealsFor 30.0 0.5 10 1000 == 1000
    && dealsFor 3.0 2.0 10 1000 == 10 && dealsFor 0.0 2.0 10 1000 == 10)
  check "typical gap" (near (typicalGap #[0.0, 10.0, 4.0, 5.0]) 4.0 && near (typicalGap #[1.0]) 0.0)
  -- the bigger the spread, the more deals
  let prev (sd gap : Float) : Lean.Json := Lean.Json.mkObj [("kind", "tournament"),
    ("tournament", Lean.Json.mkObj [("leagues", Lean.Json.mkObj [("full", Lean.Json.mkObj [
      ("pairs", Lean.Json.arr #[Lean.Json.mkObj [("deals", Lean.toJson (100 : Nat)), ("sd", Lean.toJson sd)]]),
      ("ratings", Lean.Json.arr #[Lean.Json.mkObj [("rating", Lean.toJson (0.0 : Float))],
        Lean.Json.mkObj [("rating", Lean.toJson gap)]]), ("deal_seconds", Lean.toJson (10.0 : Float))])])])]
  let dealsIn (p : Lean.Json) : Nat := natOf (Tournament.get p ["deals", "full"])
  let p := plan {} #["full"] #["suit"] 2 (prev 40.0 20.0)
  check "plan: deals from the spread and the gap" (dealsIn p == 64) p.compress
  check "plan: at least min-deals" (dealsIn (plan {} #["full"] #[] 2 (prev 4.0 20.0)) == 30)
  check "plan: without history the default" (dealsIn (plan {} #["full"] #[] 2 .null) == 100)
  check "plan: a fixed target" (dealsIn (plan { targetSe := some 4.0 } #["full"] #[] 2 (prev 40.0 20.0)) == 100)
  let big := plan { maxShards := 2 } #["full"] #[] 40 (prev 40.0 20.0)
  check "plan: fewer deals to fit the shards" (natOf (Tournament.get big ["shards"]) == 2 &&
    dealsIn big < 64 && Tournament.get big ["capped"] == .bool true) big.compress
  let shardsOf (p : Lean.Json) : Nat := natOf (Tournament.get p ["shards"])
  let quick := plan {} #["full"] #[] 10 (prev 40.0 20.0)
  let slow := plan { buildSeconds := 1200.0 } #["full"] #[] 10 (prev 40.0 20.0)
  let slowPrev := (prev 40.0 20.0).setObjVal! "submissions"
    (Lean.Json.arr #[Lean.Json.mkObj [("build_seconds", Lean.toJson (1200 : Nat))]])
  check "plan: the builds take their part of a shard" (shardsOf quick == 1 && shardsOf slow == 3 &&
    shardsOf (plan {} #["full"] #[] 10 slowPrev) == 3) s!"{quick.compress} {slow.compress}"
  -- histograms of answer times add up across shards
  let xs := #[120000, 250000, 250000, 3000000, 90000000]
  let h := Histogram.ofTimes xs
  let h2 := (Histogram.ofTimes (xs.extract 0 2)).merge (Histogram.ofTimes (xs.extract 2 5))
  check "histogram: merge" (h.json.compress == (Histogram.ofJson h2.json).json.compress)
  check "histogram: median within 6%" ((h.quantile 0.5 - 0.25).abs < 0.015 && h.count == 5)
/-- A stratum whose pairs have the given means, with a spread of `± sd` around them. -/
def leadStratum (means : Array (Nat × Nat × Float)) (sd : Float := 0.0) (deals : Nat := 20) : Stratum :=
  { deals, pairs := means.map fun (i, j, x) =>
      (i, j, (Array.range deals).map fun k => if k % 2 == 0 then x + sd else x - sd) }

/-- Is `p` an equilibrium of the symmetric game `a`? Nobody has a lead against it. -/
def isEquilibrium (a : Array (Array Float)) (p : Array Float) (eps : Float) : Bool :=
  near (p.foldl (· + ·) 0.0) 1.0 && p.all (· ≥ 0.0) && (Ranking.against a p).all (· ≤ eps)

def testRanking : TestM Unit := do
  let nears (xs ys : Array Float) (eps : Float := 1e-4) : Bool :=
    xs.size == ys.size && (xs.zip ys).all fun (x, y) => near x y eps
  -- the example of issue 13: aggressive, solid, house, weak (here with the house agent first)
  let st := leadStratum #[(1, 0, 6), (2, 0, 4), (2, 1, 1), (3, 0, -4), (3, 1, -12), (3, 2, -7)]
  let r := Ranking.rank 4 #[st] 100 7
  let row (k : Nat) : Ranking.Place := (r.places.find? (·.who == k)).getD default
  check "ranking: issue 13, order" (r.places.map (·.who) == #[2, 1, 0, 3]) s!"{repr r.places}"
  check "ranking: issue 13, Copeland" ((List.range 4).map (fun k => (row k).copeland) == [-1, 1, 3, -3])
  check "ranking: issue 13, Nash" (nears ((Array.range 4).map fun k => (row k).nash.rating) #[-4, -1, 0, -7])
  check "ranking: issue 13, the rating puts the aggressive one first"
    (let f := fit 4 (pairMeans #[st]); (f[1]!.getD 0) > (f[2]!.getD 0))
  -- outcomes from the intervals
  check "ranking: outcomes" ([(0.1, 0.5), (-3.0, -0.1), (-0.9, 1.0), (-0.9, 1.1), (0.0, 5.0)].map
    (fun (lo, hi) => Ranking.Outcome.ofInterval lo hi) == [.win, .loss, .equal, .undecided, .undecided])
  let one (x sd : Float) (deals boot : Nat) : Ranking.Outcome :=
    ((Ranking.rank 2 #[leadStratum #[(1, 0, x)] sd deals] boot 1).leads[0]!).outcome
  check "ranking: a noisy lead is undecided" (one 1 20 20 200 == .undecided && one 5 1 20 200 == .win)
  check "ranking: copies are equal" (one 0 0 20 200 == .equal)
  check "ranking: a single deal or no bootstrap decides nothing"
    (one 5 0 1 200 == .undecided && one 5 0 20 0 == .undecided)
  let two := Ranking.rank 2 #[leadStratum #[(1, 0, 2)], leadStratum #[(1, 0, 4)] 0 1] 50 1
  check "ranking: nor a single deal in one game type" (two.leads[0]!.outcome == .undecided)
  -- ties: 1 and 2 have the same score, 2 is rated higher, but 1 beats it
  let lead (i j : Nat) (o : Ranking.Outcome) : Ranking.Lead := { i, j, diff := default, outcome := o }
  let ls := #[lead 1 0 .undecided, lead 2 0 .win, lead 2 1 .loss, lead 3 0 .undecided, lead 3 1 .undecided, lead 3 2 .win]
  let ratings := #[0.0, 1.0, 9.0, 0.5]
  let scores := (Array.range 4).map (Ranking.copeland ls (Array.range 4))
  check "ranking: tied scores" (scores == #[-1, 1, -1, 1]) s!"{scores}"
  let ord := Ranking.order ls (ratings[·]!) 4 (Array.range 4)
  check "ranking: head to head before the rating" (ord == #[1, 3, 2, 0]) s!"{ord}"
  let cyc := #[lead 1 0 .win, lead 2 1 .win, lead 2 0 .loss]
  check "ranking: a cycle goes by the rating" (Ranking.order cyc (ratings[·]!) 3 (Array.range 3) == #[2, 1, 0])
  -- a tied group that splits, with a part that is still tied: 0, 1 and 2, 3 within {0, 1, 2, 3}
  let nested := #[lead 0 2 .win, lead 1 3 .win, lead 1 0 .win, lead 3 2 .win, lead 4 0 .loss, lead 4 1 .win,
    lead 4 2 .loss, lead 4 3 .loss]
  let full := Ranking.order nested (fun k => -k.toFloat) 5 (Array.range 5)
  check "ranking: the order has everyone once" (full.qsort (· < ·) == Array.range 5) s!"{full}"
  -- Nash averaging
  let rps := #[#[0.0, 1.0, -1.0], #[-1.0, 0.0, 1.0], #[1.0, -1.0, 0.0]]
  check "nash: rock paper scissors" (nears (Ranking.nash rps) #[1/3, 1/3, 1/3])
  let skewed := #[#[0.0, 1.0, -2.0], #[-1.0, 0.0, 3.0], #[2.0, -3.0, 0.0]]
  check "nash: unequal cycle" (nears (Ranking.nash skewed) #[3/6, 2/6, 1/6]) s!"{Ranking.nash skewed}"
  let copy := #[#[0.0, 0.0, 1.0, -1.0], #[0.0, 0.0, 1.0, -1.0], #[-1.0, -1.0, 0.0, 1.0], #[1.0, 1.0, -1.0, 0.0]]
  check "nash: copies share the weight" (nears (Ranking.nash copy) #[1/6, 1/6, 1/3, 1/3]) s!"{Ranking.nash copy}"
  check "nash: all equal" (nears (Ranking.nash #[#[0.0, 0.0], #[0.0, 0.0]]) #[1/2, 1/2])
  -- 0 and 1 are even; 1 loses to 2, which 0 beats: many equilibria without 2, with p₁ at most p₀
  let slack := #[#[0.0, 0.0, 2.0], #[0.0, 0.0, -1.0], #[-2.0, 1.0, 0.0]]
  check "nash: maximum entropy among several equilibria" (nears (Ranking.nash slack) #[1/2, 1/2, 0] 1e-3)
    s!"{Ranking.nash slack}"
  let mut g := Rng.ofSeed 13
  let mut bad := #[]
  for t in [0:200] do
    let n := 2 + t % 7
    let mut a := Array.replicate n (Array.replicate n 0.0)
    for i in [0:n] do
      for j in [0:i] do
        let (x, g') := g.below 4001
        g := g'
        let x := (x.toFloat - 2000.0) / 100.0
        a := (a.modify i (·.set! j x)).modify j (·.set! i (-x))
    if !isEquilibrium a (Ranking.nash a) 1e-3 then bad := bad.push t
  check "nash: equilibria of random games" bad.isEmpty s!"{bad}"
  -- participants that did not meet: no result, and the difference of the ratings in the game
  let apart := Ranking.rank 3 #[leadStratum #[(1, 0, 3)], leadStratum #[(2, 0, -2)]] 50 1
  let last := (apart.places.find? (·.who == 2)).getD default
  check "ranking: a pair that did not meet" (last.copeland == -1 && last.wins + last.losses + last.equal +
    last.undecided == 1 && near last.nash.rating (-5) 1e-4) s!"{repr apart.places}"
  let noisy := leadStratum #[(1, 0, 1), (2, 0, 1), (2, 1, 1)] 5
  check "ranking: seeded" ((repr (Ranking.rank 3 #[noisy] 50 3)).pretty == (repr (Ranking.rank 3 #[noisy] 50 3)).pretty)
  check "ranking: intervals of the Nash averages" ((Ranking.rank 3 #[noisy] 200 3).places.any fun p => p.nash.lo < p.nash.hi)

end Ratings

section CrossPlay
open Skat.League Skat.League.CrossPlay

/-- Games of every lineup of `n` participants on `deals` deals whose margins follow the points
model exactly: declarer `dec x`, defenders `def y + def z`, deal `7 d - 3`. -/
def modelGames (n deals : Nat) (dec dfn : Array Int) : Array GameOut := Id.run do
  let mut out := #[]
  for d in [0:deals] do
    for lu in lineups ((List.range n).toArray) do
      let decl := d % 3
      let g0 : GameOut := { stratum := "suit", deal := d, seats := lu, declarer := decl, points := #[0, 0, 0] }
      let (y, z) := g0.defenders
      let m := (7 * d : Int) - 3 + dec[g0.decl]! - dfn[y]! - dfn[z]!
      out := out.push { g0 with points := (#[0, 0, 0] : Array Int).set! decl m }
  return out

/-- Cells of every lineup class with `big` games each and the expected share of wins under the
win model: deal effect `0.3 d - 0.5`. -/
def modelCells (n deals : Nat) (dec dfn self : Array Float) (big : Float := 1.0e6) : Array (Array Cell) :=
  (List.range deals).toArray.map fun d => Id.run do
    let mut cs := #[]
    for x in [0:n] do
      for y in [0:n] do
        for z in [y:n] do
          let eta := 0.3 * d.toFloat - 0.5 + dec[x]! - dfn[y]! - dfn[z]! - (if y == z then self[y]! else 0.0)
          cs := cs.push { x, y, z, games := big, wins := (big * sigmoid eta).round }
    return cs

def testCrossPlay : TestM Unit := do
  let lus := lineups #[0, 1, 2]
  check "crossplay: every lineup" (lus.size == 27 && lus.contains #[0, 0, 0] && lus.contains #[2, 1, 0]
    && lus.toList.eraseDups.length == 27)
  let near2 (xs : Array Float) (ys : Array Float) (eps : Float) : Bool :=
    xs.size == ys.size && (xs.zip ys).all fun (x, y) => (x - y).abs < eps
  let got (r : Result) (f : Components → Option Rating.Rated) : Array Float :=
    r.components.map fun c => ((f c).map (·.rating)).getD 1000.0
  -- points model: recovered exactly, no self-partner term
  let dec : Array Int := #[0, 10, -5, 3]
  let dfn : Array Int := #[0, 4, -2, 6]
  let gs := modelGames 4 5 dec dfn
  let normals := #[(List.range 5).toArray.map fun d => dealNormal 4 (gs.filter (·.deal == d))]
  match ratePoints 4 normals 50 1 with
  | none => check "crossplay: points model fitted" false
  | some r =>
    check "crossplay: points declarer" (near2 (got r (·.dec)) (dec.map Float.ofInt) 1e-6) s!"{got r (·.dec)}"
    check "crossplay: points defender" (near2 (got r (·.dfn)) (dfn.map Float.ofInt) 1e-6) s!"{got r (·.dfn)}"
    check "crossplay: points overall" (near2 (got r (·.overall)) #[0.0, 6.0, -3.0, 5.0] 1e-6)
    check "crossplay: points model has no self-partner term" (r.components.all (·.self.isNone))
    check "crossplay: points, no residuals" (r.residualSd < 1e-6 && r.games == 5 * 64) s!"{r.residualSd}"
    check "crossplay: exact data, no uncertainty" (r.components.all fun c => c.dec.any (·.stderr < 1e-6))
  -- win model: the maximum likelihood of expected counts is the truth, the house agent's bonus too
  let wdec := #[0.0, 0.8, -0.5, 0.2]
  let wdfn := #[0.0, 0.3, -0.6, 0.4]
  let wself := #[0.2, -0.1, 0.5, 0.0]
  let cells := modelCells 4 6 wdec wdfn wself
  match rateWin 4 #[cells] 20 1 with
  | none => check "crossplay: win model fitted" false
  | some r =>
    check "crossplay: win declarer" (near2 (got r (·.dec)) wdec 0.01) s!"{got r (·.dec)}"
    check "crossplay: win defender" (near2 (got r (·.dfn)) wdfn 0.01) s!"{got r (·.dfn)}"
    check "crossplay: win self-partner bonuses" (near2 (got r (·.self)) wself 0.01 && !r.houseSelfFixed)
      s!"{got r (·.self)}"
    check "crossplay: win informative deals" (r.informativeDeals == 6)
  -- a deal the declarer always wins tells nothing
  let sure : Array Cell := cells[0]!.map fun c => { c with wins := c.games }
  let all := cells.push sure
  let a := fitWin 4 cells (cells.map fun _ => 1.0) (winFixed 4 false)
  let b := fitWin 4 all (all.map fun _ => 1.0) (winFixed 4 false)
  let flat (c : Option Coefs) : Array Float := (c.getD #[]).map (·.getD 0.0)
  check "crossplay: uninformative deals are left out" (a.isSome && near2 (flat a) (flat b) 1e-9)
  -- two participants: the house agent's bonus cannot be told from the deals and is fixed at 0
  match rateWin 2 #[modelCells 2 4 #[0.0, 0.5] #[0.0, 0.2] #[0.0, 0.3]] 10 1 with
  | none => check "crossplay: two participants fitted" false
  | some r => check "crossplay: two participants fix the house agent's bonus" (r.houseSelfFixed &&
      (r.components[1]!.self.any fun x => (x.rating - 0.3).abs < 0.01))
  let gs2 := modelGames 2 4 #[0, 5] #[0, 2]
  -- the pair match within a deal: one alone against two copies of the other, in all seats
  let deal0 := gs2.filter (·.deal == 0)
  let manual : Float := Id.run do
    let mut p1 : Int := 0
    let mut p0 : Int := 0
    for g in deal0 do
      if g.seats.contains 0 && g.seats.contains 1 then
        for (s, x) in g.seats.zip g.points do
          if s == 1 then p1 := p1 + x else p0 := p0 + x
    return (Float.ofInt p1 - Float.ofInt p0) / 9.0
  check "crossplay: pair difference as in the tournament" ((pairDiff deal0 1 0).any (near · manual))
    s!"{pairDiff deal0 1 0} vs {manual}"
  check "crossplay: pair difference needs all six games" (pairDiff (deal0.extract 0 5) 1 0).isNone
  -- a real run: three built-in agents on one deal, every lineup, reproducible
  let ps : Array Tournament.Participant :=
    #[{ name := Tournament.houseName, hello := none }, { name := "first", hello := none },
      { name := "random", hello := none }]
  let factory (k : Nat) : IO AgentFactory := pure <|
    if k == 0 then AI.houseAgent else if k == 1 then AI.simpleAgent "first" .firstLegal else AI.simpleAgent "random" .random
  let s : Settings := { games := #["suit"], deals := 1, seed := 3, boot := 50, records := true }
  let (plans, games) ← run s ps factory 1
  let (_, again) ← run s ps factory 1
  check "crossplay: n³ games per deal" (games.size == 27 && plans.size == 1 && plans[0]!.members == #[0, 1, 2]
    && plannedGames plans 1 == 27)
  check "crossplay: one declarer seat per deal" ((games.map (·.declarer)).toList.eraseDups.length == 1)
  check "crossplay: games are reproducible" (games == again)
  let res := report s (ps.map (·.name)) plans games
  let rowsOf (res : Lean.Json) (m : String) (path : List String := ["ratings"]) :=
    Tournament.arrOf (Tournament.get res (path ++ [m, "ratings"]))
  let winErr := Tournament.get res ["ratings", "win", "error"]
  check "crossplay: report has both models" ((rowsOf res "points").size == 3 &&
    ((rowsOf res "win").size == 3 || winErr != .null) &&
    (Tournament.arrOf (Tournament.get res ["game_records"])).size == 27) (res.compress.take 300).toString
  check "crossplay: game records only on request"
    (Tournament.get (report { s with records := false } (ps.map (·.name)) plans games) ["game_records"] == .null)
  -- random wins and losses: suit with three participants, null without the third
  let mut g := Rng.ofSeed 11
  let mut coin : Array GameOut := #[]
  for (st, ms) in [("suit", #[0, 1, 2]), ("null", #[0, 1])] do
    for d in [0:30] do
      for lu in lineups ms do
        let (k, g') := g.below 2
        g := g'
        let pts : Array Int := if k == 0 then #[0, 0, 0] else #[40, 40, 40]
        coin := coin.push { stratum := st, deal := d, seats := lu, declarer := d % 3
                            points := pts.set! (d % 3) (if k == 0 then 72 else -122) }
  let plans2 : Array Plan := #[{ name := "suit", pattern := default, members := #[0, 1, 2] },
    { name := "null", pattern := default, members := #[0, 1] }]
  let res2 := report { s with deals := 30, games := #["suit", "null"] } (ps.map (·.name)) plans2 coin
  check "crossplay: both models fitted" ((rowsOf res2 "win").size == 3 && (rowsOf res2 "points").size == 3)
    (res2.compress.take 300).toString
  check "crossplay: self-partner bonus and pair rating only with the win model"
    ((rowsOf res2 "win").all (fun r => Tournament.get r ["self_partner"] != .null && Tournament.get r ["pair"] != .null) &&
     (rowsOf res2 "points").all (fun r => Tournament.get r ["self_partner"] == .null && Tournament.get r ["pair"] == .null))
  -- by game type: only the participants of that game type, with their games of it
  let gamesOf (rows : Array Lean.Json) : List (String × Nat) :=
    (rows.map fun r => (Tournament.strOf (Tournament.get r ["name"]), Tournament.natOf (Tournament.get r ["games"]))).toList
  let nullRows := rowsOf res2 "points" ["by_game", "null"]
  check "crossplay: a game type lists only its participants, with its games"
    (gamesOf nullRows == [(Tournament.houseName, 7 * 30), ("first", 7 * 30)] &&
     Tournament.natOf (Tournament.get res2 ["by_game", "null", "games"]) == 8 * 30) (toString (gamesOf nullRows))
  check "crossplay: pooled games per participant"
    (gamesOf (rowsOf res2 "points") == [(Tournament.houseName, (19 + 7) * 30), ("first", (19 + 7) * 30),
      ("random", 19 * 30)]) (toString (gamesOf (rowsOf res2 "points")))
  -- game types: only participants that support all of the pattern, whatever their order
  let hello (name : String) (pats : Array String) : Hello :=
    { protocol := 1, name, capabilities := #["play"], games := pats, patterns := pats.filterMap Protocol.patternOf? }
  let part (name : String) (pats : Array String) : Tournament.Participant := { name, hello := some (hello name pats) }
  let house : Tournament.Participant := { name := Tournament.houseName, hello := none }
  let subs := #[part "full" #["suit"], part "clubs" #["clubs"], part "plain" #["suit-plain"], part "null" #["null"]]
  let membersOf (ps : Array Tournament.Participant) (g : String) : List String × List String :=
    match (strata #[g] ps)[0]? with
    | some p => ((p.members.map (ps[·]!.name)).qsort (· < ·) |>.toList, (p.leftOut.map (ps[·]!.name)).toList)
    | none => ([], [])
  let fwd := #[house] ++ subs
  let bwd := #[house] ++ subs.reverse
  check "crossplay: participants of a game type support all of its pattern"
    (membersOf fwd "suit" == (["full", Tournament.houseName, "plain"], ["clubs"])) (toString (membersOf fwd "suit"))
  check "crossplay: participants do not depend on their order"
    (membersOf fwd "suit" == membersOf bwd "suit" && membersOf fwd "clubs" == membersOf bwd "clubs" &&
     (membersOf fwd "clubs").1.length == 4) s!"{membersOf bwd "suit"} {membersOf fwd "clubs"}"
  check "crossplay: a game type nobody else plays is left out" ((strata #["grand"] fwd).isEmpty)
  check "crossplay: unknown game names" (unknownGames #["suit", "bogus", "null-hand"] == #["bogus"])
end CrossPlay

section Shards
open Skat.League Skat.League.Tournament
open Lean (Json)

/-- A submission of the fake tournament, as a shard reports it. -/
def fakeSub (name : String) (caps games : Array String) (k : Nat := 0) : Json :=
  Json.mkObj [("name", Json.str name), ("capabilities", Lean.toJson caps), ("games", Lean.toJson games),
    ("peak_memory_kb", Lean.toJson (1000 : Nat)), ("oom_kills", Lean.toJson (0 : Nat)),
    ("failures", Lean.toJson (if k == 0 then 1 else 0)),
    ("leagues", Json.mkObj (matchLeagues.toList.map fun l =>
      (l, ({ invalid := if k == 0 then 1 else 0 } : LeagueCounters).json)))]

def fakeSettings : Settings :=
  { leagues := #["open", "play", "full"], games := #["suit", "null"]
    deals := #[("play", 7), ("full", 5)], seed := 3, chunk := 3, boot := 200 }

/--
Shard `k` of `n` of a fake tournament: made-up but deterministic points per deal; the
counters of the submissions are all in shard 0.
-/
def fakeShard (k n : Nat) (subs : Array Json) : Json :=
  let subs := subs.map fun s => if k == 0 then s else
    s.setObjVal! "failures" (Lean.toJson (0 : Nat)) |>.setObjVal! "leagues"
      (Json.mkObj (matchLeagues.toList.map fun l => (l, ({} : LeagueCounters).json)))
  -- the jobs of the submissions that started in this shard
  let hellos := (subs.filter (Tournament.get · ["error"] == .null)).filterMap fun s =>
    (helloOf s).map (strOf (Tournament.get s ["name"]), ·)
  let js := shardJobs (jobs fakeSettings hellos) k n
  let outs := js.map fun j =>
    let deals := (List.range (j.hi - j.lo)).toArray.map fun d =>
      let i := j.lo + d
      let h := (fnv s!"{j.key}/{i}").toNat
      ({ i, aPoints := Int.ofNat (h % 400) - 150, bPoints := Int.ofNat (h / 400 % 300) - 100
         aSeats := 9, bSeats := 9, passed := h % 2
         aDeclared := #[("suit", 1, h % 2, 24)]
         games := (Array.range 6).map fun k => if h % 2 == 1 && k == 0 then { deal := i, seatsA := #[true, false, false] } else
           { deal := i, seatsA := (Array.range 3).map fun s => (s == k % 3) == (k < 3), declarer := some (h % 3)
             bid := 18 + k, contract := "clubs-hand", won := k % 2 == 0, overbid := k == 5, cardPoints := 60 + k
             points := #[Int.ofNat k - 3, 40, 0] } } : DealOut)
    ({ job := j, deals, openResult := Json.mkObj [("summary", Json.mkObj [("correct", Lean.toJson (3 : Nat))])]
       seconds := 1.5 } : JobOut)
  Json.mkObj [("kind", Json.str "tournament-shard"), ("shard", Lean.toJson k), ("shards", Lean.toJson n),
    ("protocol", Lean.toJson (1 : Nat)), ("lean", Json.str "v"), ("date", Json.str s!"2026-12-20T00:0{k}:00Z"),
    ("commit", Json.str "abc"), ("config", Json.mkObj fakeSettings.json), ("submissions", Json.arr subs),
    ("jobs", Json.arr (outs.map (·.json)))]

def testShards : TestM Unit := do
  let subs := #[fakeSub "alpha" #["solve", "bidding", "play"] #["suit", "grand", "null"],
    fakeSub "beta" #["play"] #["suit"], fakeSub "gamma" #["bidding", "play"] #["null", "suit"]]
  let all := jobs fakeSettings (subs.filterMap fun s => (helloOf s).map (strOf (Tournament.get s ["name"]), ·))
  -- open: alpha; play: 4 participants, suit 6 pairs, null 3 pairs (beta plays suit only), 3 jobs
  -- each; full: house, alpha, gamma: 3 pairs, 2 jobs each
  check "tournament: jobs" (all.size == 1 + (6 + 3) * 3 + 3 * 2) s!"{all.size}"
  check "tournament: shards split the jobs" ((shardJobs all 0 4).size + (shardJobs all 1 4).size +
    (shardJobs all 2 4).size + (shardJobs all 3 4).size == all.size)
  check "tournament: the deals depend on the seed, league, game type and index only"
    (dealSeed 3 "play" "suit" 5 == dealSeed 3 "play" "suit" 5 && dealSeed 3 "play" "suit" 5 != dealSeed 3 "play" "suit" 6
     && dealSeed 3 "play" "suit" 5 != dealSeed 4 "play" "suit" 5 && dealSeed 3 "play" "suit" 5 < 2 ^ 28)
  let one := merge #[fakeShard 0 1 subs]
  let three := merge #[fakeShard 2 3 subs, fakeShard 0 3 subs, fakeShard 1 3 subs]
  let strip (r : Except String Json) : String := match r with
    | .ok j => (j.setObjVal! "config" .null |>.setObjVal! "date" .null).compress
    | .error e => s!"error {e}"
  check "tournament: merging is independent of the shards" (strip one == strip three) (strip three)
  check "tournament: and of their order"
    (strip three == strip (merge #[fakeShard 1 3 subs, fakeShard 2 3 subs, fakeShard 0 3 subs]))
  check "tournament: a missing shard" (match merge #[fakeShard 0 3 subs, fakeShard 1 3 subs] with
    | .error _ => true | .ok _ => false)
  check "tournament: a shard twice" (match merge #[fakeShard 0 2 subs, fakeShard 0 2 subs] with
    | .error _ => true | .ok _ => false)
  let dropped := (fakeShard 0 1 subs).setObjVal! "jobs"
    (Json.arr ((arrOf (Tournament.get (fakeShard 0 1 subs) ["jobs"])).extract 1 1000))
  check "tournament: a missing job" (match merge #[dropped] with | .error _ => true | .ok _ => false)
  let .ok res := one | check "tournament: merge" false (strip one)
  let play := Tournament.get res ["tournament", "leagues", "play"]
  check "tournament: participants" (Tournament.get play ["participants"] ==
    Lean.toJson #["house agent", "alpha", "beta", "gamma"])
  check "tournament: ratings of everyone" ((arrOf (Tournament.get play ["ratings"])).size == 4)
  check "tournament: ratings per game type" ((arrOf (Tournament.get play ["by_game", "null"])).size == 3)
  check "tournament: every pair" ((arrOf (Tournament.get play ["pairs"])).size == 6)
  let ranking := arrOf (Tournament.get play ["ranking"])
  check "tournament: ranking of everyone" (ranking.map (natOf <| Tournament.get · ["rank"]) == #[1, 2, 3, 4])
  -- beta plays suit games only, gamma suit and null: everyone meets everyone
  check "tournament: every opponent counts once" (ranking.all fun r =>
    ["wins", "losses", "equal", "undecided"].foldl (fun acc k => acc + natOf (Tournament.get r [k])) 0 == 3)
  check "tournament: the outcome of every pair" ((arrOf (Tournament.get play ["pairs"])).all fun p =>
    ["win", "loss", "equal", "undecided"].contains (strOf (Tournament.get p ["outcome"])))
  -- the games: in the shards always, in the merged results on request
  check "tournament: no games without --game-records" (Tournament.get res ["game_records"] == .null)
  let withGames := merge #[fakeShard 1 2 subs, fakeShard 0 2 subs] (records := true)
  check "tournament: the games do not depend on the shards"
    (strip withGames == strip (merge #[fakeShard 0 1 subs] (records := true)))
  let games := arrOf (Tournament.get (withGames.toOption.getD .null) ["game_records"])
  let columns := arrOf (Tournament.get (withGames.toOption.getD .null) ["game_columns"])
  check "tournament: every game" (games.size == 6 * ((6 + 3) * 7 + 3 * 5) &&
    games.all fun g => (arrOf g).size == columns.size) s!"{games.size}"
  let rec1 : GameRecord := { deal := 4, seatsA := #[false, true, false], declarer := some 2, bid := 23, contract := "null"
                             won := true, overbid := true, cardPoints := 7, points := #[0, -5, 73] }
  let passed : GameRecord := { deal := 4, seatsA := #[true, false, true] }
  check "tournament: a game is read back" ([rec1, passed].all fun g => GameRecord.ofRow (Json.arr (g.row "a" "b")) == g)
  check "tournament: a passed deal has no declarer" ((passed.row "x" "y")[4]! == .null && (passed.row "x" "y")[7]! == .null
    && (passed.row "x" "y")[2]! == Json.str "y")
  let bare := (fakeShard 0 1 subs).setObjVal! "jobs" (Json.arr ((arrOf (Tournament.get (fakeShard 0 1 subs) ["jobs"])).map
    (·.setObjVal! "games" (Json.arr #[]))))
  check "tournament: shards without games" ((merge #[bare]).toOption.isSome && (merge #[bare] true).toOption.isNone)
  let alpha := (arrOf (Tournament.get res ["submissions"]))[0]!
  check "tournament: counters summed over the shards" (natOf (Tournament.get alpha ["failures"]) == 1 &&
    natOf (Tournament.get alpha ["leagues", "play", "invalid"]) == 1)
  check "tournament: the open league" (Tournament.get alpha ["leagues", "open", "summary", "correct"] == Lean.toJson (3 : Nat))
  check "tournament: against the house agent as in skat-league run"
    (natOf (Tournament.get alpha ["leagues", "play", "deals"]) == 14 &&
     natOf (Tournament.get alpha ["leagues", "full", "diff", "n"]) == 5 &&
     natOf (Tournament.get alpha ["leagues", "full", "by_game", "suit", "declared"]) == 5)
  -- a submission that failed in one shard is out of the tournament
  let broken := (fakeShard 1 3 subs).setObjVal! "submissions" (Json.arr (subs.modify 1 fun s =>
    s.setObjVal! "error" (Json.str "build failed")))
  let survivors := subs.filter fun s => Tournament.get s ["name"] != Json.str "beta"
  let mixed := merge #[fakeShard 0 3 survivors |>.setObjVal! "submissions" (Json.arr subs), broken,
    fakeShard 2 3 survivors |>.setObjVal! "submissions" (Json.arr subs)]
  check "tournament: a submission that failed in a shard" (match mixed with
    | .ok r => (arrOf (Tournament.get r ["tournament", "leagues", "play", "ratings"])).size == 3 &&
        Tournament.get ((arrOf (Tournament.get r ["submissions"]))[1]!) ["error"] == Json.str "build failed"
    | .error _ => false) (strip mixed)
  -- the first submission fails to start in one shard only: the others keep their jobs
  let failing (name : String) (xs : Array Json) : Array Json := xs.map fun s =>
    if Tournament.get s ["name"] == Json.str name then s.setObjVal! "error" (Json.str "no handshake") else s
  let flaky := merge #[fakeShard 0 2 subs, fakeShard 1 2 (failing "alpha" subs)]
  let flaky3 := merge #[fakeShard 0 3 subs, fakeShard 1 3 subs, fakeShard 2 3 (failing "alpha" subs)]
  let lost := merge #[fakeShard 0 1 (failing "alpha" subs)]
  let tour (r : Except String Json) : String := match r with
    | .ok j => (Tournament.get j ["tournament"]).compress
    | .error e => s!"error {e}"
  check "tournament: a submission that failed in one shard only" (match flaky with
    | .ok r => Tournament.get r ["tournament", "leagues", "play", "participants"] ==
          Lean.toJson #["house agent", "beta", "gamma"] &&
        Tournament.get ((arrOf (Tournament.get r ["submissions"]))[0]!) ["error"] == Json.str "no handshake"
    | .error _ => false) (strip flaky)
  check "tournament: an unhealthy submission, one shard or many"
    (tour lost == tour flaky && tour lost == tour flaky3) s!"{tour lost}\n{tour flaky}\n{tour flaky3}"
  -- a submission that announces other game types in another shard is out of the tournament
  let other := subs.map fun s =>
    if Tournament.get s ["name"] == Json.str "gamma" then s.setObjVal! "games" (Lean.toJson #["suit"]) else s
  let differ := merge #[fakeShard 0 2 subs, fakeShard 1 2 other]
  check "tournament: different handshakes in different shards" (match differ with
    | .ok r => Tournament.get r ["tournament", "leagues", "play", "participants"] ==
          Lean.toJson #["house agent", "alpha", "beta"] &&
        Tournament.get ((arrOf (Tournament.get r ["submissions"]))[2]!) ["error"] ==
          Json.str "different handshakes in different shards"
    | .error _ => false) (strip differ)
end Shards


section Play

open Skat.League Skat.League.Play Skat.Http Skat.Protocol
open Lean (Json)

def playLimits : Limits := { requestMs := 500, helloMs := 5000, graceMs := 100, stderr := false }

/-- The test engine of `tests/play/engine` in a mode: `first-legal`, `hang` or `crash`. -/
def shEngine (mode : String) : IO Engine := do
  let cmd : Command := { run := s!"sh engine.sh {mode}", dir := "tests/play/engine" }
  let stats ← Stats.new
  let (c, hello) ← Client.start "main" cmd playLimits stats
  let _ ← c.close
  match hello with
  | .ok h => return .submission s!"test-{mode}" (← Submission.new cmd playLimits stats) h
  | .error e => throw (IO.userError s!"test engine {mode}: {e}")

def playCfg (mode : String) (deals : Nat) : Play.Config :=
  { mode, deals, seed := 7, lingerMs := 300, verbose := false, games := #["suit", "grand", "null"] }

def hostHeaders (s : Session) : Array (String × String) := #[("Host", s!"127.0.0.1:{s.server.port}")]

def postJson (s : Session) (path : String) (j : Json) : IO Response :=
  Http.request s.server.port "POST" s!"{path}?token={s.token}"
    (hostHeaders s ++ #[("Content-Type", "application/json"), ("Origin", s!"http://127.0.0.1:{s.server.port}")])
    j.compress.toUTF8

/-- What the scripted browser saw. -/
structure Browsed where
  msgs : Array Json := #[]
  ends : Nat := 0
  bye : Bool := false
  /-- Statuses of the answers it got wrong on purpose. -/
  refused : Array Nat := #[]
  /-- Ids of the requests in a stream opened afresh after an answer, and that answer's id. -/
  fresh : Option (Array Nat × Nat) := none
  reconnects : Nat := 0
  errors : Array String := #[]

/-- The scripted browser's answer: it bids and holds in odd deals, picks the first option. -/
def browserAnswer (j : Json) (deal : Nat) : Json := Id.run do
  let id := Lean.toJson ((nat? j "id").getD 0)
  let firstOf (k : String) : Json := match field? j k with
    | some (.arr xs) => xs[0]?.getD .null
    | _ => .null
  let fields : List (String × Json) := match (str? j "type").getD "" with
    | "hello" => [("protocol", Lean.toJson (1 : Nat)), ("name", "scripted browser"),
        ("capabilities", Lean.toJson #["bidding", "play"]), ("games", Lean.toJson #["suit", "grand", "null"])]
    | "bid" => [("bid", if deal % 2 == 1 then firstOf "values" else .null)]
    | "hold" => [("hold", Lean.toJson (deal % 2 == 1))]
    | "hand_game" => [("hand_game", Lean.toJson false)]
    | "discard" => match field? j "hand" with
      | some (.arr xs) => [("discard", Json.arr (xs.extract 0 2))]
      | _ => []
    | "declare" => [("game", firstOf "games")]
    | "play" => [("card", firstOf "legal")]
    | ty => [("error", Json.str s!"unknown request {ty}")]
  return Json.mkObj (("id", id) :: fields)

/--
Play a session as a browser would: read the event stream, answer every request
by `POST /answer`. With `reconnect` the stream is dropped after the first `start`
and opened again with `Last-Event-ID`; with `wrongFirst` the first card is first
answered with an illegal card and a wrong id; `quitAfter` deals it quits.
-/
partial def browse (s : Session) (reconnect wrongFirst : Bool := false) (quitAfter : Option Nat := none) :
    IO Browsed := do
  let out ← IO.mkRef ({} : Browsed)
  let deal ← IO.mkRef 0
  let wrong ← IO.mkRef wrongFirst
  let quitSent ← IO.mkRef false
  let rec session (last : Option String) (tries : Nat) : IO Unit := do
    if tries > 20 then
      out.modify fun b => { b with errors := b.errors.push "too many reconnects" }
      return
    let hs := hostHeaders s ++ (match last with | some l => #[("Last-Event-ID", l)] | none => #[])
    let st ← Http.openRequest s.server.port "GET" s!"/events?token={s.token}" hs
    if st.status != 200 then
      out.modify fun b => { b with errors := b.errors.push s!"events: {st.status}" }
      return
    let rec lines (last : Option String) : IO (Option String × Bool) := do
      let some line ← st.line 30000 | return (last, false)
      if line.startsWith "id: " then return ← lines (some (line.drop 4).toString)
      if !line.startsWith "data: " then return ← lines last
      let .ok j := Json.parse (line.drop 6).toString | return ← lines last
      out.modify fun b => { b with msgs := b.msgs.push j }
      match str? j "type" with
      | some "bye" =>
        out.modify fun b => { b with bye := true }
        return (last, true)
      | some "start" =>
        deal.set ((nat? j "deal").getD 0)
        if reconnect && (← out.get).reconnects == 0 then
          out.modify fun b => { b with reconnects := b.reconnects + 1 }
          return (last, false)
      | some "end" =>
        out.modify fun b => { b with ends := b.ends + 1 }
        if let some n := quitAfter then
          if (← out.get).ends ≥ n && !(← quitSent.get) then
            quitSent.set true
            let r ← postJson s "/quit" (Json.mkObj [])
            if r.status != 204 then out.modify fun b => { b with errors := b.errors.push s!"quit: {r.status}" }
      | _ => pure ()
      if let some id := nat? j "id" then
        if str? j "type" == some "play" && (← wrong.get) then
          wrong.set false
          let bad ← postJson s "/answer" (Json.mkObj [("id", Lean.toJson id), ("card", "XX")])
          let stale ← postJson s "/answer" (Json.mkObj [("id", Lean.toJson (id + 100)),
            ("card", (browserAnswer j 0).getObjValD "card")])
          out.modify fun b => { b with refused := b.refused ++ #[bad.status, stale.status] }
        let r ← postJson s "/answer" (browserAnswer j (← deal.get))
        -- a page loaded now gets the deal so far, without the requests answered already
        if reconnect && str? j "type" == some "play" && (← out.get).fresh.isNone then
          let st ← Http.openRequest s.server.port "GET" s!"/events?token={s.token}" (hostHeaders s)
          let rec ids (acc : Array Nat) : IO (Array Nat) := do
            let some line ← st.line 300 | return acc
            match Json.parse (line.drop 6).toString with
            | .ok m => ids (if line.startsWith "data: " then acc ++ (nat? m "id").toArray else acc)
            | .error _ => ids acc
          let got ← ids #[]
          st.close
          out.modify fun b => { b with fresh := some (got, id) }
        -- 409: the session ended (a quit) before the answer
        if r.status != 204 && r.status != 409 then
          out.modify fun b => { b with errors := b.errors.push s!"answer {id}: {r.status} {r.text}" }
      lines last
    let (last', done) ← lines last
    st.close
    if !done then session last' (tries + 1)
  session none 0
  out.get

/-- The checks of requests that must be refused, against a fresh session. -/
def testPlaySecurity (s : Session) : TestM Unit := do
  let port := s.server.port
  let host := hostHeaders s
  let get (target : String) (hs : Array (String × String)) : IO Response := Http.request port "GET" target hs
  let ok ← get s!"/?token={s.token}" host
  check "play: the page with the token" (ok.status == 200 && (ok.text.splitOn s!"play.js?token={s.token}").length == 2)
  check "play: a content security policy" ((ok.header? "content-security-policy").any (·.startsWith "default-src 'none'"))
  check "play: no referrer" (ok.header? "referrer-policy" == some "no-referrer")
  check "play: the token in a header" ((← get "/play.js" (host.push ("X-Skat-Token", s.token))).status == 200)
  check "play: localhost is this server too"
    ((← get s!"/play.css?token={s.token}" #[("Host", s!"localhost:{port}")]).status == 200)
  check "play: no token" ((← get "/" host).status == 403)
  check "play: a wrong token" ((← get s!"/?token={s.token.drop 1}0" host).status == 403)
  check "play: a token in a cookie is not one" ((← get "/" (host.push ("Cookie", s!"token={s.token}"))).status == 403)
  check "play: a foreign Host (DNS rebinding)"
    ((← get s!"/?token={s.token}" #[("Host", s!"evil.example:{port}")]).status == 421)
  check "play: another port in Host" ((← get s!"/?token={s.token}" #[("Host", s!"127.0.0.1:{port + 1}")]).status == 421)
  check "play: no Host" ((← get s!"/?token={s.token}" #[]).status == 421)
  check "play: a foreign Origin"
    ((← get s!"/events?token={s.token}" (host.push ("Origin", "http://evil.example"))).status == 403)
  check "play: Origin null" ((← get s!"/?token={s.token}" (host.push ("Origin", "null"))).status == 403)
  check "play: a cross-site fetch" ((← get s!"/?token={s.token}" (host.push ("Sec-Fetch-Site", "cross-site"))).status == 403)
  let post (path ct : String) (hs : Array (String × String) := host) : IO Response :=
    Http.request port "POST" s!"{path}?token={s.token}" (hs.push ("Content-Type", ct)) "{\"id\":0}".toUTF8
  check "play: answers must be JSON" ((← post "/answer" "text/plain").status == 415)
  check "play: a form cannot quit" ((← post "/quit" "application/x-www-form-urlencoded").status == 415)
  check "play: a cross-origin answer"
    ((← post "/answer" "application/json" (host.push ("Origin", "http://evil.example"))).status == 403)
  check "play: an answer without a token"
    ((← Http.request port "POST" "/answer" (host.push ("Content-Type", "application/json")) "{\"id\":0}".toUTF8).status == 403)
  check "play: GET of the answer endpoint" ((← get s!"/answer?token={s.token}" host).status == 405)
  check "play: no other paths" ((← get s!"/etc/passwd?token={s.token}" host).status == 404)
  check "play: nothing to answer yet" ((← post "/answer" "application/json").status == 409)
  let big ← Http.request port "POST" s!"/answer?token={s.token}" (host.push ("Content-Type", "application/json"))
    (ByteArray.mk (Array.replicate (70 * 1024) 32))
  check "play: a body too large" (big.status == 413)
  check "play: a duplicate Host"
    ((← get s!"/?token={s.token}" (host.push ("Host", s!"evil.example:{port}"))).status == 400)

/-- The HTTP server's parser, connection limit and accept loop, and the token comparison. -/
def testHttp : TestM Unit := do
  check "token: equal" (sameToken "00ff" "00ff" && sameToken "" "")
  check "token: differs in the first or the last position" (!sameToken "10ff" "00ff" && !sameToken "00fe" "00ff")
  check "token: a prefix or a longer string is not the token"
    (!sameToken "00f" "00ff" && !sameToken "00ff0" "00ff" && !sameToken "" "00ff")
  check "token: a NUL after the token is not padding" (!sameToken "00ff\x00" "00ff")
  let parsed (hs : List String) : Bool :=
    (Http.parseHead ("\r\n".intercalate ("GET / HTTP/1.1" :: hs))).toOption.isSome
  check "http: headers" (parsed ["Host: a", "Accept: x", "accept: y", "X-Time: 10:30"])
  check "http: a header line without a colon" (!parsed ["Host: a", "garbage"])
  check "http: a header name with a space" (!parsed ["Bad Name: a"])
  check "http: duplicate Host, Content-Length or Origin"
    (!parsed ["Host: a", "host: b"] && !parsed ["Content-Length: 1", "Content-Length: 1"] &&
     !parsed ["Origin: http://a", "ORIGIN: http://a"])
  check "http: transient accept errors"
    (Http.transientAcceptError (.resourceExhausted none 24 "too many open files") &&
     Http.transientAcceptError (.interrupted "accept" 4 "interrupted system call") &&
     Http.transientAcceptError (.otherError Http.econnaborted "software caused connection abort") &&
     Http.transientAcceptError (.permissionDenied none Http.econnaborted "x") &&
     Http.transientAcceptError (.otherError (0 - Http.econnaborted) "x"))
  check "http: a permanent accept error"
    (!Http.transientAcceptError (.invalidArgument none 9 "bad file descriptor") &&
     !Http.transientAcceptError (.otherError 5 "software caused connection abort"))
  -- connections over the limit get a 503 from the accept loop, the others are not disturbed
  let srv ← Http.Server.listen
  let log ← IO.mkRef (#[] : Array String)
  let served ← IO.asTask (prio := .dedicated)
    (srv.serve { maxConns := 2 } (fun _ c => do let _ ← Http.respond c 200 #[] "hi".toUTF8)
      (log := fun m => log.modify (·.push m)))
  let idle ← (List.range 2).mapM fun _ => Http.connect srv.port
  IO.sleep 100
  let start ← IO.monoMsNow
  let over ← try some <$> Http.request srv.port "GET" "/" #[("Host", "x")] (ms := 3000) catch _ => pure none
  check "http: a connection over the limit gets 503 at once"
    (over.any (·.status == 503) && (← IO.monoMsNow) - start < 2000) s!"{over.map (·.status)}"
  -- the request is drained, not left unread: closing with unread data would send a reset
  let bigBody := ByteArray.mk (Array.replicate 200000 97)
  let big ← try some <$> Http.request srv.port "POST" "/" #[("Host", "x")] bigBody (ms := 3000)
    catch _ => pure none
  check "http: a refused request with a large body still gets its 503" (big.any (·.status == 503))
    s!"{big.map (·.status)}"
  for c in idle do try c.close catch _ => pure ()
  IO.sleep 200
  let ok ← Http.request srv.port "GET" "/" #[("Host", "x")]
  check "http: below the limit again" (ok.status == 200)
  -- a permanent error of accept (the socket closed under the loop) ends it, logged
  try srv.sock.close catch _ => pure ()
  let res ← IO.wait served
  check "http: a permanent accept error ends the loop"
    (match res with | .ok (some _) => true | _ => false) s!"{(← log.get)}"
  check "http: and is logged" ((← log.get).any (·.startsWith "cannot accept connections any more"))
  -- in a session, the referee ends the session with an error then
  let s ← Play.create (playCfg "full" 1) #[.builtin "house agent" AI.houseAgent, .builtin "house agent" AI.houseAgent]
  let run ← IO.asTask (prio := .dedicated) s.run
  IO.sleep 200
  try s.server.sock.close catch _ => pure ()
  check "play: the session ends when the server cannot accept any more"
    (match ← IO.wait run with
      | .error e => ((toString e).splitOn "stopped accepting connections").length > 1
      | .ok _ => false)

def testPlay : TestM Unit := do
  testHttp
  -- whole deals with an auction against the house agent and an engine process, through HTTP
  let s ← Play.create (playCfg "full" 3) #[.builtin "house agent" AI.houseAgent, ← shEngine "first-legal"]
  check "play: the URL" (s.url == s!"http://127.0.0.1:{s.server.port}/?token={s.token}" && s.token.length == 64)
  testPlaySecurity s
  let run ← IO.asTask (prio := .dedicated) s.run
  let b ← browse s (reconnect := true) (wrongFirst := true)
  let summary ← IO.ofExcept (← IO.wait run)
  check "play: three whole deals" (b.ends == 3 && b.bye && summary.deals == 3 && b.errors.isEmpty)
    s!"{b.ends} {b.bye} {summary.deals} {b.errors}"
  check "play: the handshake goes to the page" ((b.msgs[0]?.bind (str? · "type")) == some "hello")
  check "play: reconnected with Last-Event-ID" (b.reconnects == 1 &&
    (b.msgs.filter (str? · "type" == some "start")).size == 3)
  check "play: a new page does not get answered requests again"
    (b.fresh.any fun (ids, answered) => ids.all (· > answered)) s!"{repr b.fresh}"
  check "play: an illegal card and a stale id are refused" (b.refused == #[400, 409]) s!"{b.refused}"
  let ends := b.msgs.filter (str? · "type" == some "end")
  check "play: every end has the points of every seat"
    (ends.all fun j => match field? j "points" with | some (.arr xs) => xs.size == 3 | _ => false)
  let starts := b.msgs.filter (str? · "type" == some "start")
  check "play: your seat moves on" (starts.map (nat? · "seat") == #[some 0, some 1, some 2])
  check "play: the names of the players"
    (starts.all fun j => field? j "players" |>.any fun p => p.compress.startsWith "[" && (p.compress.splitOn "\"you\"").length == 2)
  let total := summary.records.foldl (fun acc r => acc + r.tournamentPoints.foldl (· + ·) 0) 0
  check "play: the scores add up" (summary.points.foldl (· + ·) 0 == total)
  let requests := b.msgs.filter fun j => (nat? j "id").isSome && str? j "type" != some "hello"
  check "play: requests carry the protocol's fields" (requests.all fun j =>
    (str? j "table").isSome && (nat? j "seat").isSome && (field? j "hand").isSome)
  check "play: the legal cards come from the server" (requests.all fun j =>
    str? j "type" != some "play" || (field? j "legal").isSome)
  check "play: the server stopped"
    ((← (try (do let _ ← Http.request s.server.port "GET" "/" (hostHeaders s) (ms := 1000); pure false)
      catch _ => pure true)))
  -- the play league's games against engines that hang and crash: the house agent answers
  let s ← Play.create { playCfg "play" 2 with seed := 11 } #[← shEngine "hang", ← shEngine "crash"]
  let run ← IO.asTask (prio := .dedicated) s.run
  let b ← browse s
  let summary ← IO.ofExcept (← IO.wait run)
  check "play: failing engines do not hold up the table" (b.ends == 2 && b.bye && b.errors.isEmpty)
    s!"{b.ends} {b.errors}"
  check "play: their answers are the house agent's" (summary.invalid > 0)
  check "play: and the page is told" (b.msgs.any (str? · "type" == some "notice"))
  check "play: only card play in the play league" (b.msgs.all fun j =>
    !#["bid", "hold", "hand_game", "discard", "declare"].contains ((str? j "type").getD "") || (nat? j "id").isNone)
  -- quitting an endless session
  let s ← Play.create (playCfg "full" 0) #[.builtin "house agent" AI.houseAgent, .builtin "house agent" AI.houseAgent]
  let run ← IO.asTask (prio := .dedicated) s.run
  let b ← browse s (quitAfter := some 1)
  let summary ← IO.ofExcept (← IO.wait run)
  check "play: quit ends the session" (b.bye && summary.deals ≥ 1 && summary.deals ≤ 2 && b.errors.isEmpty)
    s!"{summary.deals} {b.errors}"
  let solver : Hello := { protocol := 1, name := "solver", capabilities := #["solve"], games := #["suit"]
                          patterns := #[] }
  let sub ← Submission.new { run := "true", dir := "." } playLimits (← Stats.new)
  check "play: engines are refused that cannot play"
    (match Engine.check (.submission "solver" sub solver) "full" with
      | .error _ => true | .ok _ => false)

end Play

section Store
open Skat.League Skat.League.Store Skat.League.Queue

/-- A submission that can do everything, for all game types unless given. -/
def testMember (name : String) (version : String := "1") (caps : Array String := #["bidding", "play"])
    (games : Array String := #["suit", "grand", "null"]) : Member :=
  { engine := { name, version }
    hello := some { protocol := 1, name, capabilities := caps, games, patterns := games.filterMap Protocol.patternOf? } }

/-- Fast agents: names starting with `b` bid up to 20, the others by the rule of thumb. -/
def testFactory (_ : String) : Factory := fun id bids _ seed => do
  let a ← AI.simpleAgent id (if id.length % 2 == 0 then .firstLegal else .random) seed
  return if bids && id.startsWith "b" then { a with bid := fun _ v => pure (if v ≤ 20 then some v else none) } else a

/-- The games of a deal in an order that does not depend on how they were written. -/
def sortedGames (d : DealGames) : List String :=
  ((d.games.map fun g => s!"{repr d.biddings[g.bidding]?} {g.players} {g.cards}").qsort (· < ·)).toList

def testStore : TestM Unit := do
  check "store: numbers" ([0, 1, 63, 64, 4095, 123456789012345678901234567890].all fun n => ofText (toText n) == some n)
  -- random games, bid and played, come back from the store the same
  for seed in [0:60] do
    let deal := (Deal.random (Rng.ofSeed seed)).1
    let mk (k : Nat) : IO Agent := testFactory "" (if k == 0 then "b" else "random") true true (7 * seed + k)
    let agents := #v[← mk 0, ← mk 1, ← mk 2]
    let (a, b, events) ← recordBidding agents deal
    let (a', events') ← replayBidding deal b
    check "store: an auction again" (a'.map (·.contract) == a.map (·.contract) && a'.map (·.hands) == a.map (·.hands)
      && a'.map (·.history) == a.map (·.history) && events'.map answerOf == events.map answerOf) b.answers
    match biddingOf (biddingJson b) with
    | .ok c => check "store: an auction as JSON" (b == c)
    | .error e => check "store: an auction as JSON" false e
    let some x := a | continue
    let r ← playAuctioned agents deal x
    match cardsOf a r with
    | .error e => check "store: a game as text" false e
    | .ok cards =>
      check "store: a game is short" (cards.length ≤ 16) cards
      match resultOf deal a' cards with
      | .ok p => check "store: the result of a game again" (p.points == r.tournamentPoints &&
          p.result.map (·.declarerPoints) == r.result.map (·.declarerPoints)) cards
      | .error e => check "store: the result of a game again" false e
      check "store: a number above every game is refused" ((resultOf deal a' (cards ++ "zzzzzzzzzzzzzzzzzzzz")).toOption.isNone)
        s!"{(biddingJson b).compress} {cards}"
  -- a null game above its value is not played, and any players score the same
  let deal := (Deal.random (Rng.ofSeed 5)).1
  let high : Agent := { limitAgent 24 with playHand := fun _ _ => pure false, declare := fun _ _ _ => pure { kind := .null }
                                           discard := fun _ t _ => pure (CardSet.ofArray (t.toArray.extract 0 2)) }
  let (a, b, _) ← recordBidding #v[high, high, limitAgent 0] deal
  let r ← playAuctioned #v[high, high, limitAgent 0] deal a.get!
  check "store: a contract that cannot be played" (b.declared.any (·.1 == "null") && !playable a.get! &&
    (cardsOf a r).toOption == some "" && (resultOf deal a "").toOption.map (·.points) == some r.tournamentPoints)

/-- The harness version covers these games: if this fails because of an intended change of the
rules, the deals, the house agent or the share of the line-ups per deal, raise `Store.harnessVersion`
and update the numbers. -/
def testHarnessVersion : TestM Unit := do
  let deal := Tournament.dealOf 1 "full" "deals" 1
  let ag := #v[← AI.houseAgent 7, ← AI.houseAgent 8, ← AI.houseAgent 9]
  let (a, b, _) ← recordBidding ag deal
  let cards ← match a with
    | some x => do IO.ofExcept (cardsOf a (← playAuctioned ag deal x))
    | none => pure ""
  check "store: harness version" (harnessVersion == 1 && ({} : Queue.Settings).thin == 4 && (biddingJson b).compress ++ cards == "[\"18+20+pp\",\"spades\",\"HK HA\"]5tBm91LO")
    ((biddingJson b).compress ++ cards)
  -- and the games the harness sets up, one per game type
  for (stratum, pinned) in [("suit", "1 spades Gtb9zsKG"), ("grand", "0 grand 8U7PYHR"), ("null", "0 null of-Ik-3")] do
    let some p := Protocol.patternOf? stratum | check "store: harness version" false stratum
    let setup := setupFor p (Tournament.dealOf 1 "play" stratum 1)
    let cards ← IO.ofExcept (cardsOf (ofSetup setup) (← playSetup ag setup))
    let text := s!"{setup.declarer.val} {Protocol.gameName setup.contract} {cards}"
    check s!"store: harness version, {stratum}" (text == pinned) text

/-- Every game and auction of the store, whoever played them when. -/
def playedIn (fs : Array File) : List String := (((index fs).toArray.map fun (k, d) =>
  s!"{k}: {sortedGames d} {((d.auctions.map fun (l, i) => s!"{l}{repr d.biddings[i]?}").qsort (· < ·)).toList}").qsort (· < ·)).toList

def testQueue : TestM Unit := do
  -- one part of the line-ups per deal, whoever else takes part
  let ids := #["a@1", "b@1", "c@1", "d@1", "e@1"]
  let sorted (ls : Array Lineup) : List Lineup := (ls.qsort fun x y => toString x < toString y).toList
  check "queue: every engine is equally often in every seat" ((List.range 8).all fun d =>
    let ls := lineups ids 4 d
    ids.all fun x => (List.range 3).all fun k => (ls.filter (·[k]! == x)).size == (ls.filter (·[0]! == x)).size)
  check "queue: any four deals in a row have every line-up once" ([0, 1, 2, 7].all fun d =>
    sorted ((Array.range 4).flatMap fun k => lineups ids 4 (d + k)) == sorted (lineups ids 1 0))
  check "queue: the line-ups do not depend on the others or the order" ((List.range 8).all fun d =>
    sorted (lineups #["d@1", "b@1", "a@1"] 4 d) == sorted ((lineups ids 4 d).filter (·.all #["a@1", "b@1", "d@1"].contains)))
  let cross : Group := { league := "cross", stratum := "deals", bidders := ids, players := ids }
  let met := (List.range 16).flatMap fun d => (cross.bidLineups {} d).toList.flatMap fun b =>
    (cross.playLineups {} d).toList.map fun p => (b, p)
  check "queue: 16 deals have every line-up of bidders with every one of players" (met.length == 125 * 125 &&
    (Std.HashSet.ofList met).size == 125 * 125)
  check "queue: days" (dayOf "2027-01-01" == (dayOf "2026-12-31T10:00:00Z").map (· + 1) &&
    dayOf "2028-03-01" == (dayOf "2028-02-28").map (· + 2) && dayOf "" == none)
  let s : Queue.Settings := { first := 2, catchUp := 4, growth := 3, thin := 1 }
  let old := { s with growth := 0 }
  -- one run: its queue, and the files with its games (written and read again)
  let go (s : Queue.Settings) (files : Array File) (ms : Array Member) (date : String) :
      TestM (Array Item × Array File) := do
    let todo := items s ms (index files) (resting s files ms date)
    let deals ← Queue.run s todo (index files) testFactory 2
    let f : File := { header := { date, engines := ms.map (·.engine), caughtUp := caughtUp s files (index files) deals }, deals }
    match f.text.bind (File.parse · 1) with
    | .error e => check "queue: the file is read again" false e; return (todo, files)
    | .ok g =>
      check "queue: the file is read again" (g.header.caughtUp == f.header.caughtUp && g.deals.map sortedGames == deals.map sortedGames &&
        g.deals.map (·.auctions.size) == deals.map (·.auctions.size) && g.deals.map (·.key) == deals.map (·.key))
      return (todo, files.push g)
  let count (f : File) (l : String) (p : DealGames → Nat) := f.deals.foldl (fun n d => if d.league == l then n + p d else n) 0
  let house : Member := { engine := house }
  let few := #[house, testMember "alpha", testMember "suits" "1" #["play"] #["suit"]]
  let (todo, files) ← go s #[] few "2026-12-01T00:00:00Z"
  -- play: 3 deals each of suit (3 engines), grand and null (2); cross and full: 6 deals
  check "queue: new deals" (todo.size == 9 + 6 + 6 && todo.all (·.step == 2)) s!"{todo.size}"
  check "queue: every line-up of the play league" (count files[0]! "play" (·.games.size) == 3 * 27 + 3 * 8 + 3 * 8)
  check "queue: full: six seatings of the pair" (count files[0]! "full" (·.games.size) == 6 * 6)
  check "queue: cross: every line-up of bidders" (count files[0]! "cross" (·.auctions.size) == 6 * 8)
  let (todo, files) ← go old files few "2026-12-02T00:00:00Z"
  check "queue: nothing is played twice" todo.isEmpty
  -- a new engine: the first deals, then catching up; only line-ups with it
  let more := few.push (testMember "beta")
  let (todo, files) ← go old files more "2026-12-03T00:00:00Z"
  check "queue: a new engine first" ((todo.map (·.step)).toList == List.replicate 14 0 ++ List.replicate 7 1)
    s!"{(todo.map (·.step)).toList}"
  check "queue: only games of the new engine" (files.back!.deals.all fun d => d.league != "play" && d.league != "full" ||
    d.games.all (·.players.contains "beta@1"))
  check "queue: as many as all line-ups less the old ones"
    (count files.back! "play" (·.games.size) == 3 * (64 - 27) + 6 * (27 - 8))
  -- the store now has every line-up of every deal once
  let dup := (index files).fold (init := 0) fun n _ d =>
    n + d.games.size - (d.games.map fun g => (g.bidding, g.players)).toList.eraseDups.length
  check "queue: no game twice" (dup == 0)
  -- another version soon after: only the first deals; later the rest
  let bumped := few.push (testMember "beta" "2")
  let (todo, files) ← go old files bumped "2026-12-10T00:00:00Z"
  check "queue: a version soon after another" (todo.size == 14 && todo.all (·.step == 0)) s!"{todo.size}"
  let (todo, _) ← go old files bumped "2027-02-10T00:00:00Z"
  check "queue: it catches up later" (todo.size == 7 && todo.all (·.step == 1)) s!"{todo.size}"
  -- the end of the new deals, and then the rest of the old ones for late engines
  let todo := items { old with growth := 9, target := 3 } few (index files)
  check "queue: no new deals after the target" todo.isEmpty s!"{todo.size}"
  let todo := items { old with growth := 9, target := 2, catchUp := 2 } more (index (files.extract 0 1))
  check "queue: a late engine gets all old deals in the end" ((todo.map (·.step)).toList == List.replicate 14 0 ++ List.replicate 7 3)
    s!"{(todo.map (·.step)).toList}"
  -- no new deals where the results are precise
  let idx1 := index (files.extract 0 1)
  let st ← Rate.settled { s with catchUp := 3 } few idx1 1000
  check "queue: precise enough" (st == #["play|suit", "play|grand", "play|null", "cross|deals", "full|deals"]) s!"{st}"
  check "queue: too few deals to tell" ((← Rate.settled { s with catchUp := 4 } few idx1 1000).isEmpty)
  let todo := items { s with settled := #["play|suit", "cross|deals"] } few idx1
  check "queue: no new deals where it is settled" (todo.size == 3 + 3 + 6 && todo.all fun i => i.group.key != "play|suit" && i.group.league != "cross")
    s!"{todo.size}"
  check "queue: a large difference needs less precision" (Rate.precise 0.5 20 1.9 && !Rate.precise 0.5 3 0.6 && Rate.precise 0.5 0 0.5)
  -- engines that were done with a deal at different times, one of them absent, still meet: every
  -- line-up is there once, as if all had been there from the start
  for thin in [1, 4] do
    let every := { s with thin }
    let abs := #[house, testMember "alpha", testMember "beta"]
    let (_, fs) ← go every #[] (abs.extract 0 2) "2026-12-01T00:00:00Z"
    let (_, fs) ← go { every with growth := 0 } fs #[house, testMember "beta"] "2026-12-02T00:00:00Z"
    let (todo, fs) ← go { every with growth := 0 } fs abs "2026-12-03T00:00:00Z"
    check "queue: engines that never met are missing" (!todo.isEmpty)
    let (_, atOnce) ← go every #[] abs "2026-12-01T00:00:00Z"
    let close (x : Float) := Rate.settled { every with catchUp := 3 } abs (index atOnce) x
    check "queue: not precise yet" ((← close 0.001).size < 5 && (← close 1000).size == 5) s!"{← close 0.001}"
    check "queue: the same games in any order of arrival" (playedIn fs == playedIn atOnce)
    let (todo, _) ← go { every with growth := 0 } fs abs "2026-12-04T00:00:00Z"
    check "queue: then nothing is missing" todo.isEmpty s!"{todo.size}"
  -- the default share of the line-ups, with enough engines that it matters, joining one by one and
  -- listed in another order
  let part := { s with thin := 4, first := 3, growth := 3 }
  let five := #[house, testMember "alpha", testMember "beta", testMember "gamma", testMember "delta"]
  let (_, start) ← go part #[] five "2026-12-01T00:00:00Z"
  let mut fs := (← go part #[] (five.extract 0 2) "2026-12-01T00:00:00Z").2
  for ms in [#[house, five[2]!, five[1]!], #[house, five[3]!, five[1]!], #[house, five[4]!, five[2]!, five[3]!, five[1]!]] do
    fs := (← go { part with growth := 0 } fs ms "2026-12-02T00:00:00Z").2
  check "queue: one part of the line-ups: the same games in any order of arrival" (playedIn fs == playedIn start)
  check "queue: one part of the line-ups: fewer than all" (count start[0]! "play" (·.games.size) < 9 * 125 &&
    count start[0]! "cross" (·.auctions.size) < 6 * 125 && count start[0]! "cross" (·.auctions.size) > 0)
  -- the first update of an engine that was there all along
  let one := #[house, testMember "alpha", testMember "other"]
  let (_, night) ← go s #[] one "2026-12-01T00:00:00Z"
  check "queue: new deals are not catching up" night[0]!.header.caughtUp.isEmpty
  let two := #[house, testMember "alpha" "2", testMember "other"]
  let (todo, night) ← go old night two "2026-12-02T00:00:00Z"
  check "queue: the first update catches up at once" (todo.any (·.step == 1) && night.back!.header.caughtUp == #["alpha@2"])
    s!"{(todo.map (·.step)).toList} {night.back!.header.caughtUp}"
  -- the next update a day later waits, also after a night with new deals, in which it does not take part
  let three := #[house, testMember "alpha" "3", testMember "other"]
  let (todo, night) ← go { s with growth := 6, target := 6 } night three "2026-12-03T00:00:00Z"
  check "queue: the next update waits" (todo.any (·.step == 2) && todo.all fun i => i.step == 0 || i.step == 2 && !i.group.players.contains "alpha@3")
  check "queue: a waiting version is not caught up" night.back!.header.caughtUp.isEmpty
  check "queue: it still waits the next day" ((resting s night three "2026-12-04T00:00:00Z") == #["alpha@3"])
  check "queue: an old version that comes back does not wait" ((resting s night one "2026-12-04T00:00:00Z").isEmpty)
  -- deals that a failed shard did not play: the first ones always, the others with the new deals
  let lost (p : DealGames → Bool) := index #[{ night[0]! with deals := night[0]!.deals.filter (!p ·) }]
  check "queue: lost first deals are played again" (((items old one (lost fun d => d.key == "play|suit|1")).map fun i => (i.key, i.step)) ==
    #[("play|suit|1", 0)])
  let gap := lost fun d => d.league == "full" && d.deal == 4
  check "queue: other lost deals are new deals again" ((items old one gap).isEmpty &&
    (items s one gap).any fun i => i.key == "full|deals|4" && i.step == 2)
  -- games that are there twice count once
  let twice := night.push night[0]!
  check "store: no game counts twice" (duplicates night (index night) == 0 &&
    duplicates twice (index twice) == night[0]!.deals.foldl (fun n d => n + d.games.size) 0 && playedIn twice == playedIn night)
  let all := items s more {}
  check "queue: shards split the items" ((shard all 0 3).size + (shard all 1 3).size + (shard all 2 3).size == all.size)
  -- the results of the store
  let entries := #[("alpha", "1"), ("suits", "1"), ("beta", "1")].map fun (n, v) => ({ name := n, version := v } : Engine)
  let sub (m : Member) : Lean.Json := Lean.Json.mkObj [("name", .str m.engine.name), ("version", .str m.engine.version),
    ("capabilities", Lean.toJson (m.hello.map (·.capabilities))), ("games", Lean.toJson (m.hello.map (·.games)))]
  let files := files.modify (files.size - 1) fun f => { f with header.submissions := (more.extract 1 9).map sub }
  let res ← Rate.results s files entries 50 "2026-12-11T00:00:00Z" "abc"
  let lg (path : List String) := Tournament.get res (["tournament", "leagues"] ++ path)
  check "rate: play league" ((Tournament.arrOf (lg ["play", "ratings"])).size == 4 && (Tournament.arrOf (lg ["play", "pairs"])).size == 6)
  check "rate: roles" ((Tournament.arrOf (lg ["play", "roles", "ratings", "points", "ratings"])).size == 4)
  check "rate: full league" ((Tournament.arrOf (lg ["full", "ratings"])).size == 3)
  check "rate: cross league" ((Tournament.arrOf (lg ["cross", "bidding", "ratings"])).size == 3 &&
    (Tournament.arrOf (lg ["cross", "bidding", "ranking"])).size == 3 && (Tournament.arrOf (lg ["cross", "play", "pairs"])).size == 3 &&
    (Tournament.arrOf (lg ["cross", "interaction"])).size == 9) (lg ["cross"]).compress
  let broken := (sub (testMember "alpha")).setObjVal! "error" (.str "the build failed")
  let flaky := files.push { header := { date := "2026-12-12", submissions := #[broken] }, deals := #[] }
  check "store: a version that failed once still takes part" ((Rate.membersOf flaky entries).size == 4 &&
    (Rate.membersOf #[flaky.back!] entries).size == 1 && (lastEntry #[flaky.back!] entries[0]!).isSome)
  check "rate: an entry that never ran" (Tournament.get ((Tournament.arrOf (Tournament.get
    (← Rate.results s files (entries.push { name := "gamma", version := "1" }) 0 "" "") ["submissions"]))[3]!) ["error"] != .null)

/-- The stop rule's standard error is that of the ranking's bootstrap, also where the deals of `cross` have
different numbers of line-ups. -/
def testStandardError : TestM Unit := do
  let ms := #[{ engine := house : Member }, testMember "alpha", testMember "beta"]
  let s : Queue.Settings := { leagues := #["cross"], growth := 60 }
  let idx := index #[{ header := {}, deals := ← Queue.run s (items s ms {}) {} testFactory 4 }]
  let ids : Std.HashSet String := Std.HashSet.ofArray (ms.map (·.id))
  let some g := (groups s ms)[0]? | check "standard error: a group" false
  let mut deals : Array Cross.DealSum := #[]
  let mut sizes : Array Nat := #[]
  for (_, d) in idx.toArray.qsort (fun a b => a.2.deal < b.2.deal) do
    let rows ← Rate.rowsOf s g d (← Rate.resultsOf s d ids)
    if rows.isEmpty then continue
    deals := deals.push (Cross.dealSum 3 3 rows)
    sizes := sizes.push (rows.map (·.players)).toList.eraseDups.length
  check "standard error: the deals have different numbers of line-ups" (sizes.toList.eraseDups.length > 1) s!"{sizes}"
  let sums ← Rate.pairSums s g idx ids
  match Cross.rate 3 3 deals 2000 1 with
  | none => check "standard error: rated" false
  | some r =>
    let leads := r.bidRanking.leads ++ r.playRanking.leads
    check "standard error: every pair" (sums.size == 6 && leads.size == 6)
    for (l, n, a, b) in leads.zip sums do
      let e := Rate.stdErrorOf n a b
      check "standard error: the same mean" (near l.diff.rating (a / n)) s!"{l.diff.rating} {a / n}"
      check "standard error: that of the bootstrap" (e > 0 && (l.diff.stderr / e - 1).abs < 0.1) s!"{l.diff.stderr} {e}"

/-- Rows of made-up games whose leads follow the model exactly. -/
def testCross : TestM Unit := do
  let (nb, np) := (3, 2)
  let v : Array Float := #[0, 4, 6, 1, -2, 5]
  let deals := (Array.range 6).map fun d => Id.run do
    let mut rows : Array Cross.Row := #[]
    for b in lineupsOf nb do
      for p in lineupsOf np do
        if (p[0]! + p[1]! + p[2]! + d) % 2 != 0 then continue
        let x (s : Nat) : Float := v[b[s]! * np + p[s]!]!
        -- points whose leads are the model's: 2 x each seat, less than the others share, times 30
        rows := rows.push { bidders := b, players := p
                            points := (Array.range 3).map fun s => (20.0 * x s).toInt64.toInt + 100 * d * s }
    return rows
  match Cross.rate nb np (deals.map (Cross.dealSum nb np)) 50 1 with
  | none => check "cross: fitted" false
  | some r =>
    let near3 (xs : Array Rating.Rated) (ys : Array Float) : Bool :=
      xs.size == ys.size && (xs.zip ys).all fun (x, y) => (x.rating / 20.0 - y).abs < 1e-6 && x.stderr < 1e-4
    -- rows (0,4), (6,1), (-2,5): means 2, 3.5, 1.5; columns 4/3 and 10/3; all 7/3
    check "cross: values" (near3 r.values.flatten v) s!"{r.values.flatten.map (·.rating)}"
    check "cross: bidding" (near3 r.bidding #[0, 1.5, -0.5])
    check "cross: play" (near3 r.play #[0, 2])
    check "cross: interaction" (near3 r.interaction.flatten #[-1, 1, 3.5, -3.5, -2.5, 2.5]) s!"{r.interaction.flatten.map (·.rating)}"
    -- the duels are the differences of the parts, without the model
    let duels (k : Ranking.Ranking) : List Float := (k.leads.map fun l => (l.diff.rating / 20.0 * 1000).round / 1000).toList
    check "cross: duels of the bidders" (duels r.bidRanking == [1.5, -0.5, -2]) s!"{duels r.bidRanking}"
    check "cross: duels of the players" (duels r.playRanking == [2])
    check "cross: ranking" ((r.bidRanking.places.map fun p => (p.who, p.copeland)) == #[(1, 2), (0, 0), (2, -2)] &&
      (r.playRanking.places.map (·.who)) == #[1, 0] && near r.bidRanking.places[0]!.nash.rating 0)
  -- engines that were in no game together have no duel
  check "cross: no duel" ((Cross.duels 3 (·.players) #[{ bidders := #[0, 0, 0], players := #[0, 1, 1], points := #[30, 0, 0] }]).map (·.isNaN)
    == #[false, true, true])
  -- a deal does not count more because more line-ups were played on it
  let row (b p : Array Nat) (points : Array Int) : Cross.Row := { bidders := b, players := p, points }
  let ps := #[#[0, 0, 0], #[0, 0, 1], #[0, 1, 0], #[1, 0, 0]]
  let won := ps.flatMap fun p => #[row #[0, 0, 1] p #[0, 0, 60], row #[0, 1, 0] p #[0, 60, 0], row #[1, 0, 0] p #[60, 0, 0]]
  let none_ := won.map fun r => { r with points := #[0, 0, 0] }
  let rated (xs : Array (Array Cross.Row)) := (Cross.rate 2 2 (xs.map (Cross.dealSum 2 2)) 0 1).map fun r => (r.bidding[1]!.rating * 1000).round
  check "cross: every deal has the same weight" (rated #[won, none_] == some 30000 && rated #[won, none_ ++ none_ ++ none_] == some 30000)
    s!"{rated #[won, none_]} {rated #[won, none_ ++ none_]}"
  check "cross: not enough games" (Cross.rate 2 2 #[Cross.dealSum 2 2 #[{ bidders := #[0, 1, 0], players := #[0, 0, 0], points := #[0, 40, 40] }]] 5 1).isNone
where lineupsOf (n : Nat) : Array (Array Nat) := (Array.range (n * n * n)).map fun k => #[k / (n * n), k / n % n, k % n]

/-- Pairs that did not play all deals. -/
def testLateEngines : TestM Unit := do
  let gap := Rating.notPlayed
  let st : Rating.Stratum := { deals := 4, pairs := #[(1, 0, #[1, 3, 2, 2]), (2, 0, #[gap, gap, 5, 7])] }
  let r := Rating.rate 3 #[st] 200 1
  check "ratings: deals that were not played do not count" ((r[1]!.any (near ·.rating 2.0)) && r[2]!.any (near ·.rating 6.0))
  let k := Ranking.rank 3 #[st] 200 1
  check "ranking: a late engine" (k.places.size == 3 && k.places[0]!.who == 2 && k.leads.all fun l => !l.diff.lo.isNaN && !l.diff.hi.isNaN)
end Store

def main : IO UInt32 := do
  let ((), t) ← (do
    testRules
    testScoring
    testSolver
    testEngine
    testAuction
    testSampler
    testIss
    testFeatures
    testNetworks
    testProtocol
    testRegistry
    testCodeSize
    testAssetManifest
    testAssetPlacement
    testClient
    testSandbox
    testSite
    testRatings
    testRanking
    testCrossPlay
    testShards
    testStore
    testHarnessVersion
    testQueue
    testCross
    testStandardError
    testLateEngines
    testPlay).run {}
  IO.println s!"{t.passed} passed, {t.failed} failed"
  return if t.failed == 0 then 0 else 1