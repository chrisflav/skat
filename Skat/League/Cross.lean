import Skat.League.Ranking
import Std.Data.HashMap

/-!
# Bidding × card play

In the `cross` league (`Skat.League.Queue`) every seat has a bidder and a
player. This module splits the strength of such a pair into three parts.

**Model.** The lead of a seat is its Seeger-Fabian points minus the mean of the
other two seats. For the seats `s`, `t`, `u` of a game with bidders `b` and
players `p`

`lead s = μ + v(b s, p s) - (v(b t, p t) + v(b u, p u)) / 2 + ε`

where `v(b, p)` is the value of bidder `b` with player `p`, in points per
seat-game better than the house agent doing both, and `μ` is an effect of the
deal and the seat, which absorbs the cards. The values are fitted by least
squares, on the same scale as the ratings of the other leagues: the predicted
result of a duplicate match of two pairs is the difference of their values.

**Parts.** With `B` bidders and `P` players

* `bidding b` is the mean of `v(b, ·)` over the players minus that of the house agent;
* `play p` is the mean of `v(·, p)` over the bidders minus that of the house agent;
* `interaction b p` is what is left: `v(b, p)` minus the means of its row and
  column plus the mean of all. It is positive if the two fit together better
  than their strengths with others suggest. The interactions of a bidder add up
  to 0, and so do those of a player.

The means are over the engines that take part, so all three can move a little
when an engine joins.

**Ranking.** The values come from a model and average over the field. The main
ranking of the bidders, and that of the players, is by Copeland score and Nash
average instead (`Skat.League.Ranking`), from direct duels: the points of one
engine minus those of another *in the same games*, as bidders whose cards the same
players play, or as players after the same auctions (`duels`). With a line-up all
its permutations are played, so the cards cancel as in a duplicate match, and the
third seat is taken by every engine in turn. A duel estimates the difference of the
two values, on the same scale.

**Uncertainty.** A seeded bootstrap over deals. The values are a linear
function of the deals' sums; a replicate draws the deals again and adds up
their influences on the values (the normal matrix stays that of all deals).
-/

namespace Skat.League.Cross

open Rating

/-- Games of a deal with the same bidders and players, by position: points by seat. -/
structure Row where
  bidders : Array Nat
  players : Array Nat
  points : Array Int
deriving Inhabited, Repr

/-- The normal equations of a deal with the means of every seat taken out: `xᵀx` and `xᵀy`. -/
structure Normal where
  a : FloatArray
  c : FloatArray
deriving Inhabited

def zeros (n : Nat) : FloatArray := ⟨Array.replicate n 0.0⟩

/-- `x + w · y`. -/
def addScaled (x y : FloatArray) (w : Float) : FloatArray := Id.run do
  let mut x := x
  for i in [0:x.size] do x := x.set! i (x.get! i + w * y.get! i)
  return x

/-- The lead of seat `s`. -/
def lead (points : Array Int) (s : Nat) : Float :=
  let p (k : Nat) : Float := Float.ofInt points[k % 3]!
  p s - (p (s + 1) + p (s + 2)) / 2.0

/-- The normal equations of a deal for `k = B · P` values, `v(b, p)` in column `b · P + p`, per row: every
deal counts the same, however many line-ups were played on it. -/
def dealNormal (k np : Nat) (rows : Array Row) : Normal := Id.run do
  let mut a := zeros (k * k)
  let mut c := zeros k
  let n := (max 1 rows.size).toFloat
  for s in [0:3] do
    let mut mean := zeros k
    let mut sum := 0.0
    for r in rows do
      let col (t : Nat) : Nat := r.bidders[t % 3]! * np + r.players[t % 3]!
      let xs := #[(col s, 1.0), (col (s + 1), -0.5), (col (s + 2), -0.5)]
      let y := lead r.points s
      sum := sum + y
      for (i, v) in xs do
        mean := mean.set! i (mean.get! i + v)
        c := c.set! i (c.get! i + v * y)
        for (j, w) in xs do a := a.set! (i * k + j) (a.get! (i * k + j) + v * w)
    for i in [0:k] do
      let m := mean.get! i
      if m == 0.0 then continue
      c := c.set! i (c.get! i - m * sum / n)
      for j in [0:k] do a := a.set! (i * k + j) (a.get! (i * k + j) - m * mean.get! j / n)
  return { a := addScaled (zeros (k * k)) a (1.0 / n), c := addScaled (zeros k) c (1.0 / n) }

/--
The duels of `n` engines on a deal, for every pair `(i, j)`, `j < i`, in the order of `pairsOf`: the mean
points of the seats of `i` minus those of `j`, averaged over the line-ups with both; `Rating.notPlayed`
without any. `seats`: the engines by seat, as bidders or as players. Line-ups count the same, however
many games they have.
-/
def duels (n : Nat) (seats : Row → Array Nat) (rows : Array Row) : Array Float := Id.run do
  let mut sums := zeros (3 * n * n * n)
  let mut games := zeros (n * n * n)
  for r in rows do
    let l := seats r
    let c := (l[0]! * n + l[1]!) * n + l[2]!
    games := games.set! c (games.get! c + 1.0)
    for s in [0:3] do
      sums := sums.set! (3 * c + s) (sums.get! (3 * c + s) + Float.ofInt r.points[s]!)
  let mut total := zeros (n * n)
  let mut count := zeros (n * n)
  for c in [0:n * n * n] do
    if games.get! c == 0.0 then continue
    let l := #[c / (n * n), c / n % n, c % n]
    let points (k : Nat) : Option Float :=
      let mine := #[0, 1, 2].filter (l[·]! == k)
      if mine.isEmpty then none
      else some (mine.foldl (fun acc s => acc + sums.get! (3 * c + s)) 0.0 / (games.get! c * mine.size.toFloat))
    for i in l.toList.eraseDups do
      for j in l.toList.eraseDups do
        if j < i then
          if let (some x, some y) := (points i, points j) then
            total := total.set! (i * n + j) (total.get! (i * n + j) + x - y)
            count := count.set! (i * n + j) (count.get! (i * n + j) + 1.0)
  return (pairsOf n).map fun (i, j) =>
    if count.get! (i * n + j) == 0.0 then notPlayed else total.get! (i * n + j) / count.get! (i * n + j)
where
  pairsOf (n : Nat) : Array (Nat × Nat) := (Array.range n).flatMap fun i => (Array.range i).map (i, ·)

/-- What a deal adds to the results; its rows are not needed any more. -/
structure DealSum where
  normal : Normal
  /-- `duels` of the bidders and of the players. -/
  bidding : Array Float
  play : Array Float
deriving Inhabited

def dealSum (nb np : Nat) (rows : Array Row) : DealSum :=
  { normal := dealNormal (nb * np) np rows, bidding := duels nb (·.bidders) rows, play := duels np (·.players) rows }

/-- The value of every bidder with every player, and the influence of every deal on them. -/
structure Fit where
  values : Array Float
  influence : Array (Array Float)
deriving Inhabited

/-- The inverse of a matrix, column by column. -/
def inverse (a : Array (Array Float)) : Option (Array (Array Float)) :=
  (Array.range a.size).mapM fun j => solve a ((Array.range a.size).map fun i => if i == j then 1.0 else 0.0)

/-- Least squares with column 0 (the house agent as bidder and player) at 0; `none` if some value
is not determined by the games. -/
def fit (k : Nat) (normals : Array Normal) : Option Fit := do
  if k < 2 then none
  let a := normals.foldl (fun x d => addScaled x d.a 1.0) (zeros (k * k))
  let c := normals.foldl (fun x d => addScaled x d.c 1.0) (zeros k)
  let free := (Array.range (k - 1)).map (· + 1)
  -- the matrix is symmetric, and so is its inverse
  let inv ← inverse (free.map fun i => free.map fun j => a.get! (i * k + j))
  let apply (v : FloatArray) : Array Float :=
    #[0.0] ++ inv.map fun row => (row.zip free).foldl (fun acc (x, j) => acc + x * v.get! j) 0.0
  let values := apply c
  let influence := normals.map fun d =>
    apply <| free.foldl (init := d.c) fun r i =>
      r.set! i (d.c.get! i - (Array.range k).foldl (fun acc j => acc + d.a.get! (i * k + j) * values[j]!) 0.0)
  return { values, influence }

/-- Bidding, play and interaction from the values `v(b, p)`, one after the other. -/
def parts (nb np : Nat) (v : Array Float) : Array Float :=
  let at_ (b p : Nat) : Float := v[b * np + p]!
  let row := (Array.range nb).map fun b => mean ((Array.range np).map (at_ b))
  let col := (Array.range np).map fun p => mean ((Array.range nb).map (at_ · p))
  let all := mean row
  row.map (· - row[0]!) ++ col.map (· - col[0]!) ++
    (Array.range nb).flatMap fun b => (Array.range np).map fun p => at_ b p - row[b]! - col[p]! + all

structure Result where
  bidding : Array Rated
  play : Array Rated
  /-- By bidder and then player. -/
  interaction : Array (Array Rated)
  values : Array (Array Rated)
  /-- Copeland scores and Nash averages of the bidders and of the players. -/
  bidRanking : Ranking.Ranking
  playRanking : Ranking.Ranking
deriving Inhabited

/-- The parts of `nb` bidders and `np` players (the house agent is 0 in both) and their rankings from
every deal, with 95% intervals from `boot` replicates seeded by `seed`. -/
def rate (nb np : Nat) (deals : Array DealSum) (boot seed : Nat) : Option Result := do
  let k := nb * np
  let f ← fit k (deals.map (·.normal))
  let all (v : Array Float) : Array Float := parts nb np v ++ v
  let point := all f.values
  let reps : Array (Array Float) := Id.run do
    let mut g := Rng.ofSeed seed
    let mut out := #[]
    for _ in [0:boot] do
      let mut v := f.values
      for _ in [0:deals.size] do
        let (d, g') := g.below (max 1 deals.size)
        g := g'
        v := v.zipWith (· + ·) f.influence[d]!
      out := out.push (all v)
    return out
  let r (i : Nat) : Rated := rated point[i]! (reps.map (·[i]!))
  let grid (start : Nat) : Array (Array Rated) :=
    (Array.range nb).map fun b => (Array.range np).map fun p => r (start + b * np + p)
  let ranking (n : Nat) (part : DealSum → Array Float) : Ranking.Ranking :=
    Ranking.rank n #[{ deals := deals.size
                       pairs := ((duels.pairsOf n).mapIdx fun k (i, j) => (i, j, deals.map fun d => (part d)[k]!)).filter
                         fun (_, _, xs) => !(played xs).isEmpty }] boot seed
  return { bidRanking := ranking nb (·.bidding), playRanking := ranking np (·.play), bidding := (Array.range nb).map r, play := (Array.range np).map fun p => r (nb + p)
           interaction := grid (nb + np), values := grid (nb + np + k) }

end Skat.League.Cross
