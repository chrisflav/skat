import Skat.League.Rating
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

/-- The normal equations of a deal for `k = B · P` values, `v(b, p)` in column `b · P + p`. -/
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
  return { a, c }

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
def fit (k np : Nat) (deals : Array (Array Row)) : Option Fit := do
  if k < 2 then none
  let normals := deals.map (dealNormal k np)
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
deriving Inhabited

/-- The parts of `nb` bidders and `np` players (the house agent is 0 in both) from the rows of
every deal, with 95% intervals from `boot` replicates seeded by `seed`. -/
def rate (nb np : Nat) (deals : Array (Array Row)) (boot seed : Nat) : Option Result := do
  let k := nb * np
  let f ← fit k np deals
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
  return { bidding := (Array.range nb).map r, play := (Array.range np).map fun p => r (nb + p)
           interaction := grid (nb + np), values := grid (nb + np + k) }

end Skat.League.Cross
