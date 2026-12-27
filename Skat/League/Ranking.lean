import Skat.League.Rating

/-!
# Rankings from pair matches: Copeland scores and Nash averaging

The rating (`Skat.League.Rating`) is close to a participant's average lead over
the field, so a large win over a weak opponent can outweigh a loss to a strong
one. The two scores here use the same pair results, but not that average.

**Copeland score** (the main ranking). Per opponent `+1` if the 95% interval of
the pair's mean difference is above 0, `-1` if it is below 0, else 0; the score
is the sum over the opponents met. A 0 is *equal* if the interval lies within
`± equalMargin` points per seat-game, otherwise *undecided*: more deals could
still decide it. Ties are broken by the results among the tied participants
(head to head: the same score within the group, again for every group that is
still tied), then by the rating.

**Nash averaging.** The matrix of mean differences is a symmetric zero-sum game:
two players each pick a participant and one gets the lead of its pick over the
other's. The score of a participant is its expected lead against the
equilibrium mix of that game, the one of maximum entropy if there are several
(`nash`). Nobody has a positive score, and the participants in the mix have 0.
Copies of a participant share its weight, and beating a participant outside the
mix counts for nothing.

Participants that share no game type of the play league do not meet: such a pair
has no Copeland result, and Nash averaging uses the difference of the ratings,
which is what the rating model predicts for the match.

**Uncertainty.** The seeded bootstrap over deals of the ratings, with the same
resampled deals if the seed is the same: every replicate gives the mean
differences (for the intervals of the pairs) and an equilibrium of its own.
-/

namespace Skat.League.Ranking

open Rating

/-! ## Results of the pairs -/

/-- An interval within this distance of 0 (points per seat-game) shows equal strength. -/
def equalMargin : Float := 1.0

/-- The result of a pair, from the side of its first participant. -/
inductive Outcome where
  | win | loss | equal | undecided
deriving BEq, Repr, Inhabited

namespace Outcome

def name : Outcome → String
  | win => "win" | loss => "loss" | equal => "equal" | undecided => "undecided"

def score : Outcome → Int
  | win => 1 | loss => -1 | _ => 0

/-- The result from the other side. -/
def flip : Outcome → Outcome
  | win => loss | loss => win | o => o

/-- The result of a pair whose mean difference has the interval `[lo, hi]`. -/
def ofInterval (lo hi : Float) : Outcome :=
  if lo > 0.0 then win
  else if hi < 0.0 then loss
  else if -equalMargin ≤ lo && hi ≤ equalMargin then equal
  else undecided

end Outcome

/-- A pair with the interval of its mean difference, `i` minus `j`. -/
structure Lead where
  i : Nat
  j : Nat
  diff : Rated
  outcome : Outcome
deriving Inhabited, Repr

/-- The result of `a` against `b`, if they met. -/
def outcomeOf (leads : Array Lead) (a b : Nat) : Option Outcome :=
  leads.findSome? fun l =>
    if l.i == a && l.j == b then some l.outcome
    else if l.i == b && l.j == a then some l.outcome.flip
    else none

/-! ## Copeland order -/

/-- The Copeland score of `k` against the participants `group`. -/
def copeland (leads : Array Lead) (group : Array Nat) (k : Nat) : Int :=
  group.foldl (fun acc j => acc + ((outcomeOf leads k j).map Outcome.score).getD 0) 0

/--
The participants `group` from first to last: by the Copeland score within the
group, every tied part again by the score within that part, and by the rating
where that does not separate it (then by index). `fuel`: at least `group.size`,
as every step makes the groups smaller.
-/
def order (leads : Array Lead) (rating : Nat → Float) : (fuel : Nat) → (group : Array Nat) → Array Nat
  | 0, group => group
  | fuel + 1, group =>
    let score := copeland leads group
    let levels := ((group.map score).toList.eraseDups.toArray).qsort (· > ·)
    if levels.size ≤ 1 then
      group.qsort fun a b => rating a > rating b || (rating a == rating b && a < b)
    else levels.flatMap fun s => order leads rating fuel (group.filter (score · == s))

/-! ## Nash averaging -/

/-- `a p`: the expected lead of every row against the mix `p`. -/
def against (a : Array (Array Float)) (p : Array Float) : Array Float :=
  a.map fun row => (row.zip p).foldl (fun acc (x, q) => acc + x * q) 0.0

def softmax (u : Array Float) : Array Float :=
  let top := u.foldl max (u[0]?.getD 0.0)
  let e := u.map fun x => Float.exp (x - top)
  let sum := e.foldl (· + ·) 0.0
  e.map (· / sum)

def maxAbs (xs : Array Float) : Float := xs.foldl (fun m x => max m x.abs) 0.0

/--
The solution `u` of `u = a (softmax u) / t` by Newton's method from `u`, with
steps halved until the residual shrinks; `none` if it does not get there.
-/
def equilibrium (a : Array (Array Float)) (t : Float) (u : Array Float) : Option (Array Float) := Id.run do
  let n := a.size
  let residual (u lead : Array Float) : Array Float := (u.zip lead).map fun (x, y) => x - y / t
  let norm (f : Array Float) : Float := Float.sqrt (f.foldl (fun acc x => acc + x * x) 0.0)
  let mut u := u
  let mut p := softmax u
  let mut lead := against a p
  let mut f := residual u lead
  for _ in [0:100] do
    if maxAbs f < 1e-7 then return some u
    -- the Jacobian: 1 - a (diag p - p pᵀ) / t
    let jac := (List.range n).toArray.map fun i => (List.range n).toArray.map fun j =>
      (if i == j then 1.0 else 0.0) - (a[i]![j]! - lead[i]!) * p[j]! / t
    let some step := solve jac f | return none
    let size := norm f
    let mut s := 1.0
    let mut found := false
    for _ in [0:40] do
      let u' := (u.zip step).map fun (x, d) => x - s * d
      let p' := softmax u'
      let lead' := against a p'
      let f' := residual u' lead'
      if norm f' ≤ (1.0 - 1e-4 * s) * size then
        u := u'
        p := p'
        lead := lead'
        f := f'
        found := true
        break
      s := s / 2.0
    if !found then return none
  return none

/--
The maximum-entropy equilibrium of the symmetric zero-sum game `a`
(`a i j = -a j i`), as weights of the participants.

With an entropy bonus of weight `t` the game has exactly one equilibrium, the
fixed point `p = softmax (a p / t)`, and for `t → 0` it tends to the
maximum-entropy equilibrium of `a`. The fixed point is followed from a large to
a small `t` (relative to the largest entry of `a`). Newton's method cannot get
stuck on the way: `a` is antisymmetric and the derivative of `softmax` positive
semidefinite, so the eigenvalues of their product are imaginary and the Jacobian
`1 - a (diag p - p pᵀ) / t` is never singular. A participant that beats every
other one is the whole mix and needs no iteration.
-/
def nash (a : Array (Array Float)) : Array Float := Id.run do
  let n := a.size
  let idx := (List.range n).toArray
  if let some k := idx.find? fun i => idx.all fun j => i == j || a[i]![j]! > 0.0 then
    return idx.map fun i => if i == k then 1.0 else 0.0
  let top := a.foldl (fun m row => max m (maxAbs row)) 0.0
  let mut u := Array.replicate n 0.0
  if top == 0.0 then return softmax u
  let b := a.map (·.map (· / top))
  let mut t := 1.0
  for _ in [0:13] do
    let some u' := equilibrium b t u | break
    u := u'
    t := t / 3.0
  return softmax u

/-- The mean differences of the participants `who` as a matrix (row minus column); the
difference of the ratings for pairs that did not meet. -/
def leadMatrix (who : Array Nat) (pairs : Array PairMean) (ratings : Array (Option Float)) :
    Array (Array Float) :=
  let rating (k : Nat) : Float := (ratings[k]?.join).getD 0.0
  who.map fun a => who.map fun b =>
    if a == b then 0.0 else
    (pairs.findSome? fun p =>
      if p.n == 0 then none
      else if p.i == a && p.j == b then some p.mean
      else if p.i == b && p.j == a then some (-p.mean)
      else none).getD (rating a - rating b)

/-! ## The ranking -/

/-- A participant's place. -/
structure Place where
  who : Nat
  copeland : Int
  wins : Nat
  losses : Nat
  equal : Nat
  undecided : Nat
  /-- Expected lead against the equilibrium mix. -/
  nash : Rated
  /-- Share in the equilibrium mix. -/
  weight : Float
deriving Inhabited, Repr

structure Ranking where
  /-- The participants with a rating, first to last. -/
  places : Array Place
  leads : Array Lead
deriving Inhabited, Repr

/--
The ranking of `m` participants from the strata, with 95% intervals from `boot`
bootstrap replicates seeded by `seed`. Without replicates, or with a single deal
of the pair in a stratum, the bootstrap shows no spread: the pair is undecided.
-/
def rank (m : Nat) (strata : Array Stratum) (boot seed : Nat) : Ranking := Id.run do
  let pairs := pairMeans strata
  let ratings := fit m pairs
  let who := (List.range m).toArray.filter fun k => (ratings[k]?.join).isSome
  let a := leadMatrix who pairs ratings
  let mix := nash a
  let point := against a mix
  let mut diffs : Array (Array Float) := Array.replicate pairs.size #[]
  let mut scores : Array (Array Float) := Array.replicate who.size #[]
  let mut g := Rng.ofSeed seed
  for _ in [0:boot] do
    let (s, g') := resample strata g
    g := g'
    let ps := pairMeans s
    diffs := (diffs.zip ps).map fun (xs, p) => if p.n == 0 then xs else xs.push p.mean
    let b := leadMatrix who ps (fit m ps)
    scores := (scores.zip (against b (nash b))).map fun (xs, x) => xs.push x
  let spread (p : PairMean) : Bool := boot > 0 && strata.all fun s =>
    s.pairs.all fun (i, j, ds) => i != p.i || j != p.j || (played ds).size ≥ 2
  let leads := (pairs.zip diffs).map fun (p, xs) =>
    let diff := rated p.mean xs
    { i := p.i, j := p.j, diff
      outcome := if spread p then .ofInterval diff.lo diff.hi else .undecided : Lead }
  let places := (order leads (fun k => (ratings[k]?.join).getD 0.0) who.size who).map fun k =>
    let count (o : Outcome) : Nat := (who.filter fun j => outcomeOf leads k j == some o).size
    let pos := (who.findIdx? (· == k)).getD 0
    { who := k, copeland := copeland leads who k, wins := count .win, losses := count .loss
      equal := count .equal, undecided := count .undecided
      nash := rated point[pos]! scores[pos]!, weight := mix[pos]! : Place }
  return { places, leads }

end Skat.League.Ranking
