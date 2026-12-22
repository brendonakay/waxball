-- BaseballVerify.Transitions
--
-- Pure, deterministic state transition functions extracted from the Haskell
-- StateT GameState IO monad stack. Each function here is the "pure core" of
-- its Haskell counterpart — identical logic, but GameState -> GameState
-- instead of Game ().
--
-- Haskell reference: functions of the same name in src/WaxBall/Game.hs.

import BaseballVerify.Model

namespace BaseballVerify

-- ---------------------------------------------------------------------------
-- Pitch type (used only in pitchBallOrStrike)
-- ---------------------------------------------------------------------------

inductive Pitch | Ball | Strike deriving Repr, DecidableEq

-- Mirrors Haskell's pitchBallOrStrike.
-- Even n → Ball, odd n → Strike.
def pitchBallOrStrike (n : Nat) : Pitch :=
  if n % 2 = 0 then .Ball else .Strike

-- ---------------------------------------------------------------------------
-- Count modifiers
-- ---------------------------------------------------------------------------

-- Mirrors addBall.  Does NOT call checkBalls — keep pure.
def addBall (gs : GameState) : GameState :=
  { gs with balls := gs.balls + 1 }

-- Mirrors addStrike.  Does NOT call checkStrikes — keep pure.
def addStrike (gs : GameState) : GameState :=
  { gs with strikes := gs.strikes + 1 }

-- Mirrors addOut.  Does NOT call checkOuts — keep pure.
def addOut (gs : GameState) : GameState :=
  { gs with outs := gs.outs + 1 }

-- Mirrors clearBalls.
def clearBalls (gs : GameState) : GameState :=
  { gs with balls := 0 }

-- Mirrors clearStrikes.
def clearStrikes (gs : GameState) : GameState :=
  { gs with strikes := 0 }

-- ---------------------------------------------------------------------------
-- Scoring
-- ---------------------------------------------------------------------------

-- Mirrors addRun.
-- Top half → away team scores; Bottom half → home team scores.
def addRun (hi : HalfInning) (gs : GameState) : GameState :=
  match hi with
  | .Top    => { gs with awayScore := gs.awayScore + 1 }
  | .Bottom => { gs with homeScore := gs.homeScore + 1 }

-- Number of runners occupying first, second, or third.
-- Used in homeRun scoring correctness theorem.
def occupiedCount (b : BasesState) : Nat :=
  (if b.first.isSome  then 1 else 0) +
  (if b.second.isSome then 1 else 0) +
  (if b.third.isSome  then 1 else 0)

-- ---------------------------------------------------------------------------
-- Hit action transitions (pure cores of runHit* from Game.hs)
-- ---------------------------------------------------------------------------

-- Mirrors runHomeRun.
-- Clears all bases, scores 1 run per runner + the batter.
-- NOTE: We model the multi-addRun loop as a single addition of occupiedCount+1
-- for the purpose of proving scoring correctness.
def runHomeRun (gs : GameState) : GameState :=
  let b       := gs.bases
  let runCount := 1 + occupiedCount b
  let hi      := gs.halfInning
  let cleared := { gs with bases := emptyBases }
  match hi with
  | .Top    => { cleared with awayScore := cleared.awayScore + runCount
                              strikes   := 0
                              balls     := 0 }
  | .Bottom => { cleared with homeScore := cleared.homeScore + runCount
                              strikes   := 0
                              balls     := 0 }

-- Bases after a play, and the runners who scored on it, lead runner first.
abbrev BaseResult := BasesState × List Player

-- Mirrors scoring: the lead scorer stays in the home slot for the viewer.
def scoring (b : BasesState) (runners : List (Option Player)) : BaseResult :=
  let scored := runners.filterMap id
  ({ b with home := scored.head? }, scored)

-- Mirrors forcedBases (walk, hit by pitch): only forced runners move.
def forcedBases (batter : Option Player) (b : BasesState) : BaseResult :=
  match b.first, b.second with
  | none, _ => scoring { b with first := batter } []
  | some r1, none => scoring { b with first := batter, second := some r1 } []
  | some r1, some r2 =>
    scoring { first := batter, second := some r1, third := some r2, home := none } [b.third]

-- Mirrors oneBaseAdvance (fielding error): every runner moves up one base.
def oneBaseAdvance (batter : Option Player) (b : BasesState) : BaseResult :=
  scoring { first := batter, second := b.first, third := b.second, home := none } [b.third]

def singleBases (batter : Option Player) (b : BasesState) : BaseResult :=
  scoring { first := batter, second := b.first, third := none, home := none } [b.third, b.second]

def doubleBases (batter : Option Player) (b : BasesState) : BaseResult :=
  scoring { first := none, second := batter, third := b.first, home := none } [b.third, b.second]

def tripleBases (batter : Option Player) (b : BasesState) : BaseResult :=
  scoring { first := none, second := none, third := batter, home := none }
    [b.third, b.second, b.first]

-- Mirrors reachBase, minus batterUp: apply the rule, score the runners for the
-- batting team, clear the count.
def reachBase (rule : Option Player → BasesState → BaseResult) (gs : GameState) : GameState :=
  let result := rule gs.currentBatter gs.bases
  let runs := result.2.length
  let scored := match gs.halfInning with
    | .Top    => { gs with awayScore := gs.awayScore + runs }
    | .Bottom => { gs with homeScore := gs.homeScore + runs }
  { scored with bases := result.1, strikes := 0, balls := 0 }

def runHitSingle : GameState → GameState := reachBase singleBases

def runHitDouble : GameState → GameState := reachBase doubleBases

def runHitTriple : GameState → GameState := reachBase tripleBases

def runWalk : GameState → GameState := reachBase forcedBases

def runFieldingError : GameState → GameState := reachBase oneBaseAdvance

-- ---------------------------------------------------------------------------
-- Half-inning transitions (pure core of nextHalfInning)
-- ---------------------------------------------------------------------------

-- Top → Bottom: reset outs/balls/bases, change half-inning.
def nextHalfInningFromTop (gs : GameState) : GameState :=
  { gs with halfInning    := .Bottom
            outs          := 0
            balls         := 0
            bases         := emptyBases
            currentBatter := none }

-- Bottom → Top of next inning: increment inning, reset counts.
-- Models the two identical branches in Haskell (tie and normal continuation).
def nextHalfInningFromBottom (gs : GameState) : GameState :=
  { gs with halfInning    := .Top
            inning        := gs.inning + 1
            outs          := 0
            balls         := 0
            bases         := emptyBases
            currentBatter := none }

-- ---------------------------------------------------------------------------
-- Game-over predicate
-- ---------------------------------------------------------------------------

-- A game ends only in the bottom half of inning ≥ 9. The home team always bats
-- in the bottom of the 9th unless it is already ahead (clinched). With inning ≥ 9
-- and halfInning Bottom: home leading → home wins (walk-off / clinch); away
-- leading at 3 outs → home half complete, away wins. A tie is never game over
-- (extra innings).
def isGameOver (gs : GameState) : Bool :=
  let homeWinning := gs.homeScore > gs.awayScore
  let awayWinning := gs.awayScore > gs.homeScore
  gs.inning ≥ 9 && gs.halfInning == .Bottom &&
    (homeWinning || (gs.outs == 3 && awayWinning))

end BaseballVerify
