-- BaseballVerify.Proofs.RunnerConservation
--
-- Base-rule theorems: no runner vanishes, each hit scores exactly the right
-- runners, and walks only move forced runners.
--
-- Proof strategy: destructure the bases and case-split on the three occupied
-- slots (8 cases), then let simp close each one.

import BaseballVerify.Transitions
import BaseballVerify.Proofs.ScoringCorrectness

namespace BaseballVerify

-- ---------------------------------------------------------------------------
-- Conservation
-- ---------------------------------------------------------------------------

-- Runners on first to third before, plus the batter, equal runners on first to
-- third after, plus the runners who scored.
def Conserves (rule : Option Player → BasesState → BaseResult) : Prop :=
  ∀ (p : Player) (b : BasesState),
    occupiedCount b + 1 = occupiedCount (rule (some p) b).1 + (rule (some p) b).2.length

theorem forcedBases_conserves : Conserves forcedBases := by
  intro p b
  obtain ⟨f, s, t, h⟩ := b
  cases f <;> cases s <;> cases t <;> simp [forcedBases, scoring, occupiedCount]

theorem oneBaseAdvance_conserves : Conserves oneBaseAdvance := by
  intro p b
  obtain ⟨f, s, t, h⟩ := b
  cases f <;> cases s <;> cases t <;> simp [oneBaseAdvance, scoring, occupiedCount]

theorem singleBases_conserves : Conserves singleBases := by
  intro p b
  obtain ⟨f, s, t, h⟩ := b
  cases f <;> cases s <;> cases t <;> simp [singleBases, scoring, occupiedCount]

theorem doubleBases_conserves : Conserves doubleBases := by
  intro p b
  obtain ⟨f, s, t, h⟩ := b
  cases f <;> cases s <;> cases t <;> simp [doubleBases, scoring, occupiedCount]

theorem tripleBases_conserves : Conserves tripleBases := by
  intro p b
  obtain ⟨f, s, t, h⟩ := b
  cases f <;> cases s <;> cases t <;> simp [tripleBases, scoring, occupiedCount]

-- ---------------------------------------------------------------------------
-- Exact scoring per rule
-- ---------------------------------------------------------------------------

-- A single scores the runners from second and third.
theorem singleBases_scores (batter : Option Player) (b : BasesState) :
    (singleBases batter b).2.length =
      (if b.second.isSome then 1 else 0) + (if b.third.isSome then 1 else 0) := by
  obtain ⟨f, s, t, h⟩ := b
  cases s <;> cases t <;> simp [singleBases, scoring]

-- A double scores the runners from second and third.
theorem doubleBases_scores (batter : Option Player) (b : BasesState) :
    (doubleBases batter b).2.length =
      (if b.second.isSome then 1 else 0) + (if b.third.isSome then 1 else 0) := by
  obtain ⟨f, s, t, h⟩ := b
  cases s <;> cases t <;> simp [doubleBases, scoring]

-- A triple scores every runner on base.
theorem tripleBases_scores (batter : Option Player) (b : BasesState) :
    (tripleBases batter b).2.length = occupiedCount b := by
  obtain ⟨f, s, t, h⟩ := b
  cases f <;> cases s <;> cases t <;> simp [tripleBases, scoring, occupiedCount]

-- A fielding error scores only the runner from third.
theorem oneBaseAdvance_scores (batter : Option Player) (b : BasesState) :
    (oneBaseAdvance batter b).2.length = if b.third.isSome then 1 else 0 := by
  obtain ⟨f, s, t, h⟩ := b
  cases t <;> simp [oneBaseAdvance, scoring]

-- ---------------------------------------------------------------------------
-- Walks move only forced runners
-- ---------------------------------------------------------------------------

-- With first base empty, a walk leaves second and third alone and scores nobody.
theorem forcedBases_first_empty (batter : Option Player) (b : BasesState)
    (hf : b.first = none) :
    (forcedBases batter b).1.second = b.second ∧
    (forcedBases batter b).1.third = b.third ∧
    (forcedBases batter b).2 = [] := by
  obtain ⟨f, s, t, h⟩ := b
  simp at hf
  subst hf
  simp [forcedBases, scoring]

-- A walk scores exactly one run when the bases are loaded, and none otherwise.
theorem forcedBases_scores (batter : Option Player) (b : BasesState) :
    (forcedBases batter b).2.length =
      if b.first.isSome ∧ b.second.isSome ∧ b.third.isSome then 1 else 0 := by
  obtain ⟨f, s, t, h⟩ := b
  cases f <;> cases s <;> cases t <;> simp [forcedBases, scoring]

-- ---------------------------------------------------------------------------
-- Transition-level corollary
-- ---------------------------------------------------------------------------

-- A triple in the top half adds every runner on base to the away score.
theorem triple_scores_all_runners_top (gs : GameState) (h : gs.halfInning = .Top) :
    (runHitTriple gs).awayScore = gs.awayScore + occupiedCount gs.bases := by
  rw [runHitTriple, reachBase_scores_top _ _ h, tripleBases_scores]

end BaseballVerify
