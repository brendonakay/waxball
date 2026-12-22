# Plan: Bring the Lean Base-Running Model in Line with the Fixed Engine

## Context

Commit `f75244a` fixed base running in `src/WaxBall/Game.hs`. The Lean model in
`lean/BaseballVerify/Transitions.lean` still mirrors the old behaviour, and
`Proofs/BaseConstraints.lean` proves properties of that old behaviour (for
example, that a double leaves the runner from third nowhere). The model and
the code no longer describe the same game.

The differential tests do not catch this. `test/DiffTest.hs` only compares the
count functions, because the Haskell `runHit*` functions also call `batterUp`,
which the Lean model does not cover.

## New Haskell rules (reference)

Each rule is a pure function `Maybe Player -> BasesState -> (BasesState, [Player])`
returning the new bases and the runners who scored, lead runner first. The lead
scorer is also left in the `home` slot for the viewer.

| Rule             | Used by              | Bases after            | Scores        |
|------------------|----------------------|------------------------|---------------|
| `forcedBases`    | walk, hit by pitch   | only forced runners move | 3rd, only if loaded |
| `oneBaseAdvance` | fielding error       | B, 1st, 2nd            | 3rd           |
| `singleBases`    | single               | B, 1st, -              | 3rd, 2nd      |
| `doubleBases`    | double               | -, B, 1st              | 3rd, 2nd      |
| `tripleBases`    | triple               | -, -, B                | 3rd, 2nd, 1st |

`reachBase` applies a rule, adds one run per scorer for the batting team,
clears the count and calls `batterUp`.

## Part 1: Lean model (`Transitions.lean`)

- Add `BaseResult := BasesState × List Player` and a `scoring` helper.
- Add the five rules, mirroring the Haskell definitions one to one.
- Rewrite `runHitSingle`, `runHitDouble` and `runHitTriple` as: apply the
  rule, add `scored.length` runs to the batting team, clear balls and strikes.
- Add `runWalk` (forced) and `runFieldingError` the same way.
- Replace the stale `Game.hs:NNN` line references in comments with function
  names, so they stop drifting.

## Part 2: Proofs

Update `Proofs/BaseConstraints.lean` to the new placements:
- single: batter on 1st, runner from 1st on 2nd, third empty
- double: batter on 2nd, runner from 1st on 3rd, first empty
- triple: bases empty apart from the batter on 3rd

Add `Proofs/RunnerConservation.lean`. For every rule, with the batter present:
- **Conservation:** runners on 1st to 3rd before, plus the batter, equals runners
  on 1st to 3rd after, plus the number who scored. No runner can vanish again.
- **Exact scoring:** single and double score the runners from 2nd and 3rd;
  triple scores `occupiedCount`; error scores the runner from 3rd.
- **Forced only:** with 1st empty, `forcedBases` leaves 2nd and 3rd unchanged
  and scores nobody; it scores exactly one run only when the bases are loaded.

Extend `Proofs/ScoringCorrectness.lean`: each `runHit*`, `runWalk` and
`runFieldingError` adds `scored.length` to the batting team and leaves the
other team's score alone, as the existing home-run theorems do.

All proofs use the existing tactic set (`simp`, `cases`, `omega`) with a case
split on the three bases (8 cases). No `sorry` in the final build.

## Part 3: Differential testing

- Export the five pure rules from `WaxBall.Game`.
- Add oracle commands to `lean/DiffTest/Main.lean`: `forced-bases`,
  `one-base-advance`, `single-bases`, `double-bases`, `triple-bases`. Input is
  `{batter, bases}` JSON; output is the new bases plus the scorers' names.
- Add matching checks to `test/DiffTest.hs`, using random `BasesState` values
  (all 8 occupancy patterns, plus random players).
- Update the existing `run-hit-*` oracle commands to the new definitions.

## Out of scope

- `batterUp` and batting-order rotation.
- What happens when a scoring play ends the game mid-play (walk-off timing).
- The random parts: `getPlayerStrikeAction`, `determineHitType`, `determineOutType`.

## Verification

1. `lake build` inside `lean/` passes, with no `sorry`.
2. `nix build .#difftest` builds the oracle at `result/bin/DiffTest`.
3. `cabal test` passes and its log shows the differential tests actually ran.
   They are skipped when the binary is missing, which happened for `f75244a`.
4. Ormolu on the changed Haskell files.
