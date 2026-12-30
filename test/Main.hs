-- test/Main.hs
--
-- Property-based tests bridging the Lean formal specification to the Haskell
-- implementation. Each QuickCheck property here corresponds to a theorem
-- proved in lean/BaseballVerify/Proofs/.
--
-- The spec gap: Lean proofs verify properties of the Lean *model*. These tests
-- verify the same properties hold on the actual Haskell *implementation*, so
-- that a divergence between model and code is caught at test time.

module Main where

import Control.Monad (when)
import Control.Monad.State (runStateT)
import Data.List (nub)
import DiffTest (runDiffTests)
import System.Directory (doesFileExist)
import Test.Hspec
import Test.QuickCheck
import WaxBall.Game
import WaxBall.League (Matchup (..), schedule, seasonRounds)

-- | Run a Game action from the given state, returning only the resulting state.
execGame :: GameState -> Game a -> IO GameState
execGame gs action = snd <$> runStateT action gs

noRepeats :: [Int] -> Bool
noRepeats xs = length (nub xs) == length xs

-- Arbitrary instances ---------------------------------------------------------

instance Arbitrary HalfInning where
  arbitrary = elements [Top, Bottom]

instance Arbitrary Player where
  arbitrary =
    Player
      <$> arbitrary
      <*> arbitrary
      <*> choose (0.150, 0.400)
      <*> choose (0.200, 0.500)
      <*> choose (0.300, 0.700)
      <*> pure Nothing

instance Arbitrary BasesState where
  arbitrary =
    BasesState
      <$> arbitrary
      <*> arbitrary
      <*> arbitrary
      <*> arbitrary

-- | A GameState with count fields below their check-trigger thresholds:
--   balls ∈ {0,1,2}   — addBall will not trigger a walk (fires at 4)
--   strikes ∈ {0,1}   — addStrike will not trigger a strikeout (fires at 3)
--   outs ∈ {0,1}      — addOut will not trigger a half-inning change (fires at 3)
--
-- This lets us test the pure increment invariants in isolation, mirroring
-- the pure-core functions in the Lean model.
newtype SafeCountState = SafeCountState GameState
  deriving (Show)

instance Arbitrary SafeCountState where
  arbitrary = do
    inn <- choose (1, 12)
    hi <- arbitrary
    hs <- getNonNegative <$> arbitrary
    as' <- getNonNegative <$> arbitrary
    o <- choose (0, 1)
    b <- choose (0, 2)
    s <- choose (0, 1)
    return $
      SafeCountState $
        newGameState
          { inning = inn,
            halfInning = hi,
            homeScore = hs,
            awayScore = as',
            outs = o,
            balls = b,
            strikes = s
          }

-- Tests -----------------------------------------------------------------------

-- Path to the Lean DiffTest oracle.
-- Build with: nix build .#difftest  (produces result/bin/DiffTest)
leanBin :: FilePath
leanBin = "result/bin/DiffTest"

main :: IO ()
main = hspec $ do
  -- -------------------------------------------------------------------------
  -- addBall invariants
  -- Mirrors: CountInvariants.addBall_increments, addBall_preserves_outs, etc.
  -- -------------------------------------------------------------------------
  describe "addBall (balls ≤ 2, no walk triggered)" $ do
    it "increments balls by 1" $
      property $
        \(SafeCountState gs) -> ioProperty $ do
          gs' <- execGame gs addBall
          return $ balls gs' == balls gs + 1

    it "preserves outs" $
      property $
        \(SafeCountState gs) -> ioProperty $ do
          gs' <- execGame gs addBall
          return $ outs gs' == outs gs

    it "preserves strikes" $
      property $
        \(SafeCountState gs) -> ioProperty $ do
          gs' <- execGame gs addBall
          return $ strikes gs' == strikes gs

    it "preserves homeScore" $
      property $
        \(SafeCountState gs) -> ioProperty $ do
          gs' <- execGame gs addBall
          return $ homeScore gs' == homeScore gs

    it "preserves awayScore" $
      property $
        \(SafeCountState gs) -> ioProperty $ do
          gs' <- execGame gs addBall
          return $ awayScore gs' == awayScore gs

  -- -------------------------------------------------------------------------
  -- addStrike invariants
  -- Mirrors: CountInvariants.addStrike_increments, addStrike_preserves_*, etc.
  -- -------------------------------------------------------------------------
  describe "addStrike (strikes ≤ 1, no strikeout triggered)" $ do
    it "increments strikes by 1" $
      property $
        \(SafeCountState gs) -> ioProperty $ do
          gs' <- execGame gs addStrike
          return $ strikes gs' == strikes gs + 1

    it "preserves outs" $
      property $
        \(SafeCountState gs) -> ioProperty $ do
          gs' <- execGame gs addStrike
          return $ outs gs' == outs gs

    it "preserves balls" $
      property $
        \(SafeCountState gs) -> ioProperty $ do
          gs' <- execGame gs addStrike
          return $ balls gs' == balls gs

  -- -------------------------------------------------------------------------
  -- addOut invariants
  -- Mirrors: CountInvariants.addOut_increments, addOut_preserves_*, etc.
  -- -------------------------------------------------------------------------
  describe "addOut (outs ≤ 1, no half-inning change triggered)" $ do
    it "increments outs by 1" $
      property $
        \(SafeCountState gs) -> ioProperty $ do
          gs' <- execGame gs addOut
          return $ outs gs' == outs gs + 1

    it "preserves balls" $
      property $
        \(SafeCountState gs) -> ioProperty $ do
          gs' <- execGame gs addOut
          return $ balls gs' == balls gs

    it "preserves strikes" $
      property $
        \(SafeCountState gs) -> ioProperty $ do
          gs' <- execGame gs addOut
          return $ strikes gs' == strikes gs

  -- -------------------------------------------------------------------------
  -- isGameOver
  -- Mirrors: GameTermination proofs
  -- -------------------------------------------------------------------------
  describe "isGameOver" $ do
    it "home wins: inning >= 9, Bottom, homeScore > awayScore" $
      isGameOver (newGameState {inning = 9, halfInning = Bottom, homeScore = 5, awayScore = 3})
        `shouldBe` True

    -- Regression (bug fix): the away team leading in the TOP of the 9th must NOT
    -- end the game — the home team still gets to bat in the bottom half. A game
    -- can only end in a bottom half.
    it "not over: inning >= 9, Top, away winning (home still bats in bottom)" $
      isGameOver (newGameState {inning = 9, halfInning = Top, awayScore = 5, homeScore = 3})
        `shouldBe` False

    -- Away leads after a *completed* bottom half (3 outs) → the home team failed
    -- to answer, so the away team wins.
    it "away wins: inning >= 9, Bottom, away winning, 3 outs (home half complete)" $
      isGameOver (newGameState {inning = 9, halfInning = Bottom, awayScore = 5, homeScore = 3, outs = 3})
        `shouldBe` True

    it "not over: tie game inning 9 Bottom" $
      isGameOver (newGameState {inning = 9, halfInning = Bottom, homeScore = 3, awayScore = 3})
        `shouldBe` False

    it "not over: inning 8 even if home winning" $
      isGameOver (newGameState {inning = 8, halfInning = Bottom, homeScore = 5, awayScore = 3})
        `shouldBe` False

    -- Mid-bottom-9 with away still ahead (outs < 3): the home team is still
    -- batting, so the game is not yet over.
    it "not over: inning 9 Bottom away winning, outs < 3 (home still batting)" $
      isGameOver (newGameState {inning = 9, halfInning = Bottom, awayScore = 5, homeScore = 3})
        `shouldBe` False

  -- -------------------------------------------------------------------------
  -- nextHalfInning regression: away wins at end of bottom of inning >= 9
  --
  -- Bug: the away-winning case fell through to the "advance inning" branch,
  -- incorrectly advancing to inning 10 instead of ending the game.
  -- Fix: added an explicit `return ()` for inning >= 9 && awayWinning.
  -- -------------------------------------------------------------------------
  describe "nextHalfInning regression: away wins at bottom of inning >= 9" $ do
    let awayWinsInNinth =
          newGameState
            { inning = 9,
              halfInning = Bottom,
              awayScore = 5,
              homeScore = 3,
              outs = 2 -- addOut pushes to 3, triggering checkOuts → nextHalfInning
            }

    it "does not advance the inning" $ do
      gs' <- execGame awayWinsInNinth addOut
      inning gs' `shouldBe` 9

    it "does not change halfInning to Top" $ do
      gs' <- execGame awayWinsInNinth addOut
      halfInning gs' `shouldBe` Bottom

    it "also works for extra innings (inning > 9)" $ do
      let extraInnings = awayWinsInNinth {inning = 11, awayScore = 7, homeScore = 6}
      gs' <- execGame extraInnings addOut
      inning gs' `shouldBe` 11

  -- -------------------------------------------------------------------------
  -- Strikeout: a third called strike must retire the batter — record an out,
  -- clear the count, and bring up the next batter. Regression for the bug where
  -- the strikeout victim stayed at the plate with the count stuck at 3 strikes.
  -- -------------------------------------------------------------------------
  describe "strikeout (third called strike)" $ do
    let mkPlayer n = Player ("P" ++ show n) n 0.25 0.300 0.400 Nothing
        lineup = [mkPlayer 1, mkPlayer 2, mkPlayer 3]
        -- A distinct batter (P9) is at the plate with two strikes; the lineup
        -- head (P1) is the next batter due up.
        twoStrikes =
          newGameState
            { awayBatting = lineup,
              halfInning = Top,
              currentBatter = Just (mkPlayer 9),
              strikes = 2,
              balls = 1,
              outs = 0
            }

    it "records an out" $ do
      gs' <- execGame twoStrikes (executeStrikeAction CalledStrike)
      outs gs' `shouldBe` 1

    it "clears the ball/strike count" $ do
      gs' <- execGame twoStrikes (executeStrikeAction CalledStrike)
      (balls gs', strikes gs') `shouldBe` (0, 0)

    it "brings up the next batter (retires the strikeout victim)" $ do
      gs' <- execGame twoStrikes (executeStrikeAction CalledStrike)
      currentBatter gs' `shouldBe` Just (mkPlayer 1)

    it "a first or second called strike just adds to the count (no out)" $ do
      gs' <- execGame (twoStrikes {strikes = 0}) (executeStrikeAction CalledStrike)
      (strikes gs', outs gs', currentBatter gs') `shouldBe` (1, 0, Just (mkPlayer 9))

  -- -------------------------------------------------------------------------
  -- Base running: every runner is either placed or scored, and walks only move
  -- forced runners.
  -- -------------------------------------------------------------------------
  describe "base running" $ do
    let mkPlayer n = Player ("P" ++ show n) n 0.25 0.300 0.400 Nothing
        [r1, r2, r3, batter] = map mkPlayer [1, 2, 3, 9]
        atBat b =
          newGameState
            { awayBatting = [mkPlayer 4, mkPlayer 5],
              halfInning = Top,
              currentBatter = Just batter,
              bases = b
            }
        loaded = BasesState (Just r1) (Just r2) (Just r3) Nothing
        cornersOnly = BasesState (Just r1) Nothing (Just r3) Nothing
        onBases gs = (first (bases gs), second (bases gs), third (bases gs))

    it "a single scores runners from second and third" $ do
      gs' <- execGame (atBat loaded) (executeStrikeAction HitSingle)
      (awayScore gs', onBases gs') `shouldBe` (2, (Just batter, Just r1, Nothing))

    it "a double scores runners from second and third" $ do
      gs' <- execGame (atBat loaded) (executeStrikeAction HitDouble)
      (awayScore gs', onBases gs') `shouldBe` (2, (Nothing, Just batter, Just r1))

    it "a triple clears the bases" $ do
      gs' <- execGame (atBat loaded) (executeStrikeAction HitTriple)
      (awayScore gs', onBases gs') `shouldBe` (3, (Nothing, Nothing, Just batter))

    it "a fielding error moves every runner up one base" $ do
      gs' <- execGame (atBat loaded) (executeStrikeAction FieldingError)
      (awayScore gs', onBases gs') `shouldBe` (1, (Just batter, Just r1, Just r2))

    it "hit by pitch with runners on the corners leaves third unforced" $ do
      gs' <- execGame (atBat cornersOnly) (executeStrikeAction HitByPitch)
      (awayScore gs', onBases gs') `shouldBe` (0, (Just batter, Just r1, Just r3))

    it "hit by pitch with the bases loaded forces in a run" $ do
      gs' <- execGame (atBat loaded) (executeStrikeAction HitByPitch)
      (awayScore gs', onBases gs') `shouldBe` (1, (Just batter, Just r1, Just r2))

    it "the lead scorer is shown in the home slot" $ do
      gs' <- execGame (atBat loaded) (executeStrikeAction HitDouble)
      home (bases gs') `shouldBe` Just r3

    it "a walk off the contact roll forces in a run with the bases loaded" $ do
      gs' <- execGame (atBat loaded) (executeStrikeAction Walk)
      (awayScore gs', onBases gs') `shouldBe` (1, (Just batter, Just r1, Just r2))

  describe "contact roll" $ do
    let die = choose (1, 6)
        unit = choose (0.0, 1.0)
        pitcher = Player "Ace" 1 0.1 0.12 0.15 (Just 3.0)

    it "higher OBP never turns an on-base result into an out" $
      property $ \batter -> forAll die $ \d1 -> forAll die $ \d2 -> forAll unit $ \roll -> forAll (choose (0.0, 0.2)) $ \extra ->
        let better = batter {onBasePercentage = onBasePercentage batter + extra}
         in plateOutcome batter pitcher d1 d2 roll /= ContactOut ==>
              plateOutcome better pitcher d1 d2 roll /= ContactOut

    it "OBP never changes whether a roll is a hit" $
      property $ \batter -> forAll die $ \d1 -> forAll die $ \d2 -> forAll unit $ \roll -> forAll (choose (0.0, 0.5)) $ \obp ->
        let hit b = plateOutcome b pitcher d1 d2 roll == ContactHit
         in hit batter === hit (batter {onBasePercentage = obp})

    it "a .260 / .360 batter walks on rolls between the two thresholds" $
      let batter = Player "Eye" 2 0.260 0.360 0.400 Nothing
          neutral = pitcher {era = Nothing}
       in [plateOutcome batter neutral 6 6 r | r <- [0.25, 0.30, 0.37]]
            `shouldBe` [ContactHit, ContactWalk, ContactOut]

  describe "hit type" $ do
    it "higher SLG never lowers the extra-base share" $
      property $ \batter -> forAll (choose (0.0, 0.3)) $ \extra ->
        extraBaseShare batter <= extraBaseShare (batter {sluggingPercentage = sluggingPercentage batter + extra})

    it "the extra-base share stays between 5% and 80%" $
      property $
        \batter -> let x = extraBaseShare batter in x >= 0.05 && x <= 0.80

    it "rolls past the single cut are extra-base hits" $
      property $ \batter -> forAll (choose (2, 12)) $ \diceSum -> forAll (choose (0.0, 1.0)) $ \roll ->
        (hitTypeFor batter diceSum roll == HitSingle) === (roll <= 1 - extraBaseShare batter)

    it "power hitters get more extra-base hits" $
      map (\slg -> extraBaseShare (Player "B" 3 0.260 0.330 slg Nothing)) [0.300, 0.420, 0.550]
        `shouldSatisfy` (\xs -> and (zipWith (<) xs (drop 1 xs)))

  describe "league schedule" $ do
    it "needs at least two teams" $
      schedule [1] `shouldBe` []

    it "lasts the full season" $
      length (schedule [1, 2, 3, 4]) `shouldBe` seasonRounds

    it "alternates home and away for two teams" $
      map (map matchHome) (take 2 (schedule [1, 2])) `shouldBe` [[1], [2]]

    it "plays every team at most once per round" $
      property $ \(Positive n) ->
        let ids = [1 .. min 12 n + 1]
         in all (noRepeats . concatMap (\m -> [matchHome m, matchAway m])) (schedule ids)

    it "gives one team a bye per round when the count is odd" $
      map length (schedule [1, 2, 3]) `shouldBe` replicate seasonRounds 1

  -- -------------------------------------------------------------------------
  -- Differential Random Testing (Lean reference oracle)
  -- Skipped automatically when the Lean binary is not present.
  -- Build it first: cd lean && lake build DiffTest
  -- -------------------------------------------------------------------------
  leanBinExists <- runIO $ doesFileExist leanBin
  when leanBinExists $
    runDiffTests leanBin
