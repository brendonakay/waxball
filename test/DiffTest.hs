-- test/DiffTest.hs
--
-- Differential Random Testing (DRT) driver.
--
-- Generates random GameState values, sends them to the Lean reference
-- executable via stdin/stdout JSON, and compares the Lean output with the
-- Haskell implementation's output.  Any divergence is reported as a test
-- failure with the counterexample state.
--
-- The Lean executable is invoked once per transition function, processing
-- all N test inputs in a single subprocess invocation (streaming mode),
-- which avoids per-test subprocess startup cost.
--
-- Tests are skipped (not failed) if the Lean binary is absent.

module DiffTest (runDiffTests) where

import Control.Monad (unless)
import Control.Monad.State (runStateT)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString.Lazy.Char8 as BLC
import System.Process (readProcess)
import Test.Hspec
import Test.QuickCheck
import WaxBall.Game

-- ---------------------------------------------------------------------------
-- Run a Game action from an initial state (pure-ish: modify only)
-- ---------------------------------------------------------------------------

execGame :: GameState -> Game a -> IO GameState
execGame gs action = snd <$> runStateT action gs

-- ---------------------------------------------------------------------------
-- Snapshot: fields the Lean model tracks, used for comparison
-- ---------------------------------------------------------------------------

data Snap = Snap
  { sInning :: Int,
    sHalfInning :: HalfInning,
    sHomeScore :: Int,
    sAwayScore :: Int,
    sOuts :: Int,
    sBalls :: Int,
    sStrikes :: Int
  }
  deriving (Eq)

instance Show Snap where
  show s =
    "{ inning="
      ++ show (sInning s)
      ++ ", half="
      ++ show (sHalfInning s)
      ++ ", home="
      ++ show (sHomeScore s)
      ++ ", away="
      ++ show (sAwayScore s)
      ++ ", outs="
      ++ show (sOuts s)
      ++ ", balls="
      ++ show (sBalls s)
      ++ ", strikes="
      ++ show (sStrikes s)
      ++ " }"

snap :: GameState -> Snap
snap gs =
  Snap
    { sInning = inning gs,
      sHalfInning = halfInning gs,
      sHomeScore = homeScore gs,
      sAwayScore = awayScore gs,
      sOuts = outs gs,
      sBalls = balls gs,
      sStrikes = strikes gs
    }

-- ---------------------------------------------------------------------------
-- Subprocess I/O
-- ---------------------------------------------------------------------------

-- | Encode a list of GameStates as newline-separated JSON (stdin for Lean).
encodeStates :: [GameState] -> String
encodeStates = unlines . map (BLC.unpack . Aeson.encode)

-- | Decode a Lean output line as a GameState (returns Nothing on error).
decodeLine :: String -> Maybe GameState
decodeLine = Aeson.decode . BLC.pack

-- | Invoke the Lean DiffTest binary once for the given command.
--   Returns one Maybe GameState per input state.
callLean :: FilePath -> String -> [GameState] -> IO [Maybe GameState]
callLean binPath cmd states = do
  let input = encodeStates states
  rawOut <- readProcess binPath [cmd] input
  return $ map decodeLine (filter (not . null) (lines rawOut))

-- ---------------------------------------------------------------------------
-- Core DRT check
-- ---------------------------------------------------------------------------

-- | For a given Game action and Lean command, run both on each state and
--   report the first divergence (if any).
-- The Lean oracle now echoes back the fields it does not model (pitchers, etc.),
-- so its output decodes into a *complete* GameState and we compare the whole
-- state — not just the count snapshot. A parse failure or any field mismatch is
-- a divergence.
runDiffTest :: FilePath -> String -> Game () -> [GameState] -> IO ()
runDiffTest binPath cmd action states = do
  hsResults <- mapM (`execGame` action) states
  leanMaybes <- callLean binPath cmd states
  let triples = zip3 states hsResults leanMaybes
      divergences =
        [ (gs, hs, ml)
        | (gs, hs, ml) <- triples,
          case ml of
            Nothing -> True -- parse failure counts as divergence
            Just lr -> hs /= lr
        ]
  unless (null divergences) $ do
    let (gs, hs, ml) = head divergences
    expectationFailure $
      "Divergence for command '"
        ++ cmd
        ++ "':\n"
        ++ "  Input state: "
        ++ show (snap gs)
        ++ "\n"
        ++ "  Haskell:     "
        ++ show (snap hs)
        ++ "\n"
        ++ "  Lean:        "
        ++ maybe "<parse failure>" (show . snap) ml

-- ---------------------------------------------------------------------------
-- Base rules: compare (bases, scorers) for a batter and a base state
-- ---------------------------------------------------------------------------

data RuleResult = RuleResult BasesState [Player]
  deriving (Eq, Show)

instance Aeson.FromJSON RuleResult where
  parseJSON = Aeson.withObject "RuleResult" $ \o ->
    RuleResult <$> o Aeson..: Key.fromString "bases" <*> o Aeson..: Key.fromString "scored"

type BaseInput = (Maybe Player, BasesState)

encodeBaseInput :: BaseInput -> String
encodeBaseInput (batter, b) =
  BLC.unpack (Aeson.encode (Aeson.object [Key.fromString "batter" Aeson..= batter, Key.fromString "bases" Aeson..= b]))

runBaseRuleTest :: FilePath -> String -> (Maybe Player -> BasesState -> BaseResult) -> [BaseInput] -> IO ()
runBaseRuleTest binPath cmd rule inputs = do
  rawOut <- readProcess binPath [cmd] (unlines (map encodeBaseInput inputs))
  let leanResults = map (Aeson.decode . BLC.pack) (filter (not . null) (lines rawOut))
      hsResults = [Just (uncurry RuleResult (uncurry rule i)) | i <- inputs]
      divergences = [(i, hs, l) | (i, hs, l) <- zip3 inputs hsResults leanResults, hs /= l]
  unless (length leanResults == length inputs) $
    expectationFailure ("Lean returned " ++ show (length leanResults) ++ " results for " ++ show (length inputs) ++ " inputs")
  case divergences of
    [] -> return ()
    ((i, hs, l) : _) ->
      expectationFailure $
        "Divergence for command '"
          ++ cmd
          ++ "':\n  Input:   "
          ++ show i
          ++ "\n  Haskell: "
          ++ show hs
          ++ "\n  Lean:    "
          ++ show l

-- Players the Lean model round-trips exactly: rates in thousandths, no OBP or ERA.
genLeanPlayer :: Gen Player
genLeanPlayer = do
  n <- choose (1, 99)
  ba <- choose (150, 400 :: Int)
  slg <- choose (300, 700 :: Int)
  return (Player ("P" ++ show n) n (thousandths ba) 0 (thousandths slg) Nothing)
  where
    thousandths x = fromIntegral x / 1000

genBaseInput :: Gen BaseInput
genBaseInput = do
  batter <- frequency [(9, Just <$> genLeanPlayer), (1, pure Nothing)]
  b <- BasesState <$> slot <*> slot <*> slot <*> slot
  return (batter, b)
  where
    slot = oneof [pure Nothing, Just <$> genLeanPlayer]

-- All 8 occupancy patterns once, then random states.
genBaseInputs :: IO [BaseInput]
genBaseInputs = generate $ do
  batter <- genLeanPlayer
  runner <- genLeanPlayer
  let occupied on = if on then Just runner else Nothing
      patterns =
        [ (Just batter, BasesState (occupied f) (occupied s) (occupied t) Nothing)
        | f <- [False, True],
          s <- [False, True],
          t <- [False, True]
        ]
  randoms <- vectorOf drtCount genBaseInput
  return (patterns ++ randoms)

-- ---------------------------------------------------------------------------
-- Random state generation (no Arbitrary instances — avoids conflicts)
-- ---------------------------------------------------------------------------

-- Number of states generated per transition.
drtCount :: Int
drtCount = 100

-- | Generate safe-count states: counts below trigger thresholds.
--   balls ∈ {0,1,2}, strikes ∈ {0,1}, outs ∈ {0,1}.
genSafeStates :: IO [GameState]
genSafeStates = generate $ vectorOf drtCount $ do
  inn <- choose (1, 12)
  hi <- elements [Top, Bottom]
  hs <- getNonNegative <$> (arbitrary :: Gen (NonNegative Int))
  as' <- getNonNegative <$> (arbitrary :: Gen (NonNegative Int))
  o <- choose (0, 1)
  b <- choose (0, 2)
  s <- choose (0, 1)
  return $
    newGameState
      { inning = inn,
        halfInning = hi,
        homeScore = hs,
        awayScore = as',
        outs = o,
        balls = b,
        strikes = s
      }

-- ---------------------------------------------------------------------------
-- Test suite
-- ---------------------------------------------------------------------------

runDiffTests :: FilePath -> Spec
runDiffTests binPath = do
  describe "differential (Lean reference)" $ do
    states <- runIO genSafeStates

    let checkCmd descr cmd action =
          it
            ( descr
                ++ ": Lean and Haskell agree on "
                ++ show drtCount
                ++ " random states"
            )
            $ runDiffTest binPath cmd action states

    checkCmd "addBall" "add-ball" addBall
    checkCmd "addStrike" "add-strike" addStrike
    checkCmd "addOut" "add-out" addOut
    checkCmd "clearBalls" "clear-balls" clearBalls
    checkCmd "clearStrikes" "clear-strikes" clearStrikes

    baseInputs <- runIO genBaseInputs

    let checkRule descr cmd rule =
          it
            ( descr
                ++ ": Lean and Haskell agree on "
                ++ show (length baseInputs)
                ++ " base states"
            )
            $ runBaseRuleTest binPath cmd rule baseInputs

    checkRule "forcedBases" "forced-bases" forcedBases
    checkRule "oneBaseAdvance" "one-base-advance" oneBaseAdvance
    checkRule "singleBases" "single-bases" singleBases
    checkRule "doubleBases" "double-bases" doubleBases
    checkRule "tripleBases" "triple-bases" tripleBases

    it
      ( "isGameOver: Lean and Haskell agree on "
          ++ show drtCount
          ++ " inning-9 states"
      )
      $ do
        let states9 = map (\gs -> gs {inning = 9}) states
        rawOut <- readProcess binPath ["is-game-over"] (encodeStates states9)
        let outLines = filter (not . null) (lines rawOut)
            hsResults = map isGameOver states9
            parseLean s = case s of
              "true" -> Just True
              "false" -> Just False
              _ -> Nothing
            pairs = zip hsResults (map parseLean outLines)
            divergences =
              [ (hs, ml) | (hs, ml) <- pairs, case ml of Nothing -> True; Just lr -> hs /= lr
              ]
        unless (null divergences) $ do
          let (hs, ml) = head divergences
          expectationFailure $
            "isGameOver divergence: Haskell="
              ++ show hs
              ++ " Lean="
              ++ show ml
