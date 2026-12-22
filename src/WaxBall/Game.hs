{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- This module contains the primary game logic.
-- Run functions, prefixed with "run", are used in Control.Monad.State
-- runState functions.

module WaxBall.Game
  ( initialGameState,
    newGameState,
    defaultPitcher,
    pitchBallOrStrike,
    runPitch,
    executeStrikeAction,
    isGameOver,
    Game,
    addBall,
    addStrike,
    addOut,
    clearBalls,
    clearStrikes,
    GameState (..),
    Player (..),
    StrikeAction (..),
    HalfInning (..),
    BasesState (..),
    BaseResult,
    forcedBases,
    oneBaseAdvance,
    singleBases,
    doubleBases,
    tripleBases,
    Log (..),
    HomeTeam,
    AwayTeam,
  )
where

import Control.Monad (replicateM_, unless, when)
import Control.Monad.State
import Data.Aeson (FromJSON, ToJSON)
import Data.Maybe (catMaybes, listToMaybe)
import GHC.Generics (Generic)
import System.IO (hFlush, stdout)
import System.Random (randomRIO)

data Pitch = Ball | Strike
  deriving (Show)

-- State Transformer for Game logic
type Game = StateT GameState IO

-- Helper function to create a debugging state transformer
debugStateChange :: String -> Game a -> Game a
debugStateChange description action = do
  oldState <- get
  result <- action
  newState <- get
  when (oldState /= newState) $ do
    liftIO $ do
      putStrLn $ "State Change: " ++ description
      putStrLn $ "  Previous state: " ++ show oldState
      putStrLn $ "  New state: " ++ show newState
      hFlush stdout
  return result

data Player = Player
  { name :: String,
    number :: Int,
    battingAverage :: Double,
    onBasePercentage :: Double,
    sluggingPercentage :: Double,
    era :: Maybe Double -- Earned Run Average; Nothing for pure batters
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

pitchBallOrStrike :: Int -> Pitch
pitchBallOrStrike n =
  if even n
    then Ball
    else Strike

-- TODO: How do I prevent naming collisions? Move to different modules?
data Log = Log
  { currentBatter_ :: Maybe Player,
    strikeAction_ :: StrikeAction,
    inning_ :: Int,
    halfInning_ :: HalfInning,
    homeBatting_ :: [Player],
    awayBatting_ :: [Player],
    homeScore_ :: Int,
    awayScore_ :: Int,
    balls_ :: Int,
    strikes_ :: Int,
    outs_ :: Int,
    bases_ :: BasesState
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

type PitchLog = [Log]

-- Append a log entry describing the pitch that was just thrown. `pre` is the
-- game state captured *before* the pitch resolved. This matters when a pitch
-- records the third out: by the time we log, addOut -> checkOuts -> nextHalfInning
-- has already rolled the live state over to the next half-inning (outs/balls/
-- bases reset, inning/half advanced). Logging the post state would file the
-- inning-ending play under the *next* half-inning showing "Outs: 0". For such
-- rollover pitches we instead describe the play within the half-inning it
-- actually occurred in, with the out count that ended it.
logPitchGameState :: GameState -> Maybe Player -> StrikeAction -> Game ()
logPitchGameState pre batter s = do
  post <- get
  let rolledOver =
        inning pre /= inning post || halfInning pre /= halfInning post
      log' =
        Log
          { currentBatter_ = batter,
            strikeAction_ = s,
            inning_ = inning pre,
            halfInning_ = halfInning pre,
            homeBatting_ = homeBatting post,
            awayBatting_ = awayBatting post,
            homeScore_ = homeScore post,
            awayScore_ = awayScore post,
            balls_ = balls post,
            strikes_ = strikes post,
            outs_ = if rolledOver then outs pre + 1 else outs post,
            bases_ = if rolledOver then bases pre else bases post
          }
  modify $ \gs' -> gs' {pitchLog = log' : pitchLog gs'}

data HalfInning
  = Bottom
  | Top
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- TODO: Break homeScore and awayScore out to a generic Score type that is a
-- record of runs, hits, and errors
data GameState = GameState
  { inning :: Int, -- Current inning.
    halfInning :: HalfInning, -- Top or Bottom of the inning.
    homeBatting :: [Player],
    awayBatting :: [Player],
    homeScore :: Int, -- Home team's score.
    awayScore :: Int, -- Away team's score.
    outs :: Int, -- Number of outs in the inning.
    balls :: Int, -- Number of balls in the inning.
    strikes :: Int, -- Number of strikes in the inning.
    bases :: BasesState, -- Bases occupied.
    currentBatter :: Maybe Player, -- Current batter (if any).
    homePitcher :: Player, -- Current pitcher for the home team.
    awayPitcher :: Player, -- Current pitcher for the away team.
    pitchLog :: PitchLog -- Log of pitch actions.
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

type Team = [Player]

type HomeTeam = Team

type AwayTeam = Team

data BasesState = BasesState
  { first :: Maybe Player,
    second :: Maybe Player,
    third :: Maybe Player,
    home :: Maybe Player
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

emptyBases :: BasesState
emptyBases = BasesState Nothing Nothing Nothing Nothing

-- Placeholder pitcher used when no real pitcher has been assigned.
defaultPitcher :: Player
defaultPitcher =
  Player
    { name = "Unknown",
      number = 0,
      battingAverage = 0.0,
      onBasePercentage = 0.0,
      sluggingPercentage = 0.0,
      era = Just 4.00
    }

newGameState :: GameState
newGameState =
  GameState
    { inning = 1,
      halfInning = Top,
      homeBatting = [],
      awayBatting = [],
      homeScore = 0,
      awayScore = 0,
      outs = 0,
      balls = 0,
      strikes = 0,
      bases = emptyBases,
      currentBatter = Nothing,
      homePitcher = defaultPitcher,
      awayPitcher = defaultPitcher,
      pitchLog = []
    }

-- Initial game state. Set the batting order for both teams and bring the first
-- player to the plate.
initialGameState :: HomeTeam -> AwayTeam -> Player -> Player -> Game ()
initialGameState ht at hp ap = do
  modify $ \gs ->
    gs
      { homeBatting = ht,
        awayBatting = at,
        homePitcher = hp,
        awayPitcher = ap
      }
  batterUp

addRun :: HalfInning -> Game ()
addRun hi = modify $ \gs ->
  case hi of
    Top -> gs {awayScore = awayScore gs + 1}
    Bottom -> gs {homeScore = homeScore gs + 1}

-- Bases after a play, and the runners who scored on it.
type BaseResult = (BasesState, [Player])

-- The lead scorer stays in the home slot for the viewer's home-plate marker.
scoring :: BasesState -> [Maybe Player] -> BaseResult
scoring b runners = (b {home = listToMaybe scored}, scored)
  where
    scored = catMaybes runners

-- Walk or hit by pitch: only forced runners move.
forcedBases :: Maybe Player -> BasesState -> BaseResult
forcedBases batter b = case (first b, second b) of
  (Nothing, _) -> scoring b {first = batter} []
  (Just r1, Nothing) -> scoring b {first = batter, second = Just r1} []
  (Just r1, Just r2) -> scoring (BasesState batter (Just r1) (Just r2) Nothing) [third b]

-- Fielding error: every runner moves up one base.
oneBaseAdvance :: Maybe Player -> BasesState -> BaseResult
oneBaseAdvance batter b = scoring (BasesState batter (first b) (second b) Nothing) [third b]

singleBases :: Maybe Player -> BasesState -> BaseResult
singleBases batter b = scoring (BasesState batter (first b) Nothing Nothing) [third b, second b]

doubleBases :: Maybe Player -> BasesState -> BaseResult
doubleBases batter b = scoring (BasesState Nothing batter (first b) Nothing) [third b, second b]

tripleBases :: Maybe Player -> BasesState -> BaseResult
tripleBases batter b = scoring (BasesState Nothing Nothing batter Nothing) [third b, second b, first b]

-- Put the batter on base by the given rule, score the runners, and end the at-bat.
reachBase :: (Maybe Player -> BasesState -> BaseResult) -> Game ()
reachBase rule = do
  gs <- get
  let (newBases, scored) = rule (currentBatter gs) (bases gs)
  modify $ \gs' -> gs' {bases = newBases}
  replicateM_ (length scored) (addRun (halfInning gs))
  clearStrikes
  clearBalls
  batterUp

walkRunner :: Game ()
walkRunner = reachBase forcedBases

addOut :: Game ()
addOut = do
  modify $ \gs -> gs {outs = outs gs + 1}
  checkOuts

addBall :: Game ()
addBall = do
  modify $ \gs -> gs {balls = balls gs + 1}
  checkBalls

-- A pure count increment, mirroring the Lean model. The strikeout (the third
-- strike retiring the batter) is handled explicitly in executeStrikeAction, not
-- as a side effect of addStrike — analogous to how a walk is handled in the ball
-- path rather than inside addBall.
addStrike :: Game ()
addStrike = debugStateChange "Adding a strike" $
  modify $
    \gs -> gs {strikes = strikes gs + 1}

clearBalls :: Game ()
clearBalls = modify $ \gs -> gs {balls = 0}

clearStrikes :: Game ()
clearStrikes = modify $ \gs -> gs {strikes = 0}

batterUp :: Game ()
batterUp = do
  gs <- get
  case halfInning gs of
    Top -> do
      modify $
        \gs' ->
          gs'
            { currentBatter = Just (head (awayBatting gs))
            }
      cycleBattingOrder
    Bottom -> do
      modify $
        \gs' ->
          gs'
            { currentBatter = Just (head (homeBatting gs))
            }
      cycleBattingOrder

cycleBattingOrder :: Game ()
cycleBattingOrder = do
  gs <- get
  case halfInning gs of
    Top -> modify $
      \gs' ->
        gs'
          { awayBatting =
              [ awayBatting gs !! (i `mod` length (awayBatting gs))
              | i <- [1 .. length (awayBatting gs)]
              ]
          }
    Bottom -> modify $
      \gs' ->
        gs'
          { homeBatting =
              [ homeBatting gs !! (i `mod` length (homeBatting gs))
              | i <- [1 .. length (homeBatting gs)]
              ]
          }

nextHalfInning :: Game ()
nextHalfInning = do
  gs <- get
  case halfInning gs of
    Top -> modify $ \gs' ->
      gs'
        { outs = 0,
          balls = 0,
          bases = emptyBases,
          currentBatter = Nothing,
          halfInning = Bottom
        }
    Bottom -> do
      let currentInning = inning gs
          homeWinning = homeScore gs > awayScore gs
          awayWinning = awayScore gs > homeScore gs

      unless (currentInning >= 9 && (homeWinning || awayWinning)) $
        modify $ \gs' ->
          gs'
            { inning = inning gs' + 1,
              outs = 0,
              balls = 0,
              bases = emptyBases,
              currentBatter = Nothing,
              halfInning = Top
            }

checkOuts :: Game ()
checkOuts = do
  gs <- get
  -- Three outs always retires the side. nextHalfInning itself decides whether
  -- to actually advance or leave the game on a completed bottom half for
  -- isGameOver to finish (it never advances past a decided game).
  when (outs gs == 3) nextHalfInning

checkBalls :: Game ()
checkBalls = do
  gs <- get
  when (balls gs == 4) walkRunner

-- A game ends only in the bottom half of inning 9 or later. The home team
-- always bats in the bottom of the 9th unless it is already ahead (it has
-- clinched and need not bat). Concretely, with inning >= 9 and halfInning Bottom:
--   * home leading           -> home wins (walk-off the instant they lead, or a
--                               clinch carried over from the top half), or
--   * away leading at 3 outs  -> the home half is complete and the away team wins.
-- A tie is never game over: play continues into extra innings.
isGameOver :: GameState -> Bool
isGameOver gs =
  let homeWinning = homeScore gs > awayScore gs
      awayWinning = awayScore gs > homeScore gs
   in inning gs >= 9
        && halfInning gs == Bottom
        && (homeWinning || (outs gs == 3 && awayWinning))

runStrikeAction :: Int -> Int -> Game StrikeAction
runStrikeAction a b = do
  gs <- get
  case currentBatter gs of
    Nothing -> pure NoAction -- Do nothing if no current batter
    Just player -> do
      let pitcher = case halfInning gs of
            Top -> homePitcher gs -- home team pitches when away bats
            Bottom -> awayPitcher gs -- away team pitches when home bats
      strikeAction <- liftIO $ getPlayerStrikeAction player pitcher a b
      executeStrikeAction strikeAction

executeStrikeAction :: StrikeAction -> Game StrikeAction
executeStrikeAction strikeAction = do
  case strikeAction of
    FieldingError -> do
      runFieldingError
      pure FieldingError
    FlyOut -> do
      runFlyOut
      pure FlyOut
    GroundOut -> do
      runGroundOut
      pure GroundOut
    HitByPitch -> do
      runHitByPitch
      pure HitByPitch
    HitDouble -> do
      runHitDouble
      pure HitDouble
    HitSingle -> do
      runHitSingle
      pure HitSingle
    HitTriple -> do
      runHitTriple
      pure HitTriple
    HomeRun -> do
      runHomeRun
      pure HomeRun
    PopOut -> do
      runPopOut
      pure PopOut
    CalledStrike -> do
      gs <- get
      -- A called strike with two strikes already is strike three: the batter is
      -- out and the next batter comes up. Otherwise it just adds to the count.
      if strikes gs >= 2
        then do
          runStrikeout
          pure Strikeout
        else do
          addStrike
          pure CalledStrike
    -- Strikeout and Walk are synthesized in the strike/ball paths, never returned
    -- by getPlayerStrikeAction, so they do not reach here; handle for totality.
    Strikeout -> pure Strikeout
    Walk -> pure Walk
    NoAction -> pure NoAction

runPitch ::
  Pitch -> -- Diceroll for the pitch.
  Int -> -- Diceroll for a strike.
  Int ->
  Game StrikeAction
runPitch p a b = do
  pre <- get
  let batter = currentBatter pre
  case p of
    Ball -> do
      addBall
      -- A fourth ball (balls were 3 before this pitch) completes a walk and sends
      -- the batter to first; otherwise it is just a ball. NoAction stands for a
      -- plain ball.
      let action = if balls pre == 3 then Walk else NoAction
      logPitchGameState pre batter action
      pure action
    Strike -> do
      s <- runStrikeAction a b
      logPitchGameState pre batter s
      pure s

-- A strikeout retires the batter just like any other out: record the out, clear
-- the count, and bring up the next batter.
runStrikeout :: Game ()
runStrikeout = do
  addOut
  clearStrikes
  clearBalls
  batterUp

runFieldingError :: Game ()
runFieldingError = reachBase oneBaseAdvance

runFlyOut :: Game () -- TODO: Add sac fly
runFlyOut = do
  addOut
  -- Retiring the batter ends the at-bat: clear the count so the next batter
  -- starts fresh (mirrors the hit/walk runners).
  clearStrikes
  clearBalls
  batterUp

runGroundOut :: Game ()
runGroundOut = do
  addOut -- TODO: Add doubleplay
  clearStrikes
  clearBalls
  batterUp

runHitByPitch :: Game ()
runHitByPitch = walkRunner

runHitDouble :: Game ()
runHitDouble = reachBase doubleBases

runHitSingle :: Game ()
runHitSingle = reachBase singleBases

runHitTriple :: Game ()
runHitTriple = reachBase tripleBases

runHomeRun :: Game ()
runHomeRun = do
  gs <- get
  let b = bases gs
      newBases =
        BasesState
          { first = Nothing,
            second = Nothing,
            third = Nothing,
            home = Nothing
          }
      runCount = 1 + length (catMaybes [first b, second b, third b])
      hi = halfInning gs
  modify $ \gs' -> gs' {bases = newBases}
  replicateM_ runCount (addRun hi)
  clearStrikes
  clearBalls
  batterUp

runPopOut :: Game ()
runPopOut = do
  addOut
  clearStrikes
  clearBalls
  batterUp

data StrikeAction
  = FieldingError
  | FlyOut
  | GroundOut
  | HitByPitch
  | HitDouble
  | HitSingle
  | HitTriple
  | HomeRun
  | PopOut
  | CalledStrike
  | Strikeout
  | Walk
  | NoAction
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

leagueAverageERA :: Double
leagueAverageERA = 4.00

-- | Determine what happens when the current batter faces a strike.
--
-- Hit probability is computed from three factors multiplied together:
--
--   adjustedAverage = battingAverage × diceModifier × eraFactor
--
-- 1. battingAverage — the batter's season average; represents baseline hit
--    skill. A .300 hitter has a 30% raw hit rate.
--
-- 2. diceModifier — (die1 + die2) / 12.0, range [0.17, 1.0]. The two dice
--    introduce per-at-bat variance. A high roll (e.g. 6+6=12 → 1.0) gives the
--    batter the full benefit of their average; a low roll (e.g. 1+1=2 → 0.17)
--    reduces their chance even for good hitters, simulating weak contact,
--    bad luck, or a tough pitch sequence.
--
-- 3. eraFactor — pitcher.era / leagueAverageERA (defaults to 1.0 when ERA is
--    Nothing). ERA measures how many earned runs a pitcher allows per 9
--    innings. Dividing by the league average (4.00) normalises it:
--      - ERA 2.00 → factor 0.50: elite pitcher cuts effective average in half.
--      - ERA 4.00 → factor 1.00: average pitcher, no effect.
--      - ERA 6.00 → factor 1.50: poor pitcher boosts effective average 50%.
--    Using division (rather than subtraction) keeps the scaling proportional
--    and avoids negative averages for extreme ERA values.
--
-- A single random roll in [0, 1] is compared to adjustedAverage.
-- If roll ≤ adjustedAverage the batter gets a hit; otherwise it is an out.
getPlayerStrikeAction :: Player -> Player -> Int -> Int -> IO StrikeAction
getPlayerStrikeAction batter pitcher dice1 dice2 = do
  hitRoll <- randomRIO (0.0, 1.0) :: IO Double
  let diceModifier = fromIntegral (dice1 + dice2) / 12.0
      eraFactor = maybe 1.0 (/ leagueAverageERA) (era pitcher)
      adjustedAverage = battingAverage batter * diceModifier * eraFactor
  if hitRoll <= adjustedAverage
    then determineHitType batter dice1 dice2
    else determineOutType dice1 dice2

-- Determine type of hit based on player's slugging percentage and dice
determineHitType :: Player -> Int -> Int -> IO StrikeAction
determineHitType player dice1 dice2 = do
  hitTypeRoll <- randomRIO (0.0, 1.0) :: IO Double
  let powerFactor = sluggingPercentage player
      diceSum = dice1 + dice2

  -- Hit type distribution based on realistic baseball statistics:
  -- Singles: 70% of hits, Doubles: 20% of hits, Triples: 5% of hits, Home Runs: 5% of hits
  -- Adjusted by player's slugging percentage for power hitters
  let singleThreshold = 0.70 - (powerFactor - 0.4) * 0.2 -- Higher power = fewer singles
      doubleThreshold = singleThreshold + 0.20 + (powerFactor - 0.4) * 0.1
      tripleThreshold = doubleThreshold + 0.05 + (if diceSum >= 10 then 0.02 else 0.0)

  -- TODO: Clean this shit up. AI slop (my own bad). I don't like the if/else chaining. There has to be better
  -- evaluation methods.
  if hitTypeRoll <= singleThreshold
    then return HitSingle
    else
      if hitTypeRoll <= doubleThreshold
        then return HitDouble
        else
          if hitTypeRoll <= tripleThreshold
            then return HitTriple
            else return HomeRun

-- Determine type of out based on dice
determineOutType :: Int -> Int -> IO StrikeAction
determineOutType dice1 dice2 = do
  outTypeRoll <- randomRIO (0.0, 1.0) :: IO Double

  -- TODO: Refactor this. I think the if else chaining can be cleaned up.
  -- Special actions based on dice combinations (preserving some original logic)
  case (dice1, dice2) of
    (1, 3) -> return HitByPitch -- Keep hit by pitch on specific dice
    (4, 4) -> return FieldingError -- Keep fielding error on double 4s
    _ ->
      if outTypeRoll <= 0.4
        then return GroundOut
        else
          if outTypeRoll <= 0.7
            then return FlyOut
            else
              if outTypeRoll <= 0.9
                then return PopOut
                else return CalledStrike
