module WaxBall.State
  ( GameRef,
    advanceGameState,
    playGameToCompletion,
  )
where

import Control.Monad.State (runStateT)
import Data.IORef
import WaxBall.Dice (rollDiceNTimes)
import WaxBall.Game (GameState (..), StrikeAction, isGameOver, pitchBallOrStrike, runPitch)

-- Thread-safe reference to game state
type GameRef = IORef GameState

-- Advance the game state by one pitch
advanceGameState :: GameRef -> IO (StrikeAction, GameState)
advanceGameState gameRef = do
  diceRoll <- rollDiceNTimes 3
  currentState <- readIORef gameRef
  (strikeAction, newState) <-
    runStateT
      ( runPitch
          (pitchBallOrStrike (head diceRoll))
          (diceRoll !! 1)
          (diceRoll !! 2)
      )
      currentState
  writeIORef gameRef newState
  return (strikeAction, newState)

-- Simulate the entire game in one shot, advancing one pitch at a time until the
-- game is over. The full pitch-by-pitch history is retained in the returned
-- state's pitchLog, which the viewer steps through.
playGameToCompletion :: GameRef -> IO GameState
playGameToCompletion gameRef = do
  (_, newState) <- advanceGameState gameRef
  if isGameOver newState
    then return newState
    else playGameToCompletion gameRef
