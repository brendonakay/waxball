{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

module WaxBall.Card where

import Data.Aeson
import GHC.Generics
import WaxBall.Game (Player)

-- TODO:
-- - Rarity is determined by pop counts
data Card = Card
  { id :: Int,
    cardSet :: String,
    number :: Int, -- Position within its set
    player :: Player,
    team :: String,
    cardType :: Type -- type is a reserved word in Haskell
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- TODO: Maybe rename Special to something else?
data Special = Autograph | Serial
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data Class = Base | Insert | Parallel
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data Type = Type Class (Maybe Special)
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- Display-only pitching "flavor" stats shown on a pitcher card's back.
-- These do not feed the simulation (only the player's era does); they exist so
-- pitcher cards carry a realistic stat line. Present only for pitcher cards.
data PitchingStats = PitchingStats
  { psWins :: Int,
    psLosses :: Int,
    psStrikeouts :: Int,
    psWhip :: Double,
    psInningsPitched :: Double
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data Set = Set
  { name :: String,
    list :: [Card]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)
