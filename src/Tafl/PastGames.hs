-- | What the app works out from a player's past games, kept free of the
-- browser so the test suite can reach it.
module Tafl.PastGames
  ( -- * Results
    PastGame(..)
  , playerSide
  , winRate
    -- * Loading
  , GamesLoad
  , noLoad
  , loadRun
  , beginLoad
  , cancelLoad
  , Answered(..)
  , answerLoad
  ) where

import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Ord (Down(..))

import Tafl.Board (Side(..))

-- ---------------------------------------------------------------------------
-- Results
-- ---------------------------------------------------------------------------

-- | A stored game, with players identified by @k@.
data PastGame k = PastGame
  { pgAiSide     :: Maybe Side   -- ^ set for games started against the engine
  , pgAttacker   :: Maybe k
  , pgDefender   :: Maybe k
  , pgAiAttacks  :: Bool         -- ^ the attacker is named as the engine
  , pgInProgress :: Bool
  , pgWinner     :: Maybe Side   -- ^ Nothing for a draw
  } deriving (Eq, Show)

-- | The side a player had. Nothing for practice games, where one person plays
-- both, and for games they weren't in.
playerSide :: Eq k => k -> PastGame k -> Maybe Side
playerSide uid g = case pgAiSide g of
  Just AttackerSide -> Just DefenderSide
  Just DefenderSide -> Just AttackerSide
  Nothing -> case (pgAttacker g == Just uid, pgDefender g == Just uid) of
    (True, False) -> Just AttackerSide
    (False, True) -> Just DefenderSide
    -- An engine that takes over an unanswered challenge is stored under the
    -- player's own id.
    (True, True)
      | pgAiAttacks g -> Just DefenderSide
      | otherwise     -> Just AttackerSide
    (False, False) -> Nothing

-- | Percentage of finished games against an opponent that the player won.
-- Draws count as games. Nothing when there are no such games.
winRate :: Eq k => k -> [PastGame k] -> Maybe Int
winRate uid games
  | null decided = Nothing
  | otherwise    = Just (length (filter id decided) * 100 `div` length decided)
  where
    decided = [ pgWinner g == Just side
              | g <- games, not (pgInProgress g), Just side <- [playerSide uid g] ]

-- ---------------------------------------------------------------------------
-- Loading
-- ---------------------------------------------------------------------------

-- | A load of the player's games. It takes several queries, and the list is
-- replaced once, when the last one answers.
data GamesLoad g = GamesLoad
  { loadRun  :: !Int    -- ^ goes up on every load and cancel, so late answers are ignored
  , pending  :: !Int
  , failed   :: !Bool
  , found    :: [g]
  } deriving (Eq, Show)

noLoad :: GamesLoad g
noLoad = GamesLoad 0 0 False []

-- | Start a load of this many queries. Answers to an earlier one no longer count.
beginLoad :: Int -> GamesLoad g -> GamesLoad g
beginLoad queries l = GamesLoad (loadRun l + 1) queries False []

-- | Stop listening, as on sign-out.
cancelLoad :: GamesLoad g -> GamesLoad g
cancelLoad = beginLoad 0

data Answered g
  = Ignored                             -- ^ from an earlier load, or after a cancel
  | Waiting (GamesLoad g)               -- ^ more queries to come
  | Loaded (GamesLoad g) Bool [g]       -- ^ whether every query worked, and the new list
  deriving (Eq, Show)

-- | Take in one query's answer, or Nothing if it failed. Games are told apart
-- by the first function and listed newest first by the second. After a failure
-- the games already listed are kept.
answerLoad :: (Eq i, Ord t) => (g -> i) -> (g -> t) -> Int -> Maybe [g] -> [g] -> GamesLoad g -> Answered g
answerLoad ident playedAt run answer listed l
  | run /= loadRun l || pending l <= 0 = Ignored
  | pending l' > 0 = Waiting l'
  | otherwise      = Loaded l' { found = [] } (not (failed l')) (sortOn (Down . playedAt) games)
  where
    l' = l { pending = pending l - 1
           , failed  = failed l || maybe True (const False) answer
           , found   = found l `add` fromMaybe [] answer }
    games | failed l' = found l' `add` listed
          | otherwise = found l'
    add xs ys = xs ++ filter ((`notElem` map ident xs) . ident) ys
