{-# LANGUAGE OverloadedStrings #-}
module Tafl.Game.Symmetry
  ( canonicalBoardKey
  , addBoardToHistory
  , checkRepetition
  , repetitionWarning
  , mayRepeatNext
  , rotate90
  , mirrorBoard
  , symmetryVariants
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text (Text)
import qualified Data.Vector as V
import Tafl.Board
import Tafl.Rules (RuleSet(..))
import Tafl.Game.State

-- | Convert a piece to a character for board serialization.
pieceToChar :: Piece -> Char
pieceToChar Empty    = '0'
pieceToChar Attacker = '1'
pieceToChar Defender = '2'
pieceToChar King     = '3'

-- | Serialize a board to a text key.
boardToKey :: Board -> Text
boardToKey board = T.intercalate "|" $ V.toList $ V.map rowToText board
  where
    rowToText r = T.pack $ V.toList $ V.map pieceToChar r

-- | Rotate a board 90 degrees clockwise.
rotate90 :: Board -> Board
rotate90 board =
  let n = V.length board
  in V.generate n (\r ->
       V.generate n (\c ->
         pieceAt board (Coords (n - 1 - c) r)))

-- | Mirror a board horizontally (reverse rows).
mirrorBoard :: Board -> Board
mirrorBoard = V.reverse

-- | Generate all 8 D4 symmetry variants of a board.
-- 4 rotations of the original + 4 rotations of the mirror.
symmetryVariants :: Board -> [Board]
symmetryVariants board =
  let r1 = rotate90 board
      r2 = rotate90 r1
      r3 = rotate90 r2
      m  = mirrorBoard board
      m1 = rotate90 m
      m2 = rotate90 m1
      m3 = rotate90 m2
  in [board, r1, r2, r3, m, m1, m2, m3]

-- | Canonical board key: the lexicographically smallest key among
-- all 8 D4 symmetry variants. Two board positions that differ only
-- by rotation or reflection produce the same canonical key.
canonicalBoardKey :: Board -> Text
canonicalBoardKey board = minimum $ map boardToKey $ symmetryVariants board

-- | What counts as the same position. Where repeating is a loss, that is the
-- same squares with the same side to move. Where it is a draw, turned and
-- mirrored boards count too.
positionKey :: GameState -> Text
positionKey gs = case repetitionLoser (gsRules gs) of
  Nothing -> canonicalBoardKey (gsBoard gs)
  Just _  -> boardToKey (gsBoard gs) <> (if turnSide gs == AttackerSide then "a" else "d")

-- | Count the current position in the history.
addBoardToHistory :: GameState -> GameState
addBoardToHistory gs =
  gs { gsBoardHistory = Map.insertWith (+) (positionKey gs) 1 (gsBoardHistory gs) }

timesSeen :: GameState -> Int
timesSeen gs = Map.findWithDefault 0 (positionKey gs) (gsBoardHistory gs)

-- | Whether the current position has come up often enough to end the game.
checkRepetition :: GameState -> Bool
checkRepetition gs = timesSeen gs >= repetitionTurnLimit (gsRules gs)

-- | The side that loses if the current position comes up once more.
repetitionWarning :: GameState -> Maybe Side
repetitionWarning gs
  | timesSeen gs == repetitionTurnLimit (gsRules gs) - 1 = repetitionLoser (gsRules gs)
  | otherwise = Nothing

-- | A quick test for whether the side to move might bring about the repetition
-- that ends the game. Its move leaves the other side's pieces alone, so they
-- must already stand as they did in a position that is one short of the limit.
-- Only for rules where repeating is a loss, whose keys keep the board as it is.
mayRepeatNext :: GameState -> Bool
mayRepeatNext gs = any sameOthers (Map.keys (Map.filter (>= limit - 1) (gsBoardHistory gs)))
  where
    limit = repetitionTurnLimit (gsRules gs)
    mover = turnSide gs
    nextTurn = if mover == AttackerSide then "d" else "a"
    others = T.map hide (boardToKey (gsBoard gs))
    sameOthers key = nextTurn `T.isSuffixOf` key && T.map hide (T.dropEnd 1 key) == others
    hide ch
      | (ch == '1') == (mover == AttackerSide) && ch /= '|' = '0'
      | otherwise = ch
