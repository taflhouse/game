{-# LANGUAGE OverloadedStrings #-}
-- | The short game that plays itself on the home page.
--
-- It is a fixed list of moves. The positions are worked out once, by the same
-- engine that runs real games, and the test suite checks that the game is
-- legal and that the attackers have no answer to the king's run.
module Tafl.Showcase
  ( Frame(..)
  , showcaseVariant
  , showcaseMoves
  , showcaseFrames
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)

import Tafl.Board
import Tafl.Game (act, initialState)
import Tafl.Game.State (GameState(..))
import Tafl.Rules (BoardVariant(..))
import Tafl.Tips (squareAt)

-- | The board after some of the moves.
data Frame = Frame
  { frState  :: GameState
  , frPieces :: Map Coords (Coords, Bool)
    -- ^ by starting square: where each piece is now, and whether it is still
    -- on the board
  , frArrows :: [(Coords, Coords)]
    -- ^ the king's route, while it has one in mind
  }

showcaseVariant :: BoardVariant
showcaseVariant = Tablut

-- | From, to, and the arrows shown once the move is made.
script :: [(Text, Text, [(Text, Text)])]
script =
  [ ("a6", "d6", [])
  , ("g5", "g1", [])
  , ("h5", "h1", [])                            -- takes g1
  , ("f5", "f8", [])
  , ("f1", "f7", [("e5", "g5"), ("g5", "g1")])  -- takes f8
  , ("e5", "g5", [("g5", "g1"), ("g1", "i1")])
  , ("f7", "f6", [("g5", "g1"), ("g1", "i1")])  -- takes e6
  , ("g5", "g1", [("g1", "i1")])                -- takes h1
  , ("i4", "i2", [("g1", "i1")])
  , ("g1", "i1", [])
  ]

showcaseMoves :: [MoveAction]
showcaseMoves = [ MoveAction (sq a) (sq b) | (a, b, _) <- script ]

-- | The opening position, then the board after each move.
showcaseFrames :: [Frame]
showcaseFrames = scanl step start (zip showcaseMoves [ as | (_, _, as) <- script ])
  where
    gs0 = initialState showcaseVariant
    n = boardSize (gsBoard gs0)
    start = Frame gs0 (Map.fromList
      [ (c, (c, True))
      | r <- [0 .. n - 1], f <- [0 .. n - 1]
      , let c = Coords r f, pieceAt (gsBoard gs0) c /= Empty ]) []
    step fr (m@(MoveAction a b), arrows) =
      let gs = act (frState fr) m
          move (now, on) =
            let now' = if on && now == a then b else now
            in (now', on && now' `notElem` gsCaptures gs)
      in Frame gs (Map.map move (frPieces fr)) [ (sq x, sq y) | (x, y) <- arrows ]

sq :: Text -> Coords
sq = squareAt (boardSize (gsBoard (initialState showcaseVariant)))
