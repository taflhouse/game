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
showcaseVariant = Classic

-- | From, to, and the arrows shown once the move is made.
script :: [(Text, Text, [(Text, Text)])]
script =
  [ ("a4", "e4", [])
  , ("d6", "d4", [])                              -- takes e4
  , ("b6", "d6", [])
  , ("e7", "e10", [])
  , ("d11", "d10", [])                            -- takes e10
  , ("f7", "b7", [])
  , ("d1", "d3", [])
  , ("f6", "f7", [("f7", "c7")])
  , ("d6", "d5", [("f7", "c7")])                  -- takes d4
  , ("f7", "c7", [("c7", "c11"), ("c7", "c1")])
  , ("d10", "c10", [("c7", "c1"), ("c1", "a1")])
  , ("c7", "c1", [("c1", "a1")])
  , ("e1", "d1", [("c1", "a1")])
  , ("c1", "a1", [])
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
