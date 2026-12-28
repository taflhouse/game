{-# LANGUAGE OverloadedStrings #-}
module Tafl.Game
  ( act
  , isGameOver
  , initialState
  , initialStateFor
  , stepBack
    -- * Re-exports from Game.State
  , module Tafl.Game.State
  ) where

import qualified Data.Vector as V
import Tafl.Board
import Tafl.Rules (RuleSet(..), BoardVariant, currentRulesVersion, rulesFor)
import Tafl.Game.State
import Tafl.Game.Board (variantBoard)
import Tafl.Game.Move (getPossibleActions, canMakeAMove)
import Tafl.Game.Capture (checkCaptures)
import Tafl.Game.Fort (kingEscapedThroughFort)
import Tafl.Game.Surround (didAttackersSurroundDefenders)
import Tafl.Game.Symmetry (addBoardToHistory, checkRepetition)

-- | Take back moves until it is a person's turn. Given the side the computer
-- plays, if any, and the earlier states of the game, oldest first. Nothing
-- when no person has had a turn yet.
stepBack :: Maybe Side -> [GameState] -> Maybe ([GameState], GameState)
stepBack computer earlier =
  case dropWhile ((== computer) . Just . turnSide) (reverse earlier) of
    []          -> Nothing
    prev : rest -> Just (reverse rest, prev)

-- | The start of a new game on a given board.
initialState :: BoardVariant -> GameState
initialState = initialStateFor currentRulesVersion

-- | The start of a game under a given version of the rules. Use this for any
-- game that has been saved.
initialStateFor :: Int -> BoardVariant -> GameState
initialStateFor version variant =
  let board = variantBoard variant
      rules = rulesFor version variant
  in startHistory GameState
    { gsBoard        = board
    , gsActions      = []
    , gsBoardHistory = mempty
    , gsTurn         = 0
    , gsResult       = GameResult False Nothing ""
    , gsCaptures     = []
    , gsLastAction   = Nothing
    , gsRules        = rules
    }
  where
    startHistory gs
      | saveBoardHistory (gsRules gs) = addBoardToHistory gs
      | otherwise = gs

-- | Apply a move to the game state: move the piece, check captures,
-- advance the turn, and check for game over.
act :: GameState -> MoveAction -> GameState
act gs move =
  let board   = gsBoard gs
      piece   = pieceAt board (from move)
      -- Move the piece
      board1  = setPiece (setPiece board (from move) Empty) (to move) piece
      gs1     = gs { gsBoard = board1 }
      -- Check captures from the landing square
      caps    = checkCaptures gs1 (to move)
      -- Remove captured pieces
      board2  = foldl (\b c -> setPiece b c Empty) board1 caps
      -- Advance turn
      gs2     = gs1
        { gsBoard      = board2
        , gsTurn       = gsTurn gs + 1
        , gsCaptures   = caps
        , gsLastAction = Just move
        , gsActions    = if saveActions (gsRules gs)
                         then gsActions gs ++ [move]
                         else []
        }
      -- Track board history for repetition detection
      gs3     = if saveBoardHistory (gsRules gs)
                then addBoardToHistory gs2
                else gs2
      -- Check game over
      result  = isGameOver gs3
  in gs3 { gsResult = result }

-- | Set a piece at a coordinate on the board.
setPiece :: Board -> Coords -> Piece -> Board
setPiece board (Coords r c) piece =
  let oldRow = board V.! r
      newRow = oldRow V.// [(c, piece)]
  in board V.// [(r, newRow)]

-- | Check if the game is over.
isGameOver :: GameState -> GameResult
isGameOver gs
  -- Threefold repetition: a loss for one side, or a draw
  | saveBoardHistory (gsRules gs) && checkRepetition gs =
      case repetitionLoser (gsRules gs) of
        Nothing   -> GameResult True Nothing "Draw on repetition"
        Just side -> GameResult True (Just (otherSide side)) "Position repeated three times"
  -- King reached a corner, or the edge on some boards -> defender wins
  | kingEscaped gs = GameResult True (Just DefenderSide) "King escaped!"
  -- King escaped through exit fort -> defender wins
  | exitForts (gsRules gs) && kingEscapedThroughFort gs =
      GameResult True (Just DefenderSide) "King escaped through exit fort!"
  -- Attackers surrounded all defenders -> attacker wins
  | not (skipExpensiveChecks (gsRules gs)) && didAttackersSurroundDefenders (gsBoard gs) =
      GameResult True (Just AttackerSide) "Defenders surrounded!"
  -- King captured (no king on board) -> attacker wins
  | not (kingExists gs) = GameResult True (Just AttackerSide) "King captured!"
  -- Current side has no legal moves -> they lose
  | not (canMakeAMove gs (turnSide gs)) =
      GameResult True (Just (opponentSide gs)) "No legal moves!"
  -- Game continues
  | otherwise = GameResult False Nothing ""

otherSide :: Side -> Side
otherSide AttackerSide = DefenderSide
otherSide DefenderSide = AttackerSide

-- | Check if the king stands where he escapes: a corner, or any edge square.
kingEscaped :: GameState -> Bool
kingEscaped gs
  | edgeEscape (gsRules gs) =
      let board = gsBoard gs
          n     = boardSize board
          edge  = concat [ [Coords 0 i, Coords (n - 1) i, Coords i 0, Coords i (n - 1)] | i <- [0 .. n - 1] ]
      in any (isKing board) edge
  | otherwise = kingAtCorner gs

-- | Check if the king is on any corner square.
kingAtCorner :: GameState -> Bool
kingAtCorner gs =
  let board = gsBoard gs
      n     = boardSize board
      w     = cornerBaseWidth (gsRules gs)
      corners = [ Coords r c
                | r <- concatMap (\ww -> [ww, n - 1 - ww]) [0 .. w - 1]
                , c <- concatMap (\ww -> [ww, n - 1 - ww]) [0 .. w - 1]
                ]
  in any (\coord -> insideBounds board coord && isKing board coord) corners

-- | Check if any king piece exists on the board.
kingExists :: GameState -> Bool
kingExists gs =
  let board = gsBoard gs
      n     = boardSize board
  in any (\r -> any (\c -> pieceAt board (Coords r c) == King) [0..n-1]) [0..n-1]
