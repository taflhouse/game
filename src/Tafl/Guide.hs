{-# LANGUAGE OverloadedStrings #-}
-- | The rules pages. Each diagram is a position and one move, and the tests
-- play it to check that the engine does what the caption says.
module Tafl.Guide
  ( Section(..)
  , Diagram(..)
  , Shows(..)
  , rulesGuide
  , rulesSources
  , diagramState
  , diagramMove
  , placePieces
  ) where

import Data.Text (Text)
import qualified Data.Vector as V

import Tafl.Board
import Tafl.Game (initialState)
import Tafl.Game.State (GameState(..))
import Tafl.Rules (BoardVariant(..))
import Tafl.Tips (squareAt)

data Section = Section
  { secTitle   :: Text
  , secText    :: [Text]
  , secDiagram :: Maybe Diagram
  }

data Diagram = Diagram
  { dgAttackers :: [Text]        -- ^ squares, e.g. "d3"
  , dgDefenders :: [Text]
  , dgKing      :: Text
  , dgSide      :: Side
  , dgMove      :: (Text, Text)
  , dgShows     :: Shows
  , dgCaption   :: Text
  }

data Shows
  = Removes [Text]               -- ^ exactly these pieces, and play goes on
  | Wins                         -- ^ the side that moved wins
  deriving (Eq, Show)

diagramState :: BoardVariant -> Diagram -> GameState
diagramState v d = placePieces v (dgSide d) (dgAttackers d) (dgDefenders d) (dgKing d)

-- | A position to play from: the side to move, attackers, defenders and king.
placePieces :: BoardVariant -> Side -> [Text] -> [Text] -> Text -> GameState
placePieces v side attackers defenders king = gs0
  { gsBoard = V.generate n (\r -> V.generate n (\c -> maybe Empty id (lookup (Coords r c) placed)))
  , gsBoardHistory = mempty
  , gsTurn = if side == AttackerSide then 0 else 1
  }
  where
    gs0 = initialState v
    n = boardSize (gsBoard gs0)
    placed = [ (squareAt n s, Attacker) | s <- attackers ]
          ++ [ (squareAt n s, Defender) | s <- defenders ]
          ++ [ (squareAt n king, King) ]

diagramMove :: BoardVariant -> Diagram -> MoveAction
diagramMove v d = MoveAction (squareAt n a) (squareAt n b)
  where
    (a, b) = dgMove d
    n = boardSize (gsBoard (initialState v))

-- | Empty for the boards that follow the Copenhagen rules.
rulesGuide :: BoardVariant -> [Section]
rulesGuide v = case v of
  Classic  -> copenhagenGuide
  Tablut   -> tablutGuide
  Brandubh -> brandubhGuide
  _        -> []

-- | Name and address of what the rules were checked against.
rulesSources :: BoardVariant -> [(Text, Text)]
rulesSources v = case v of
  Classic ->
    [ ("Copenhagen rules, Aage Nielsen", "https://aagenielsen.dk/copenhagen_rules.php")
    , walker ]
  Tablut ->
    [ ("Tablut rules, Aage Nielsen", "https://aagenielsen.dk/tablut_rules.php")
    , walker ]
  Brandubh ->
    [ ("Brandubh rules, Aage Nielsen", "https://aagenielsen.dk/brandubh_rules.php")
    , walker ]
  _ -> []
  where
    walker = ("A Rule Book for Hnefatafl, Damian Walker", "https://web.archive.org/web/20210719084529/http://tafl.cyningstan.com/page/20/a-rule-book-for-hnefatafl")

copenhagenGuide :: [Section]
copenhagenGuide =
  [ Section "Setup and aim"
      [ "Twenty-four attackers surround twelve defenders and a king. The attackers move first."
      , "Capturing the king wins the game for the attackers. The defenders win by bringing him to any corner."
      ] Nothing
  , Section "Moving"
      [ "Pieces move like a rook in chess, any distance along a row or column without jumping."
      , "Only the king may stop on the throne in the centre or on a corner. Other pieces can pass over the throne while it is empty."
      ] Nothing
  , Section "Capturing"
      [ "Trap an enemy piece between two of yours to remove it. The trap has to be closed by your own move, and stepping between two enemies is safe."
      , "The king helps with captures. Corners count as an enemy to every piece beside them. The throne is hostile to attackers at all times, and to defenders when it stands empty."
      ] (Just Diagram
        { dgAttackers = ["e8", "c4", "h3"], dgDefenders = ["d8", "f10", "g5"], dgKing = "f6"
        , dgSide = DefenderSide, dgMove = ("f10", "f8"), dgShows = Removes ["e8"]
        , dgCaption = "A defender arrives on f8 and removes the attacker on e8." })
  , Section "Shield walls"
      [ "A line of two or more pieces along the edge can be taken in a single move. Every piece in it needs an enemy directly in front."
      , "The capturing move must land on the edge beside the line, with the far end already blocked by a piece or corner. A king in the row stays on the board while his neighbours are removed."
      ] (Just Diagram
        { dgAttackers = ["c1", "d2", "e2", "f5"], dgDefenders = ["d1", "e1", "g8"], dgKing = "f6"
        , dgSide = AttackerSide, dgMove = ("f5", "f1"), dgShows = Removes ["d1", "e1"]
        , dgCaption = "Landing on f1 takes both defenders on the edge." })
  , Section "Capturing the king"
      [ "The king falls when attackers stand on all four sides of him. Next to the empty throne, three attackers on the remaining sides are enough."
      , "He can't be captured on the edge."
      ] (Just Diagram
        { dgAttackers = ["b8", "c9", "c7", "d3"], dgDefenders = ["g8", "f4"], dgKing = "c8"
        , dgSide = AttackerSide, dgMove = ("d3", "d8"), dgShows = Wins
        , dgCaption = "The attacker on d8 closes the last side." })
  , Section "Exit forts"
      [ "The defenders also win by building an unbreakable wall around their king at the edge. He needs at least one empty square to move to inside it."
      ] (Just Diagram
        { dgAttackers = ["d1", "i1", "d3", "h4"], dgDefenders = ["e1", "f2", "h1", "g7"], dgKing = "f1"
        , dgSide = DefenderSide, dgMove = ("g7", "g2"), dgShows = Wins
        , dgCaption = "The defender on g2 finishes the fort." })
  , Section "Other endings"
      [ "Attackers win by enclosing the king and every defender in an unbroken ring."
      , "A position that occurs three times with the same side to move loses for the defenders. Any side left without a legal move also loses."
      ] Nothing
  , Section "Where these rules come from"
      [ "Aage Nielsen, Adam Bartley and Tim Millar published the Copenhagen rules in 2012. Endless repetition is a loss for the defenders in the published text. Taflhouse applies that when a position occurs for the third time."
      ] Nothing
  ]

tablutGuide :: [Section]
tablutGuide =
  [ Section "Setup and aim"
      [ "Sixteen attackers face eight defenders and a king. The attackers move first."
      , "The king escapes on any square at the edge of the board. Attackers win by capturing him."
      ] (Just Diagram
        { dgAttackers = ["f2", "g8", "c6", "h6"], dgDefenders = ["e6", "d5"], dgKing = "g4"
        , dgSide = DefenderSide, dgMove = ("g4", "g1"), dgShows = Wins
        , dgCaption = "The king reaches g1 and wins." })
  , Section "Moving"
      [ "Every piece travels any distance along a row or column without jumping."
      , "Only the king may stop on the throne in the centre. Others can pass over it while it is empty. Corners are ordinary squares."
      ] Nothing
  , Section "Capturing"
      [ "Trap an enemy piece between two of yours to remove it. Stepping between two enemies is safe."
      , "The king helps with captures. The throne is hostile to attackers at all times, and to defenders when it stands empty."
      ] Nothing
  , Section "Capturing the king"
      [ "In the open, two attackers on opposite sides capture him like any other piece."
      , "On the throne he falls to four attackers. Next to it, three on the remaining sides are enough."
      ] (Just Diagram
        { dgAttackers = ["b6", "d1", "g7"], dgDefenders = ["g3", "e3"], dgKing = "c6"
        , dgSide = AttackerSide, dgMove = ("d1", "d6"), dgShows = Wins
        , dgCaption = "Two attackers capture the king away from the throne." })
  , Section "Other endings"
      [ "Attackers also win by enclosing the king and every defender in an unbroken ring."
      , "A position that occurs three times with the same side to move loses for the defenders. Any side left without a legal move also loses."
      ] Nothing
  , Section "Where sources differ"
      [ "Carl Linnaeus described the game in Latin in 1732 and left some gaps. He didn't record who moves first, for example."
      , "His examples of the king escaping all end at the edge. Some modern versions use the corners instead."
      , "An English translation from 1811 wrongly said two attackers couldn't capture the king. Many versions that need four grew out of that mistake."
      , "Damian Walker bars the king from returning to his throne, and calls a repeated position a draw. Taflhouse follows Aage Nielsen on both points."
      ] Nothing
  ]

brandubhGuide :: [Section]
brandubhGuide =
  [ Section "Setup and aim"
      [ "Eight attackers face four defenders and a king. The attackers move first."
      , "The king escapes at any corner. Attackers win by capturing him."
      ] (Just Diagram
        { dgAttackers = ["c2", "e6", "b5", "g4"], dgDefenders = ["d5", "c4"], dgKing = "a3"
        , dgSide = DefenderSide, dgMove = ("a3", "a1"), dgShows = Wins
        , dgCaption = "The king walks along the edge into the corner." })
  , Section "Moving"
      [ "Every piece travels any distance along a row or column without jumping."
      , "Only the king may stop on the throne in the centre or on a corner. Others can pass over the throne while it is empty."
      ] Nothing
  , Section "Capturing"
      [ "Trap an enemy piece between two of yours to remove it. Stepping between two enemies is safe."
      , "The king helps with captures. Corners count as an enemy to every piece beside them. The throne is hostile to attackers at all times, and to defenders when it stands empty."
      ] Nothing
  , Section "Capturing the king"
      [ "In the open, two attackers on opposite sides capture him like any other piece. A corner can take the place of one."
      , "On the throne he falls to four attackers. Next to it, three on the remaining sides are enough."
      ] (Just Diagram
        { dgAttackers = ["c5", "e6", "g3"], dgDefenders = ["d5", "f4"], dgKing = "b1"
        , dgSide = AttackerSide, dgMove = ("c5", "c1"), dgShows = Wins
        , dgCaption = "The attacker on c1 traps the king against the corner." })
  , Section "Other endings"
      [ "Attackers also win by enclosing the king and every defender in an unbroken ring."
      , "A position that occurs three times with the same side to move loses for the defenders. Any side left without a legal move also loses."
      ] Nothing
  , Section "Where sources differ"
      [ "No medieval rules survive. Irish stories give the numbers, five pieces against eight, and the boards found there have seven squares along each side."
      , "Modern rules fill the gaps from Tablut. The World Tafl Federation lets two attackers capture the king next to his throne, and Damian Walker calls a repeated position a draw. Taflhouse follows Aage Nielsen on both points."
      ] Nothing
  ]
