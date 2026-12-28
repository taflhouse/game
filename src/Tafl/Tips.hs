{-# LANGUAGE OverloadedStrings #-}
-- | Study positions shown in the Learn section and on the home page.
--
-- Each tip carries a publish date and stays hidden until that day, so a batch
-- can be merged at once and released on a schedule. The test suite replays
-- every line through the engine and checks the tip's 'Claim'. See
-- docs/content-strategy.md for the calendar and the writing rules.
module Tafl.Tips
  ( Tip(..)
  , Claim(..)
  , allTips
  , publishedTips
  , lookupPublishedTip
  , tipBoard
  , tipState
  , tipMoves
    -- * Square names
  , squareAt
  , squareName
  ) where

import Data.List (sortBy)
import Data.Ord (Down(..), comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V

import Tafl.Board
import Tafl.Game (initialState)
import Tafl.Game.State (GameState(..))
import Tafl.Rules (BoardVariant(..))

-- | What a tip promises about its first move, checked by the test suite.
data Claim
  = WinsNow          -- ^ the first move ends the game
  | ForcesWin        -- ^ every reply leaves a winning move
  | StopsEscape      -- ^ the king was about to win. No reply wins or takes the piece that moved
  | Takes Int        -- ^ the first move captures this many pieces
  | Forks            -- ^ it captures nothing, and every reply leaves a capture
  | StopsCapture     -- ^ a piece was about to be captured, and no reply captures anything
  | StandsSafe       -- ^ the moved piece survives, and no single reply takes it
  deriving (Eq, Show)

data Tip = Tip
  { tipId        :: Text            -- ^ URL slug; never change once published
  , tipDate      :: Text            -- ^ first day shown, as YYYY-MM-DD (UTC)
  , tipVariant   :: BoardVariant
  , tipSide      :: Side            -- ^ side to move
  , tipTitle     :: Text
  , tipTask      :: Text            -- ^ the task, without the side
  , tipIntro     :: Text
  , tipAttackers :: [Text]          -- ^ squares, e.g. "d3"
  , tipDefenders :: [Text]
  , tipKing      :: Text
  , tipLine      :: [(Text, Text, Text)]  -- ^ from, to, note; sides alternate
  , tipQuestion  :: Text
  , tipAnswer    :: Text
  , tipClaim     :: Claim
  }

-- | Tips whose day has come, newest first. The argument may be a full ISO
-- timestamp; only the date part counts. An empty date publishes nothing.
publishedTips :: Text -> [Tip]
publishedTips now =
  sortBy (comparing (Down . tipDate)) (filter ((<= T.take 10 now) . tipDate) allTips)

lookupPublishedTip :: Text -> Text -> Maybe Tip
lookupPublishedTip now tid = case filter ((== tid) . tipId) (publishedTips now) of
  t : _ -> Just t
  []    -> Nothing

-- | File letter from the left, rank number from the bottom.
squareAt :: Int -> Text -> Coords
squareAt n sq = case T.unpack sq of
  f : r | [(rank, "")] <- reads r -> Coords (n - rank) (fromEnum f - fromEnum 'a')
  _ -> error ("Tafl.Tips.squareAt: " <> T.unpack sq)

squareName :: Int -> Coords -> Text
squareName n (Coords r c) = T.cons (toEnum (fromEnum 'a' + c)) (T.pack (show (n - r)))

tipSize :: Tip -> Int
tipSize = boardSize . gsBoard . initialState . tipVariant

tipBoard :: Tip -> Board
tipBoard t = V.generate n (\r -> V.generate n (\c -> at (Coords r c)))
  where
    n = tipSize t
    placed = [ (squareAt n s, Attacker) | s <- tipAttackers t ]
          ++ [ (squareAt n s, Defender) | s <- tipDefenders t ]
          ++ [ (squareAt n (tipKing t), King) ]
    at sq = maybe Empty id (lookup sq placed)

-- | The position as an engine state, with the right side to move.
tipState :: Tip -> GameState
tipState t = (initialState (tipVariant t))
  { gsBoard = tipBoard t
  , gsBoardHistory = mempty
  , gsTurn = case tipSide t of
      AttackerSide -> 0
      DefenderSide -> 1
  }

tipMoves :: Tip -> [MoveAction]
tipMoves t = [ MoveAction (squareAt n a) (squareAt n b) | (a, b, _) <- tipLine t ]
  where n = tipSize t

-- ---------------------------------------------------------------------------
-- The tips. Within one date, the first listed is shown first.
-- ---------------------------------------------------------------------------

allTips :: [Tip]
allTips =
  [ Tip
      { tipId = "the-kings-fork"
      , tipDate = "2026-12-27"
      , tipVariant = Brandubh
      , tipSide = DefenderSide
      , tipTitle = "The king\8217s fork"
      , tipTask = "win in two"
      , tipIntro = "The attackers have spent their tempo walling the north. One step south puts the king on an open edge with a clear road to two corners."
      , tipAttackers = ["a3", "b6", "c7", "e6", "f4", "g3"]
      , tipDefenders = ["c3", "e5"]
      , tipKing = "d3"
      , tipLine =
          [ ("d3", "d1", "From the edge, the king threatens both a1 and g1.")
          , ("b6", "b1", "The attackers close the western road.")
          , ("d1", "g1", "The king walks out through the eastern corner.")
          ]
      , tipQuestion = "Why the attackers cannot defend"
      , tipAnswer = "A single move can\8217t close both roads. Capturing the king there takes an attacker on each side of him, and only one can arrive in time."
      , tipClaim = ForcesWin
      }
  , Tip
      { tipId = "two-roads-to-the-edge"
      , tipDate = "2026-12-27"
      , tipVariant = Tablut
      , tipSide = DefenderSide
      , tipTitle = "Two roads to the edge"
      , tipTask = "win in two"
      , tipIntro = "Any edge square lets the king escape on this board. One step south puts him on a row with both ends open."
      , tipAttackers = ["b4", "g4", "d6", "a7", "h8", "f1"]
      , tipDefenders = ["d2", "e6", "c7"]
      , tipKing = "d4"
      , tipLine =
          [ ("d4", "d3", "From here, the king threatens both a3 and i3.")
          , ("a7", "a3", "The attackers close the western end.")
          , ("d3", "i3", "The king walks out on the eastern side.")
          ]
      , tipQuestion = "How attackers prevent it"
      , tipAnswer = "Keep a piece on every row and column the king could step onto. Blocking comes too late once he stands on a line with two clear ends."
      , tipClaim = ForcesWin
      }
  , Tip
      { tipId = "raise-a-shield-wall"
      , tipDate = "2026-12-27"
      , tipVariant = Classic
      , tipSide = AttackerSide
      , tipTitle = "Raise a shield wall"
      , tipTask = "win three pieces"
      , tipIntro = "The defenders on d1, e1 and f1 have attackers in front of them. Closing the open end takes the whole row."
      , tipAttackers = ["c1", "d2", "e2", "f2", "g5", "b8", "j8"]
      , tipDefenders = ["d1", "e1", "f1", "e6", "f7"]
      , tipKing = "f6"
      , tipLine = [ ("g5", "g1", "With both ends closed, all three defenders leave the board.") ]
      , tipQuestion = "What a shield wall needs"
      , tipAnswer = "A row needs at least two pieces, an enemy facing each one and both ends closed. A shield wall never captures the king."
      , tipClaim = Takes 3
      }
  , Tip
      { tipId = "one-move-two-captures"
      , tipDate = "2026-12-27"
      , tipVariant = Tawlbwrdd
      , tipSide = DefenderSide
      , tipTitle = "Capture twice in one move"
      , tipTask = "win two pieces"
      , tipIntro = "A piece can capture in every direction from the square where it lands. Look for an empty square with a target on each side."
      , tipAttackers = ["d4", "f4", "e10", "i6", "b7"]
      , tipDefenders = ["e8", "c4", "g4", "f7"]
      , tipKing = "f6"
      , tipLine = [ ("e8", "e4", "The attackers on d4 and f4 are both caught.") ]
      , tipQuestion = "How to spot the square"
      , tipAnswer = "Look for two enemies with a gap between them. Moving into it captures both when your pieces hold the far sides."
      , tipClaim = Takes 2
      }
  , Tip
      { tipId = "corners-capture-for-you"
      , tipDate = "2027-01-05"
      , tipVariant = Classic
      , tipSide = DefenderSide
      , tipTitle = "Corners capture for you"
      , tipTask = "win a piece"
      , tipIntro = "An empty corner counts as an enemy to any piece beside it. A single defender is enough to take the attacker on b1."
      , tipAttackers = ["b1", "h4", "e2", "e8", "b7"]
      , tipDefenders = ["c5", "e6", "g5"]
      , tipKing = "e5"
      , tipLine = [ ("c5", "c1", "The attacker on b1 is caught between the defender and the corner.") ]
      , tipQuestion = "When the corner turns on you"
      , tipAnswer = "Attackers use the corners in the same way. Think twice before leaving a defender on b1, a2 or their mirror squares."
      , tipClaim = Takes 1
      }
  , Tip
      { tipId = "catch-the-king-by-the-throne"
      , tipDate = "2027-01-19"
      , tipVariant = Brandubh
      , tipSide = AttackerSide
      , tipTitle = "Catch the king by the throne"
      , tipTask = "win in one"
      , tipIntro = "A king beside the empty throne can be captured by three attackers. The throne closes the fourth side."
      , tipAttackers = ["c3", "e3", "a2", "f5"]
      , tipDefenders = ["b5", "e6"]
      , tipKing = "d3"
      , tipLine = [ ("a2", "d2", "Three attackers and the empty throne hold every side of the king.") ]
      , tipQuestion = "When defenders can relax"
      , tipAnswer = "Resting beside the throne is safe while a defender holds one side. In the open, two attackers are enough to capture the king."
      , tipClaim = WinsNow
      }
  , Tip
      { tipId = "the-empty-throne-is-armed"
      , tipDate = "2027-02-02"
      , tipVariant = Lewis
      , tipSide = DefenderSide
      , tipTitle = "The empty throne is armed"
      , tipTask = "win a piece"
      , tipIntro = "Once the king leaves, his throne helps to capture anything beside it. The attacker on e6 has wandered too close."
      , tipAttackers = ["e6", "b4", "f10", "j7"]
      , tipDefenders = ["d9", "g8", "h5"]
      , tipKing = "h3"
      , tipLine = [ ("d9", "d6", "The attacker is caught between the defender and the empty throne.") ]
      , tipQuestion = "Which side the throne helps"
      , tipAnswer = "An empty throne works for whoever makes the capture. Defenders standing beside it are in the same danger."
      , tipClaim = Takes 1
      }
  , Tip
      { tipId = "win-without-a-corner"
      , tipDate = "2027-02-16"
      , tipVariant = Classic
      , tipSide = DefenderSide
      , tipTitle = "Win without a corner"
      , tipTask = "win in one"
      , tipIntro = "A king on the edge wins if his defenders form a wall that can never be broken. Here the fort is one piece short."
      , tipAttackers = ["d3", "c1", "i4", "f8", "j2", "b7"]
      , tipDefenders = ["e1", "f2", "g2", "h5", "c8"]
      , tipKing = "f1"
      , tipLine = [ ("h5", "h1", "The fort is sealed and the defenders win.") ]
      , tipQuestion = "What makes the fort legal"
      , tipAnswer = "The king needs a place on the edge and a spare square, here g1. Every defender in the wall must be safe from capture."
      , tipClaim = WinsNow
      }
  , Tip
      { tipId = "walk-between-enemies"
      , tipDate = "2027-03-02"
      , tipVariant = Line
      , tipSide = DefenderSide
      , tipTitle = "Walk between enemies"
      , tipTask = "find the safe square"
      , tipIntro = "Only the side that moves can capture. A defender may stop between two attackers without being taken."
      , tipAttackers = ["d4", "f4", "b9", "j5", "g10"]
      , tipDefenders = ["e8", "g6", "f7"]
      , tipKing = "f6"
      , tipLine = [ ("e8", "e4", "The defender stands between two attackers and stays on the board.") ]
      , tipQuestion = "How long the square stays safe"
      , tipAnswer = "An attacker has to step away and come back to make the capture. You get a move in between."
      , tipClaim = StandsSafe
      }
  , Tip
      { tipId = "aim-for-the-second-rank"
      , tipDate = "2027-03-16"
      , tipVariant = AleaEvangelii
      , tipSide = DefenderSide
      , tipTitle = "Aim for the second rank"
      , tipTask = "win in two"
      , tipIntro = "Each corner of this board covers four squares. The second rank leads to a corner as directly as the edge does."
      , tipAttackers = ["e10", "n11", "j14", "d7", "q9", "g15"]
      , tipDefenders = ["h9", "l12"]
      , tipKing = "j5"
      , tipLine =
          [ ("j5", "j2", "The king threatens the corner squares b2 and r2.")
          , ("e10", "e2", "The attackers close the western road.")
          , ("j2", "r2", "The king steps into the eastern corner.")
          ]
      , tipQuestion = "What this means for attackers"
      , tipAnswer = "Guarding the edge alone leaves the second rank and file open. Set your blockers one line further in."
      , tipClaim = ForcesWin
      }
  , Tip
      { tipId = "let-the-king-fight"
      , tipDate = "2027-03-30"
      , tipVariant = Parlett
      , tipSide = DefenderSide
      , tipTitle = "Let the king fight"
      , tipTask = "win a piece"
      , tipIntro = "The king captures like any defender. With few pieces nearby on a wide board, he is often the closest one to the fight."
      , tipAttackers = ["h9", "d5", "k6", "g3", "b10"]
      , tipDefenders = ["i9", "e7", "c9"]
      , tipKing = "g12"
      , tipLine = [ ("g12", "g9", "The attacker on h9 is caught between the king and the defender.") ]
      , tipQuestion = "The risk in using him"
      , tipAnswer = "Check the four squares around his landing place first. A capture is worth little if the attackers can close in on him."
      , tipClaim = Takes 1
      }
  , Tip
      { tipId = "end-the-wall-at-a-corner"
      , tipDate = "2027-04-13"
      , tipVariant = DamienWalker
      , tipSide = AttackerSide
      , tipTitle = "End the wall at a corner"
      , tipTask = "win two pieces"
      , tipIntro = "A corner can close one end of a shield wall. The attackers need one more piece to finish the row."
      , tipAttackers = ["b2", "c2", "d9", "m5", "k12"]
      , tipDefenders = ["b1", "c1", "h10", "f8"]
      , tipKing = "h8"
      , tipLine = [ ("d9", "d1", "With the corner holding the other end, both defenders are taken.") ]
      , tipQuestion = "Where to watch for it"
      , tipAnswer = "Any row of defenders that touches a corner square is half trapped. Break the row up before the attackers stand in front of it."
      , tipClaim = Takes 2
      }
  , Tip
      { tipId = "leave-a-gap-by-the-corner"
      , tipDate = "2027-04-27"
      , tipVariant = Lewis
      , tipSide = AttackerSide
      , tipTitle = "Leave a gap by the corner"
      , tipTask = "stop the king"
      , tipIntro = "The king has a clear road along the edge to a1. Block it two squares from the corner."
      , tipAttackers = ["c5", "b6", "f1", "h5", "e7"]
      , tipDefenders = ["g4", "d8"]
      , tipKing = "e1"
      , tipLine = [ ("c5", "c1", "The blocker closes the road and stays out of the corner\8217s reach.") ]
      , tipQuestion = "Why b1 is the wrong square"
      , tipAnswer = "A blocker on b1 stands beside the empty corner. The king steps to c1, captures it against the corner and threatens a1 again."
      , tipClaim = StopsEscape
      }
  , Tip
      { tipId = "catch-the-king-in-the-open"
      , tipDate = "2027-05-11"
      , tipVariant = Tablut
      , tipSide = AttackerSide
      , tipTitle = "Catch the king outside"
      , tipTask = "win in one"
      , tipIntro = "Away from his throne, the king falls to two attackers. One already stands above him."
      , tipAttackers = ["d7", "a5", "f3", "h6", "g8", "b2"]
      , tipDefenders = ["f6", "e3", "c7"]
      , tipKing = "d6"
      , tipLine = [ ("a5", "d5", "The king is trapped between two attackers.") ]
      , tipQuestion = "Where he is safer"
      , tipAnswer = "The throne is the king\8217s best cover. Keep him beside it until a path to the edge opens."
      , tipClaim = WinsNow
      }
  , Tip
      { tipId = "fork-two-attackers"
      , tipDate = "2027-05-25"
      , tipVariant = Tawlbwrdd
      , tipSide = DefenderSide
      , tipTitle = "Fork two attackers"
      , tipTask = "win a piece in two"
      , tipIntro = "A defender can stand safely between two enemies. From there it threatens them both."
      , tipAttackers = ["d4", "f4", "i7", "b6", "j3"]
      , tipDefenders = ["e9", "c9", "g8"]
      , tipKing = "f6"
      , tipLine =
          [ ("e9", "e4", "Other defenders can now reach c4 and g4.")
          , ("f4", "f2", "One attacker runs.")
          , ("c9", "c4", "The one on d4 is captured.")
          ]
      , tipQuestion = "How to prepare a fork"
      , tipAnswer = "Look for two attackers with a gap between them. Keep a defender free to reach the far side of each."
      , tipClaim = Forks
      }
  , Tip
      { tipId = "bar-a-corner-with-three"
      , tipDate = "2027-06-08"
      , tipVariant = Classic
      , tipSide = AttackerSide
      , tipTitle = "Bar a corner with three"
      , tipTask = "stop the king"
      , tipIntro = "The king is about to slip along the edge to a1. Two attackers on a3 and b2 already guard the corner from above."
      , tipAttackers = ["a3", "b2", "c8", "h1", "g9", "j5"]
      , tipDefenders = ["e4", "g3"]
      , tipKing = "e1"
      , tipLine = [ ("c8", "c1", "The diagonal is complete, with no piece in it that defenders can capture.") ]
      , tipQuestion = "When to build one"
      , tipAnswer = "Closing all four corners this way uses twelve attackers. Start early, before a defender settles near one."
      , tipClaim = StopsEscape
      }
  , Tip
      { tipId = "attack-from-behind-the-line"
      , tipDate = "2027-06-22"
      , tipVariant = Line
      , tipSide = DefenderSide
      , tipTitle = "Attack from behind the line"
      , tipTask = "win a piece"
      , tipIntro = "The attackers are closing in from the north. One defender has already slipped past them."
      , tipAttackers = ["e9", "f9", "g9", "d7", "i6"]
      , tipDefenders = ["f8", "j10", "g5"]
      , tipKing = "f6"
      , tipLine = [ ("j10", "f10", "The attacker on f9 is caught from behind.") ]
      , tipQuestion = "What a piece outside is worth"
      , tipAnswer = "Attackers hesitate to advance with a defender at their back. Send one through early, while the gaps are wide."
      , tipClaim = Takes 1
      }
  , Tip
      { tipId = "build-a-tower"
      , tipDate = "2027-07-06"
      , tipVariant = DamienWalker
      , tipSide = DefenderSide
      , tipTitle = "Build a tower"
      , tipTask = "save a piece"
      , tipIntro = "An attacker is ready to land on g11 and capture the defender on f11. Four pieces in a square protect each other."
      , tipAttackers = ["e11", "f9", "g13", "m5", "k3"]
      , tipDefenders = ["f10", "g10", "f11", "m11"]
      , tipKing = "h8"
      , tipLine = [ ("m11", "g11", "With the square complete, none of its pieces can be captured.") ]
      , tipQuestion = "When to break it up"
      , tipAnswer = "A tower is only strong while it stands still. Use it to meet a threat, then get moving again."
      , tipClaim = StopsCapture
      }
  , Tip
      { tipId = "punish-a-careless-opening"
      , tipDate = "2027-07-20"
      , tipVariant = Brandubh
      , tipSide = DefenderSide
      , tipTitle = "Punish a careless opening"
      , tipTask = "win a piece"
      , tipIntro = "The attackers opened by sliding a piece from d2 to g2. It now stands beside an empty corner."
      , tipAttackers = ["d7", "d6", "a4", "b4", "f4", "g4", "d1", "g2"]
      , tipDefenders = ["d5", "c4", "e4", "d3"]
      , tipKing = "d4"
      , tipLine = [ ("d3", "g3", "The attacker is caught between the defender and the corner.") ]
      , tipQuestion = "A better first move"
      , tipAnswer = "Attackers can play d2 to e2 instead. The piece begins to close the e-file and stays clear of the corners."
      , tipClaim = Takes 1
      }
  ]
