{-# LANGUAGE OverloadedStrings #-}
-- | The interactive lessons, in one tutorial for each set of rules. The tests
-- play every lesson to the end and check what it says about its positions.
module Tafl.Lessons
  ( -- * Types
    TutorialLesson(..)
  , TutorialStep(..)
  , StepKind(..)
  , Goal(..)
  , meetsGoal
    -- * Registry
  , allLessons
  , tutorials
  , tutorialFor
  , tutorialLessons
  , lookupLesson
  , nextLesson
  , escapeSquares
  ) where

import Data.Maybe (listToMaybe)
import Data.Text (Text)

import Tafl.Board
import Tafl.Game (act, initialState)
import Tafl.Game.Move (getPossibleActions)
import Tafl.Game.State (GameResult(..), GameState(..))
import Tafl.Guide (placePieces)
import Tafl.Rules (BoardVariant(..), RuleSet(..))
import Tafl.Tips (squareAt)

-- ---------------------------------------------------------------------------
-- Types
-- ---------------------------------------------------------------------------

data TutorialLesson = TutorialLesson
  { tlId          :: Text           -- ^ saved in the player's progress; never change once published
  , tlFolder      :: Text           -- ^ the address is /learn/<folder>/<id>
  , tlTitle       :: Text
  , tlDescription :: Text
  , tlVariant     :: BoardVariant   -- ^ the tutorial it belongs to
  , tlStart       :: GameState
  , tlSteps       :: [TutorialStep]
  }

data TutorialStep = TutorialStep
  { tsInstruction :: Text
  , tsDetail      :: Maybe Text
  , tsHint        :: Maybe Text
  , tsSide        :: Side
  , tsKind        :: StepKind
  , tsPosition    :: Maybe GameState   -- ^ a new position. Nothing carries on from the last step
  , tsPulse       :: [Coords]          -- ^ squares to look at
  , tsGlow        :: [Coords]          -- ^ squares to go to
  }

data StepKind
  = InfoStep                              -- ^ nothing to do
  | MoveStep MoveAction (Maybe MoveAction)  -- ^ the only move allowed, and the reply to it
  | ChallengeStep Goal                    -- ^ any move that meets the goal
  deriving (Eq, Show)

data Goal
  = WinsGame
  | Takes [Coords]     -- ^ captures these pieces
  | LandsOn Coords
  | KeepsKingSafe      -- ^ the attackers can't capture the king with their next move
  | OpensTwoWays       -- ^ the king wins next turn, whatever the attackers do
  deriving (Eq, Show)

-- | Whether the move just played by a side met the goal.
meetsGoal :: Side -> Goal -> GameState -> Bool
meetsGoal side goal gs = case goal of
  WinsGame      -> wonBy side gs
  Takes squares -> all (`elem` gsCaptures gs) squares
  LandsOn sq    -> fmap to (gsLastAction gs) == Just sq
  KeepsKingSafe -> wonBy DefenderSide gs
                || not (finished (gsResult gs)) && not (any (wonBy AttackerSide) replies)
  OpensTwoWays  -> not (finished (gsResult gs)) && all kingWins replies
  where
    replies = map (act gs) (getPossibleActions gs)
    kingWins g = not (finished (gsResult g))
              && or [ wonBy DefenderSide (act g m)
                    | m <- getPossibleActions g, pieceAt (gsBoard g) (from m) == King ]

wonBy :: Side -> GameState -> Bool
wonBy side gs = finished (gsResult gs) && winner (gsResult gs) == Just side

-- ---------------------------------------------------------------------------
-- Registry
-- ---------------------------------------------------------------------------

allLessons :: [TutorialLesson]
allLessons = tablutLessons ++ brandubhLessons ++ copenhagenLessons

-- | The boards with a tutorial, in the order to learn them.
tutorials :: [BoardVariant]
tutorials = [Tablut, Brandubh, Classic]

-- | The tutorial that teaches a board's rules.
tutorialFor :: BoardVariant -> BoardVariant
tutorialFor v
  | v `elem` tutorials = v
  | otherwise          = Classic

tutorialLessons :: BoardVariant -> [TutorialLesson]
tutorialLessons v = filter ((== v) . tlVariant) allLessons

lookupLesson :: Text -> Maybe TutorialLesson
lookupLesson lid = listToMaybe (filter ((== lid) . tlId) allLessons)

-- | The next lesson of the same tutorial.
nextLesson :: TutorialLesson -> Maybe TutorialLesson
nextLesson l = listToMaybe (drop 1 (dropWhile ((/= tlId l) . tlId) (tutorialLessons (tlVariant l))))

-- ---------------------------------------------------------------------------
-- Building blocks
-- ---------------------------------------------------------------------------

-- | Shorthand for the sides.
a, d :: Side
a = AttackerSide
d = DefenderSide

-- | A board, and the size its square names are read with.
data On = On BoardVariant Int

on :: BoardVariant -> On
on v = On v (boardSize (gsBoard (initialState v)))

sq :: On -> Text -> Coords
sq (On _ n) = squareAt n

mv :: On -> Text -> Text -> MoveAction
mv b x y = MoveAction (sq b x) (sq b y)

-- | A position: the side to move, attackers, defenders and king.
position :: On -> Side -> [Text] -> [Text] -> Text -> GameState
position (On v _) = placePieces v

opening :: On -> GameState
opening (On v _) = initialState v

-- | Text to read, with squares to point out.
say :: On -> Side -> Text -> [Text] -> [Text] -> TutorialStep
say b side txt pulse glow = TutorialStep
  { tsInstruction = txt, tsDetail = Nothing, tsHint = Nothing, tsSide = side, tsKind = InfoStep
  , tsPosition = Nothing, tsPulse = map (sq b) pulse, tsGlow = map (sq b) glow }

-- | One move to make, with both squares marked.
move :: On -> Side -> Text -> (Text, Text) -> Maybe (Text, Text) -> Text -> TutorialStep
move b side txt (x, y) reply hint = (say b side txt [x] [y])
  { tsKind = MoveStep (mv b x y) (uncurry (mv b) <$> reply), tsHint = Just hint }

-- | A move to find. The pieces to capture are marked.
find :: On -> Side -> Text -> Goal -> Text -> TutorialStep
find b side txt goal hint = (say b side txt [] [])
  { tsKind = ChallengeStep goal, tsHint = Just hint
  , tsPulse = case goal of { Takes squares -> squares; _ -> [] } }

-- | Marks the pieces a step talks about. In a step with a move to find, mark
-- pieces only: a marked empty square looks like the place to go.
marking :: On -> [Text] -> TutorialStep -> TutorialStep
marking b squares s = s { tsPulse = map (sq b) squares }

-- | Marks the whole edge of the board.
edge :: On -> TutorialStep -> TutorialStep
edge (On _ n) s = s
  { tsGlow = [ Coords r k | r <- [0 .. n - 1], k <- [0 .. n - 1], r `elem` [0, n - 1] || k `elem` [0, n - 1] ] }

-- | Adds a second line of text.
more :: TutorialStep -> Text -> TutorialStep
more s txt = s { tsDetail = Just txt }

-- | Starts a step from a new position.
at :: GameState -> TutorialStep -> TutorialStep
at gs s = s { tsPosition = Just gs }

-- | Marks every square where the king escapes.
escapes :: On -> [Text] -> TutorialStep -> TutorialStep
escapes b@(On v _) pulse s = s { tsPulse = map (sq b) pulse, tsGlow = escapeSquares v }

-- | Every square where the king escapes, even if a piece stands there at the start.
escapeSquares :: BoardVariant -> [Coords]
escapeSquares v =
  [ c | r <- [0 .. n - 1], k <- [0 .. n - 1], let c = Coords r k
      , if edgeEscape rules then nearEnd 1 r || nearEnd 1 k else nearEnd width r && nearEnd width k ]
  where
    start = initialState v
    rules = gsRules start
    width = cornerBaseWidth rules
    n = boardSize (gsBoard start)
    nearEnd w i = i < w || i >= n - w

-- | Points out every piece of one kind in the opening position.
showing :: On -> [Piece] -> TutorialStep -> TutorialStep
showing (On v n) pieces s = s
  { tsPulse = [ c | r <- [0 .. n - 1], k <- [0 .. n - 1], let c = Coords r k
                  , pieceAt (gsBoard (initialState v)) c `elem` pieces ] }

-- ---------------------------------------------------------------------------
-- Tablut: the basics, on 9x9
-- ---------------------------------------------------------------------------

tablutLessons :: [TutorialLesson]
tablutLessons =
  [ TutorialLesson
      { tlId = "board-and-pieces", tlFolder = "beginner", tlVariant = Tablut
      , tlTitle = "The Board and Pieces"
      , tlDescription = "Meet both sides and learn how each one wins."
      , tlStart = opening t
      , tlSteps =
          [ say t a "Tafl is a family of old board games about a king's escape. You'll learn on Tablut, the 9\xD7\&9 version." [] []
              `more` "Pieces move and capture the same way in the others."
          , showing t [Attacker] (say t a "Sixteen attackers start near the edges and move first." [] []
              `more` "Capturing the king wins them the game.")
          , showing t [Defender, King] (say t d "Eight defenders protect the king, marked with gold on his throne." [] [])
          , escapes t ["e5"] (say t d "The king wins by reaching any square along the edge." [] [])
          ]
      }
  , TutorialLesson
      { tlId = "movement", tlFolder = "beginner", tlVariant = Tablut
      , tlTitle = "How Pieces Move"
      , tlDescription = "Slide along rows and columns, then cross the throne."
      , tlStart = position t d ["f1", "f9", "a3", "i3"] ["b8"] "f3"
      , tlSteps =
          [ say t d "Every piece moves any distance along a row or column." ["b8"]
              ["a8", "c8", "d8", "e8", "f8", "g8", "h8", "i8", "b9", "b7", "b6", "b5", "b4", "b3", "b2", "b1"]
              `more` "Pieces can't jump or move diagonally."
          , move t d "Move the defender down to the green square." ("b8", "b5") Nothing
              "Click the defender, then the green square below it."
          , say t d "The square in the middle is the throne. Only the king may stop there." ["e5"] []
          , move t d "Other pieces can pass over the throne while it is empty. Slide the defender across." ("b5", "h5") Nothing
              "Click the defender, then the green square on the far side of the throne."
          , (find t d "Now bring the defender to the flashing square." (LandsOn (sq t "h2"))
              "The flashing square is below the defender.") { tsGlow = [sq t "h2"] }
          ]
      }
  , TutorialLesson
      { tlId = "first-escape", tlFolder = "beginner", tlVariant = Tablut
      , tlTitle = "Escape with the King"
      , tlDescription = "Bring the king to the edge of the board and win."
      , tlStart = position t d ["c6", "f8", "f2"] ["e6", "d4"] "f6"
      , tlSteps =
          [ escapes t ["f6"] (say t d "The defenders win as soon as their king stops on an edge square." [] [])
              `more` "Corners are ordinary squares in Tablut."
          , move t d "Nothing stands between the king and the right edge. Take him there." ("f6", "i6") Nothing
              "Click the king, then the green square at the end of his row."
          , at (position t d ["b6", "c8", "f6", "g3"] ["d5", "e7"] "c6")
              (marking t ["b6", "c8", "f6"] (find t d "Here the attackers close three sides. Find the king's way out." WinsGame
                "Look down the column below the king."))
          ]
      }
  , TutorialLesson
      { tlId = "capturing", tlFolder = "beginner", tlVariant = Tablut
      , tlTitle = "Trap and Capture"
      , tlDescription = "Take enemy pieces by closing in from two sides."
      , tlStart = position t d ["e7", "c3", "e9", "a5", "i5", "e1"] ["d7", "g7", "c4", "i2"] "e5"
      , tlSteps =
          [ say t d "Capture an enemy by trapping it between two of your pieces." ["d7", "e7", "g7"] ["f7"]
              `more` "The trap works along a row or column. Diagonals don't count."
          , move t d "Move the defender next to the attacker to close the trap." ("g7", "f7") Nothing
              "Click the defender on the right, then the green square."
          , find t d "Capture the other attacker near the bottom left." (Takes [sq t "c3"])
              "One defender already stands above it. Bring another below."
          , at (position t d ["d7", "f7", "a5", "i5", "e1"] ["e8", "g4"] "e5")
              (move t d "Stepping between two enemies is safe. Try it with your defender." ("e8", "e7") Nothing
                "Click the defender, then the green square between the attackers.")
          ]
      }
  , TutorialLesson
      { tlId = "special-squares", tlFolder = "beginner", tlVariant = Tablut
      , tlTitle = "Capture Against the Throne"
      , tlDescription = "Let the empty throne take the place of a second piece."
      , tlStart = position t d ["e6", "f5", "c1", "c9", "a3", "i3"] ["e8", "g8"] "c3"
      , tlSteps =
          [ say t d "An empty throne helps you capture. One piece is enough to trap an enemy standing beside it." ["e6", "f5"] ["e5"]
          , move t d "Trap the upper attacker against the throne." ("e8", "e7") Nothing
              "Click the defender above the attacker, then the green square."
          , find t d "Capture the attacker on the right the same way." (Takes [sq t "f5"])
              "Bring a defender down to the far side of the attacker."
          , at (position t a ["c8", "g1", "g9", "a3", "i3"] ["d5", "f7"] "g3")
              (find t a "Attackers can use the empty throne too. Play their side and take the defender beside it." (Takes [sq t "d5"])
                "The attacker at the top can drop in to the left of the defender.")
          ]
      }
  , TutorialLesson
      { tlId = "defending-king", tlFolder = "intermediate", tlVariant = Tablut
      , tlTitle = "Protecting the King"
      , tlDescription = "Spot a threat to your king and block it."
      , tlStart = position t d ["f4", "i4", "g7", "g2"] ["h8", "c5"] "g4"
      , tlSteps =
          [ say t d "In the open, two attackers on opposite sides capture the king." ["f4", "i4"] ["h4"]
              `more` "The attacker on the right can close the trap next turn."
          , move t d "Fill the gap with your defender." ("h8", "h4") Nothing
              "Click the defender near the top right, then the green square."
          , at (position t d ["d5", "e6", "e4", "h5"] ["g3", "c7"] "e5")
              (marking t ["d5", "e6", "e4"] (find t d "On the throne he only falls to four attackers. Three are in place. Stop the last one." KeepsKingSafe
                "Look at the open side of the throne."))
          , say t d "Avoid moving back and forth. The defenders lose when a position comes up for the third time." [] []
          ]
      }
  , TutorialLesson
      { tlId = "escape-routes", tlFolder = "intermediate", tlVariant = Tablut
      , tlTitle = "Plan Your Escape"
      , tlDescription = "Open two ways out at once and outrun the attackers."
      , tlStart = position t d ["i5", "i6", "e8", "b5", "d2"] ["e6", "d5", "e3"] "e5"
      , tlSteps =
          [ say t d "Attackers can block one path per turn. Look for a line that is open at both ends." ["e5"]
              ["g9", "g8", "g7", "g6", "g5", "g4", "g3", "g2", "g1"]
          , move t d "Bring the king onto the open column." ("e5", "g5") (Just ("i6", "g6"))
              "Click the king, then the green square to his right."
          , marking t ["g6"] (find t d "The way up is closed. Win the game." WinsGame
              "The other end of the column is still open.")
          , at (position t d ["f8", "f2", "b4", "h4", "c7"] ["d6", "e7"] "f4")
              (find t d "No edge is in reach this time. Find a square that opens two ways out." OpensTwoWays
                "Check that the attackers can't trap him on the square you choose.")
          ]
      }
  , TutorialLesson
      { tlId = "playing-attacker", tlFolder = "intermediate", tlVariant = Tablut
      , tlTitle = "Capture the King"
      , tlDescription = "Switch to the attackers and close in on the king."
      , tlStart = position t a ["b6", "d2", "g7"] ["e3", "g3"] "c6"
      , tlSteps =
          [ say t a "Now play as the attackers. Away from the throne, the king falls like any other piece." ["c6", "b6"] ["d6"]
          , move t a "Close the trap on his right." ("d2", "d6") Nothing
              "Click the attacker near the bottom, then the green square."
          , at (position t a ["d6", "f6", "h7", "b3"] ["c5", "g4"] "e6")
              (marking t ["e6"] (find t a "Beside the throne he takes three attackers. Close the last side." WinsGame
                "The square above the king is open."))
          , at (position t a ["d5", "e6", "f5", "a4"] ["c7", "g3"] "e5")
              (marking t ["e5"] (find t a "On the throne he takes four. Finish the capture." WinsGame
                "The square below the king is open."))
          , say t a "Block open rows and columns early, before the king can use them." [] []
          ]
      }
  ]
  where
    t = on Tablut

-- ---------------------------------------------------------------------------
-- Brandubh: what changes on 7x7
-- ---------------------------------------------------------------------------

brandubhLessons :: [TutorialLesson]
brandubhLessons =
  [ TutorialLesson
      { tlId = "brandubh-escape", tlFolder = "brandubh", tlVariant = Brandubh
      , tlTitle = "Escape to a Corner"
      , tlDescription = "See the opening position, then race the king to a corner."
      , tlStart = opening b
      , tlSteps =
          [ showing b [Defender, King] (say b d "Brandubh is an Irish game on a 7\xD7\&7 board. Four defenders protect the king." [] []
              `more` "Pieces move and capture as they do in Tablut.")
          , showing b [Attacker] (say b a "Eight attackers wait on all four sides." [] [])
          , escapes b ["d4"] (say b d "The king has to reach a corner here. Only he may stop on one." [] [])
          , at (position b d ["b4", "d6", "f3", "g4"] ["d5", "e4"] "c3")
              (move b d "Bring the king to the bottom edge, where both corners are open." ("c3", "c1") (Just ("f3", "f1"))
                "Click the king, then the green square below him.")
          , marking b ["f1"] (find b d "One corner is blocked. Win the game." WinsGame
              "The corner on the left is still open.")
          ]
      }
  , TutorialLesson
      { tlId = "brandubh-corners", tlFolder = "brandubh", tlVariant = Brandubh
      , tlTitle = "Capture Against a Corner"
      , tlDescription = "Use the corners to take pieces along the edge."
      , tlStart = position b d ["b7", "g2", "a4", "d6"] ["c4", "d3"] "d4"
      , tlSteps =
          [ say b d "Corners count as an enemy to every piece beside them." ["b7", "g2"] ["a7", "g1"]
          , move b d "Trap the attacker in the top row against its corner." ("c4", "c7") Nothing
              "Click the defender on the left, then the green square."
          , find b d "Capture the attacker near the bottom right corner." (Takes [sq b "g2"])
              "Bring your other defender to the square above it."
          , at (position b a ["c5", "f6", "g4"] ["b1", "e4"] "d4")
              (find b a "Attackers can use corners as well. Play their side and take the defender on the bottom edge." (Takes [sq b "b1"])
                "Send an attacker down the column next to it.")
          ]
      }
  , TutorialLesson
      { tlId = "brandubh-king", tlFolder = "brandubh", tlVariant = Brandubh
      , tlTitle = "Catch the King"
      , tlDescription = "Trap the king in the open or against a corner."
      , tlStart = position b a ["e5", "g2", "a4"] ["c4", "d3"] "f5"
      , tlSteps =
          [ say b a "Play as the attackers. In the open, two of them capture the king." ["f5", "e5"] ["g5"]
          , move b a "Close the trap from the right edge." ("g2", "g5") Nothing
              "Click the attacker near the bottom right, then the green square."
          , at (position b a ["a5", "d6", "b2"] ["c4", "e3"] "g6")
              (marking b ["g6"] (find b a "A corner can take the place of one attacker. Catch the king beside it." WinsGame
                "Bring an attacker to the square below the king."))
          , say b a "The throne shelters him as in Tablut. Count on four attackers there, or three next to it." ["d4"] []
          ]
      }
  ]
  where
    b = on Brandubh

-- ---------------------------------------------------------------------------
-- Copenhagen: what changes on 11x11
-- ---------------------------------------------------------------------------

copenhagenLessons :: [TutorialLesson]
copenhagenLessons =
  [ TutorialLesson
      { tlId = "copenhagen-escape", tlFolder = "copenhagen", tlVariant = Classic
      , tlTitle = "Four Corners to Defend"
      , tlDescription = "Meet the larger armies and bring the king to a corner."
      , tlStart = opening c
      , tlSteps =
          [ showing c [Defender, King] (say c d "Copenhagen is a modern game on an 11\xD7\&11 board. Twelve defenders protect the king." [] []
              `more` "Pieces move and capture as they do in Tablut.")
          , showing c [Attacker] (say c a "Twenty-four attackers start near the edges." [] [])
          , escapes c ["f6"] (say c d "The king escapes at a corner. No other piece can stop on one." [] []
              `more` "Corners count as an enemy to every piece beside them.")
          , at (position c d ["d11", "f10", "k7", "k5", "c8", "f2", "h1", "e9"] ["e6", "g5", "f4"] "c4")
              (move c d "Bring the king to the left edge, where both corners are open." ("c4", "a4") (Just ("e9", "a9"))
                "Click the king, then the green square to his left.")
          , marking c ["a9"] (find c d "The top corner is blocked. Win the game." WinsGame
              "The corner at the bottom is still open.")
          ]
      }
  , TutorialLesson
      { tlId = "copenhagen-king", tlFolder = "copenhagen", tlVariant = Classic
      , tlTitle = "Surround the King"
      , tlDescription = "Capture a king who only falls when all his sides are closed."
      , tlStart = position c a ["h5", "g4", "h3", "i9", "c10"] ["e4", "f7", "d8"] "h4"
      , tlSteps =
          [ say c a "Play as the attackers. In the open, the king falls when all four of his sides are taken." ["g4", "h5", "h3"] ["i4"]
          , move c a "Close the last side." ("i9", "i4") Nothing
              "Click the attacker near the top right, then the green square."
          , at (position c a ["e7", "g7", "c8", "i2"] ["f4", "h6", "d5"] "f7")
              (marking c ["f7"] (find c a "The empty throne closes one side by itself. Capture the king beside it." WinsGame
                "The square above the king is open."))
          , edge c (say c a "On the edge of the board he can't be captured." [] [])
              `more` "Block the corners before he gets there."
          ]
      }
  , TutorialLesson
      { tlId = "shield-wall", tlFolder = "intermediate", tlVariant = Classic
      , tlTitle = "Shield Wall Capture"
      , tlDescription = "Take a whole row of pieces against the edge in one move."
      , tlStart = position c d ["e1", "f1", "g1", "c9", "i8"] ["d1", "e2", "f2", "g2", "h6"] "f6"
      , tlSteps =
          [ say c d "A shield wall captures a row of enemies along the edge. Each one needs a piece of yours in front of it." ["e1", "f1", "g1", "d1", "e2", "f2", "g2"] ["h1"]
              `more` "Both ends of the row have to be closed."
          , move c d "Close the open end to take all three attackers." ("h6", "h1") Nothing
              "Click the defender on the right, then the green square on the edge."
          , at (position c d ["i11", "j11", "c4", "e9"] ["i10", "j10", "h7", "e5"] "f6")
              (find c d "A corner can close one end. Capture both attackers on the top edge." (Takes [sq c "i11", sq c "j11"])
                "The row is open on the left.")
          , say c d "Attackers can build shield walls too. A king caught in the row stays on the board." [] []
          ]
      }
  , TutorialLesson
      { tlId = "exit-forts", tlFolder = "advanced", tlVariant = Classic
      , tlTitle = "Build an Exit Fort"
      , tlDescription = "Win at the edge by walling the king in with his defenders."
      , tlStart = position c d ["c11", "h11", "c9", "g8"] ["d11", "e10", "g11", "f7"] "e11"
      , tlSteps =
          [ say c d "An exit fort is a wall around the king that the attackers can't break. Finishing one at the edge wins the game." ["e11", "d11", "e10", "g11"] ["f10"]
              `more` "He needs an empty square to move to inside it."
          , move c d "Fill the gap to complete the fort." ("f7", "f10") Nothing
              "Click the defender below the gap, then the green square."
          , at (position c d ["k3", "k8", "h5", "g9"] ["k4", "j5", "k7", "d6"] "k5")
              (marking c ["k5", "k4", "j5", "k7"] (find c d "Finish this fort on the right edge." WinsGame
                "One defender can cross the empty throne to reach the gap."))
          ]
      }
  ]
  where
    c = on Classic
