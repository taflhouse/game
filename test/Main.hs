{-# LANGUAGE OverloadedStrings #-}
module Main where

import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import qualified Data.Vector as V
import Control.Monad (forM_)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text (Text)

import System.Environment (lookupEnv)

import Games (savedLines)
import Tafl.Board
import Tafl.AI (AiConfig(..), bestMove)
import Tafl.Rules (BoardVariant(..), RuleSet(..), copenhagen, currentRulesVersion, rulesFor)
import Tafl.Game (act, initialState, initialStateFor, stepBack, GameState(..), GameResult(..))
import Tafl.Game.Fort (kingEscapedThroughFort)
import Tafl.Game.Move (getPossibleActions, getPossibleMovesFrom, isActionPossible)
import Tafl.Game.State (turnSide)
import Tafl.PastGames
import Tafl.Guide
import Tafl.Lessons hiding (Goal(..))
import Tafl.Lessons (Goal(WinsGame, OpensTwoWays))
import Tafl.Showcase
import Tafl.Tips
import Tafl.Game.Symmetry (canonicalBoardKey, repetitionWarning, rotate90, mirrorBoard, symmetryVariants)

-- ---------------------------------------------------------------------------
-- Minimal model simulation (mirrors app/Main.hs update logic)
-- ---------------------------------------------------------------------------

data GameMode = SPractice | SAi | SMultiplayer deriving (Eq, Show)

data SimModel = SimModel
  { simGameState   :: GameState
  , simHistory     :: [GameState]
  , simMoveList    :: [MoveAction]
  , simBrowseIndex :: Maybe Int
  , simGameMode    :: GameMode
  , simFullHistory :: Maybe [GameState]
  , simFullMoveList :: Maybe [MoveAction]
  } deriving (Show)

initModel :: BoardVariant -> SimModel
initModel v = initModelWithMode v SPractice

initModelWithMode :: BoardVariant -> GameMode -> SimModel
initModelWithMode v mode = SimModel
  { simGameState   = initialState v
  , simHistory     = []
  , simMoveList    = []
  , simBrowseIndex = Nothing
  , simGameMode    = mode
  , simFullHistory = Nothing
  , simFullMoveList = Nothing
  }

-- | The game state currently being displayed (browsed or live).
displayedState :: SimModel -> GameState
displayedState m = case simBrowseIndex m of
  Nothing -> simGameState m
  Just i  -> let allSt = simHistory m ++ [simGameState m]
             in if i >= 0 && i < length allSt
                then allSt !! i
                else simGameState m

-- | Apply a move (mirrors CellClicked handler).
applyMove :: SimModel -> MoveAction -> SimModel
applyMove m move
  | simGameMode m == SMultiplayer && simBrowseIndex m /= Nothing = m
  | otherwise =
      let activeGs = displayedState m
          gs' = act activeGs move
          (newHist, newMoves) = case simBrowseIndex m of
            Just i  -> (take i (simHistory m ++ [simGameState m]),
                        take i (simMoveList m))
            Nothing -> (simHistory m, simMoveList m)
      in m { simGameState   = gs'
           , simHistory     = newHist ++ [activeGs]
           , simMoveList    = newMoves ++ [move]
           , simBrowseIndex = Nothing
           , simFullHistory = Nothing
           , simFullMoveList = Nothing
           }

-- | Undo one move (mirrors Undo handler).
undo :: SimModel -> SimModel
undo m = case simHistory m of
  [] -> m
  _  ->
    let prev       = last (simHistory m)
        newHistory  = init (simHistory m)
        fh = case simFullHistory m of
          Just fs -> Just fs
          Nothing -> Just (simHistory m ++ [simGameState m])
        fm = case simFullMoveList m of
          Just ms' -> Just ms'
          Nothing  -> Just (simMoveList m)
    in m { simGameState   = prev
         , simHistory     = newHistory
         , simMoveList    = take (length newHistory) (simMoveList m)
         , simFullHistory = fh
         , simFullMoveList = fm
         }

-- | Go to a specific move index (mirrors GotoMove handler).
gotoMove :: Int -> SimModel -> SimModel
gotoMove i m =
  let allSt = simHistory m ++ [simGameState m]
      lastIdx = length allSt - 1
      idx = if i >= lastIdx then Nothing else Just (max 0 i)
  in m { simBrowseIndex = idx }

allStates :: SimModel -> [GameState]
allStates m = simHistory m ++ [simGameState m]

isGameOver :: SimModel -> Bool
isGameOver = finished . gsResult . simGameState

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

firstLegalMove :: SimModel -> Maybe MoveAction
firstLegalMove m = case getPossibleActions (displayedState m) of
  []    -> Nothing
  (a:_) -> Just a

applyNMoves :: Int -> SimModel -> SimModel
applyNMoves 0 m = m
applyNMoves n m = case firstLegalMove m of
  Nothing   -> m
  Just move -> applyNMoves (n - 1) (applyMove m move)

playToEnd :: Int -> SimModel -> SimModel
playToEnd 0 m = m
playToEnd n m
  | finished (gsResult (simGameState m)) = m
  | otherwise = case firstLegalMove m of
      Nothing   -> m
      Just move -> playToEnd (n - 1) (applyMove m move)

historyLen :: SimModel -> Int
historyLen = length . simHistory

moveListLen :: SimModel -> Int
moveListLen = length . simMoveList

-- | Build a square board of side @n@, defaulting to Empty, with the given
-- pieces placed at specific coordinates.
mkBoard :: Int -> [(Coords, Piece)] -> Board
mkBoard n placements = V.fromList
  [ V.fromList [ pieceAtPos r c | c <- [0 .. n - 1] ] | r <- [0 .. n - 1] ]
  where pieceAtPos r c = maybe Empty id (lookup (Coords r c) placements)

-- | A fresh Copenhagen-rules game state around a hand-built board, with the
-- attacker to move.
mkGameState :: Board -> GameState
mkGameState board = GameState
  { gsBoard        = board
  , gsActions      = []
  , gsBoardHistory = mempty
  , gsTurn         = 0
  , gsResult       = GameResult False Nothing ""
  , gsCaptures     = []
  , gsLastAction   = Nothing
  , gsRules        = copenhagen
  }

-- ---------------------------------------------------------------------------
-- Tests
-- ---------------------------------------------------------------------------

main :: IO ()
main = hspec $ do
  let m0 = initModel Brandubh

  describe "The database's copy of the rules" $
    it "is tested on what the engine says now (make games)" $ do
      let file = "e2e/games.txt"
      update <- lookupEnv "WRITE_GAMES"
      case update of
        Just _  -> writeFile file (unlines savedLines)
        Nothing -> do
          saved <- lines <$> readFile file
          take 1 [ pair | pair@(a, b) <- zip saved savedLines, a /= b ] `shouldBe` []
          length saved `shouldBe` length savedLines

  describe "History invariant (length mHistory == length mMoveList)" $ do
    let checkInvariant m = historyLen m `shouldBe` moveListLen m

    it "initial state" $
      checkInvariant m0

    it "after 1 move" $
      checkInvariant (applyNMoves 1 m0)

    it "after 5 moves" $
      checkInvariant (applyNMoves 5 m0)

    it "1 move then undo" $
      checkInvariant (undo (applyNMoves 1 m0))

    it "5 moves then undo" $
      checkInvariant (undo (applyNMoves 5 m0))

    it "5 moves then 3 undos" $
      checkInvariant (undo . undo . undo $ applyNMoves 5 m0)

    it "undo all moves" $
      checkInvariant (undo . undo . undo . undo . undo $ applyNMoves 5 m0)

    it "undo against the computer always gives the person the turn" $ do
      let states n = simHistory (applyNMoves n m0)
          turnsAfter computer n = fmap (\(before, s) -> (length before, turnSide s)) (stepBack (Just computer) (states n))
      -- The person attacks: one click takes back the reply and their own move.
      turnsAfter DefenderSide 4 `shouldBe` Just (2, AttackerSide)
      -- The computer has yet to reply, so only the person's move goes.
      turnsAfter DefenderSide 3 `shouldBe` Just (2, AttackerSide)
      turnsAfter AttackerSide 5 `shouldBe` Just (3, DefenderSide)
      -- The computer opened, and there is no move of the person's to take back.
      turnsAfter AttackerSide 1 `shouldBe` Nothing

    it "undo without a computer takes back one move" $
      fmap (length . fst) (stepBack Nothing (simHistory (applyNMoves 3 m0))) `shouldBe` Just 2

    it "undo on empty history" $
      checkInvariant (undo m0)

    it "goto move 0 from 5 moves" $
      checkInvariant (gotoMove 0 (applyNMoves 5 m0))

    it "goto move 2 from 5 moves" $
      checkInvariant (gotoMove 2 (applyNMoves 5 m0))

    it "goto current position (no-op)" $
      checkInvariant (gotoMove 5 (applyNMoves 5 m0))

    it "goto out of bounds (no-op)" $
      checkInvariant (gotoMove 99 (applyNMoves 5 m0))

    it "goto move 3 then undo" $
      checkInvariant (undo . gotoMove 3 $ applyNMoves 5 m0)

    it "goto move 2 then make 2 new moves" $
      checkInvariant (applyNMoves 2 . gotoMove 2 $ applyNMoves 5 m0)

    it "undo then make new move" $ do
      let m = applyNMoves 1 . undo $ applyNMoves 3 m0
      checkInvariant m

    it "all variants start clean" $ do
      let variants = [minBound .. maxBound] :: [BoardVariant]
      mapM_ (\v -> checkInvariant (initModel v)) variants

  describe "Browse index" $ do
    it "does not mutate history" $ do
      let m5 = applyNMoves 5 m0
          m2 = gotoMove 2 m5
      historyLen m2 `shouldBe` historyLen m5
      moveListLen m2 `shouldBe` moveListLen m5

    it "sets browseIndex" $ do
      let m2 = gotoMove 2 (applyNMoves 5 m0)
      simBrowseIndex m2 `shouldBe` Just 2

    it "goto last move clears browseIndex" $ do
      let m5' = gotoMove 5 . gotoMove 2 $ applyNMoves 5 m0
      simBrowseIndex m5' `shouldBe` Nothing

    it "displayedState shows browsed state" $ do
      let m5 = applyNMoves 5 m0
          m2 = gotoMove 2 m5
      displayedState m2 `shouldBe` allStates m5 !! 2

    it "displayedState shows current when not browsing" $ do
      let m5 = applyNMoves 5 m0
      displayedState m5 `shouldBe` simGameState m5

    it "all states preserved while browsing" $ do
      let m2 = gotoMove 2 (applyNMoves 5 m0)
      length (allStates m2) `shouldBe` 6

  describe "Single player: browse and fork" $ do
    it "can make move while browsing (fork)" $ do
      let m3 = applyNMoves 1 . gotoMove 2 $ applyNMoves 5 m0
      length (allStates m3) `shouldBe` 4
      historyLen m3 `shouldBe` moveListLen m3

    it "fork clears browseIndex" $ do
      let m3 = applyNMoves 1 . gotoMove 2 $ applyNMoves 5 m0
      simBrowseIndex m3 `shouldBe` Nothing

    it "fork truncates future moves" $ do
      let m3 = applyNMoves 1 . gotoMove 2 $ applyNMoves 5 m0
      moveListLen m3 `shouldBe` 3

    it "fork from move 0 replaces all history" $ do
      let m1 = applyNMoves 1 . gotoMove 0 $ applyNMoves 5 m0
      moveListLen m1 `shouldBe` 1
      historyLen m1 `shouldBe` 1

    it "multiple forks maintain invariant" $ do
      let m = applyNMoves 1 . gotoMove 1 . applyNMoves 1 . gotoMove 2 $ applyNMoves 5 m0
      historyLen m `shouldBe` moveListLen m

  describe "Multiplayer: browse but no fork" $ do
    let m0mp = initModelWithMode Brandubh SMultiplayer

    it "can browse history" $ do
      let m2 = gotoMove 2 (applyNMoves 5 m0mp)
      simBrowseIndex m2 `shouldNotBe` Nothing

    it "browse does not mutate history" $ do
      let m5 = applyNMoves 5 m0mp
          m2 = gotoMove 2 m5
      historyLen m2 `shouldBe` historyLen m5
      moveListLen m2 `shouldBe` moveListLen m5

    it "move blocked while browsing" $ do
      let m5 = applyNMoves 5 m0mp
          m2 = gotoMove 2 m5
          m2' = applyNMoves 1 m2
      simBrowseIndex m2' `shouldBe` simBrowseIndex m2
      moveListLen m2' `shouldBe` moveListLen m2

    it "can return to latest after browsing" $ do
      let m5' = gotoMove 5 . gotoMove 2 $ applyNMoves 5 m0mp
      simBrowseIndex m5' `shouldBe` Nothing

    it "history unchanged after browse round-trip" $ do
      let m5 = applyNMoves 5 m0mp
          m5' = gotoMove 5 . gotoMove 2 $ m5
      simGameState m5' `shouldBe` simGameState m5
      historyLen m5' `shouldBe` historyLen m5
      moveListLen m5' `shouldBe` moveListLen m5

  describe "Game over" $ do
    it "persists when browsing back" $ do
      let mDone = playToEnd 500 m0
      if not (isGameOver mDone) then pure ()
      else isGameOver (gotoMove 2 mDone) `shouldBe` True

    it "reverts after undo" $ do
      let mDone = playToEnd 500 m0
      if not (isGameOver mDone) then pure ()
      else isGameOver (undo mDone) `shouldBe` False

    it "persists after multiple gotos" $ do
      let mDone = playToEnd 500 m0
      if not (isGameOver mDone) then pure ()
      else isGameOver (gotoMove 1 . gotoMove 0 $ mDone) `shouldBe` True

  describe "Shield wall captures" $ do
    let n = 9

    it "closes from in front only in games under the old rules" $ do
      let wallBoard = mkBoard n
            [ (Coords 2 8, Attacker)
            , (Coords 3 7, Attacker)
            , (Coords 3 8, Defender)
            , (Coords 4 8, Defender)
            , (Coords 5 8, Attacker)
            , (Coords 4 6, Attacker)
            ]
          gs = (mkGameState wallBoard) { gsRules = copenhagen { shieldWallsFromFront = True } }
          gs' = act gs (MoveAction (Coords 4 6) (Coords 4 7))
      gsCaptures (act (mkGameState wallBoard) (MoveAction (Coords 4 6) (Coords 4 7))) `shouldBe` []
      sort (gsCaptures gs') `shouldBe` sort [Coords 3 8, Coords 4 8]
      pieceAt (gsBoard gs') (Coords 3 8) `shouldBe` Empty
      pieceAt (gsBoard gs') (Coords 4 8) `shouldBe` Empty

    it "does not capture when a wall piece still lacks inward support" $ do
      let noSupportBoard = mkBoard n
            [ (Coords 2 8, Attacker)
            , (Coords 3 8, Defender)
            , (Coords 4 8, Defender)
            , (Coords 5 8, Attacker)
            , (Coords 4 6, Attacker)
            ]
          gs = mkGameState noSupportBoard
          gs' = act gs (MoveAction (Coords 4 6) (Coords 4 7))
      gsCaptures gs' `shouldBe` []

    it "still captures when the completing move caps the edge directly" $ do
      let capBoard = mkBoard n
            [ (Coords 2 8, Attacker)
            , (Coords 3 7, Attacker)
            , (Coords 3 8, Defender)
            , (Coords 4 8, Defender)
            , (Coords 4 7, Attacker)
            , (Coords 5 7, Attacker)
            ]
          gs = mkGameState capBoard
          gs' = act gs (MoveAction (Coords 5 7) (Coords 5 8))
      sort (gsCaptures gs') `shouldBe` sort [Coords 3 8, Coords 4 8]

    it "leaves a lone backed edge piece to the ordinary sandwich rule" $ do
      -- The attacker on (1,8) is already bracketed on the edge by the corner
      -- above it and a defender below it -- it moved into that bracket, which
      -- is safe. A defender landing on (1,7) only supplies inward backing, so
      -- it must not trigger a one-piece "shield wall".
      let loneBoard = mkBoard n
            [ (Coords 1 8, Attacker)
            , (Coords 2 8, Defender)
            , (Coords 1 5, Defender)
            ]
          gs = (mkGameState loneBoard) { gsTurn = 1 }
          gs' = act gs (MoveAction (Coords 1 5) (Coords 1 7))
      gsCaptures gs' `shouldBe` []
      pieceAt (gsBoard gs') (Coords 1 8) `shouldBe` Attacker

    it "still captures that lone piece when the move closes the bracket" $ do
      -- Same shape, but now the defender lands on (2,8) to close the vertical
      -- bracket itself. That is an ordinary sandwich and must still capture.
      let loneBoard = mkBoard n
            [ (Coords 1 8, Attacker)
            , (Coords 2 5, Defender)
            ]
          gs = (mkGameState loneBoard) { gsTurn = 1 }
          gs' = act gs (MoveAction (Coords 2 5) (Coords 2 8))
      gsCaptures gs' `shouldBe` [Coords 1 8]

  -- -------------------------------------------------------------------------
  -- Tips: every published line must be true of the engine
  -- -------------------------------------------------------------------------
  describe "Tips" $ do
    it "have unique ids and real dates" $ do
      nub (map tipId allTips) `shouldBe` map tipId allTips
      map tipDate allTips `shouldSatisfy` all validDate

    it "stay hidden until their date" $ do
      map tipId (publishedTips "") `shouldBe` []
      let d = maximum (map tipDate allTips)
      length (publishedTips (d <> "T00:00:00Z")) `shouldBe` length allTips
      filter ((== d) . tipDate) (publishedTips "2026-12-27T09:00:00Z") `shouldBe'` []

    it "blocking beside the corner fails, as leave-a-gap-by-the-corner says" $ do
      let t  = head [ x | x <- allTips, tipId x == "leave-a-gap-by-the-corner" ]
          mv a b = MoveAction (squareAt 11 a) (squareAt 11 b)
          gs = foldl act (tipState t) [mv "b6" "b1", mv "e1" "c1"]
      gsCaptures gs `shouldBe` [squareAt 11 "b1"]

    mapM_ tipSpec allTips

  -- -------------------------------------------------------------------------
  -- The rules pages
  -- -------------------------------------------------------------------------
  describe "Rules pages" $
    mapM_ (\(v, d) -> it (show v ++ ": " ++ T.unpack (dgCaption d)) $ do
        let gs = diagramState v d
            mv = diagramMove v d
            after = act gs mv
            n = V.length (gsBoard gs)
        finished (gsResult gs) `shouldBe` False
        isActionPossible gs mv `shouldBe` True
        case dgShows d of
          Wins -> winner (gsResult after) `shouldBe` Just (dgSide d)
          Removes sqs -> do
            sort (map (squareName n) (gsCaptures after)) `shouldBe` sort sqs
            finished (gsResult after) `shouldBe` False)
      [ (v, d) | v <- [minBound .. maxBound], s <- rulesGuide v, Just d <- [secDiagram s] ]

  -- -------------------------------------------------------------------------
  -- The game on the home page
  -- -------------------------------------------------------------------------
  describe "Lessons" $ do
    it "have their own ids, and every board has a tutorial" $ do
      let ids = map tlId allLessons
      ids `shouldBe` nub ids
      map tlId (concatMap tutorialLessons tutorials) `shouldBe` ids
      [ v | v <- [minBound .. maxBound]
          , (gsRules (initialState v)) { cornerBaseWidth = 0 }
              /= (gsRules (initialState (tutorialFor v))) { cornerBaseWidth = 0 } ] `shouldBe` []

    forM_ allLessons $ \l ->
      it (T.unpack (tlId l) ++ " can be finished by every answer it accepts") $
        playLesson (tlStart l) (tlSteps l)

  describe "Home page game" $ do
    let states = map frState showcaseFrames
        over = finished . gsResult
        escapes gs = winner (gsResult gs) == Just DefenderSide

    it "is legal, and ends with the king's escape" $ do
      [ isActionPossible gs m | (gs, m) <- zip states showcaseMoves ] `shouldSatisfy` and
      map over (init states) `shouldSatisfy` all not
      desc (gsResult (last states)) `shouldBe` "King escaped!"

    it "takes the pieces its script says, and never passes up a win" $ do
      map (map (squareName 9) . gsCaptures) (tail states)
        `shouldBe` [[], [], ["g1"], [], ["f8"], [], [], []]
      -- The king leaves as soon as the edge is open.
      let canEscape gs = turnSide gs == DefenderSide && any (escapes . act gs) (getPossibleActions gs)
      map canEscape states `shouldBe` [ i == length states - 2 | i <- [0 .. length states - 1] ]

    it "shows the king two ways out once he leaves the throne" $ do
      let run = showcaseFrames !! (length showcaseFrames - 3)
          -- the same position with the king to move
          free = (frState run) { gsTurn = 1 }
      length (frArrows run) `shouldBe` 2
      [ escapes (act free (MoveAction a b)) | (a, b) <- frArrows run ] `shouldBe` [True, True]

    it "leaves the attackers no answer to the king's run" $ do
      let run = states !! (length states - 3)
          replies = map (act run) (getPossibleActions run)
      replies `shouldSatisfy` all (\gs ->
        not (over gs) && any (escapes . act gs) (getPossibleActions gs))

    it "keeps every piece where the engine has it" $
      mapM_ (\fr -> do
        let start = gsBoard (frState (head showcaseFrames))
            shown = sort [ (now, pieceAt start c) | (c, (now, True)) <- Map.toList (frPieces fr) ]
            board = gsBoard (frState fr)
            n = boardSize board
        map (\(Coords r c, p) -> (r, c, show p)) shown `shouldBe`
          [ (r, c, show p) | r <- [0 .. n - 1], c <- [0 .. n - 1], let p = pieceAt board (Coords r c), p /= Empty ])
        showcaseFrames

  -- -------------------------------------------------------------------------
  -- Past games: whose win it was, and putting the list together
  -- -------------------------------------------------------------------------
  describe "Past games" $ do
    let me = "me" :: String
        blank = PastGame Nothing Nothing Nothing False False Nothing
        attacking = blank { pgAttacker = Just me, pgDefender = Just "you" }
        defending = blank { pgAttacker = Just "you", pgDefender = Just me }
        won s g = g { pgWinner = Just s }

    it "a loss is not a win" $ do
      winRate me [won DefenderSide attacking] `shouldBe` Just 0
      winRate me [won AttackerSide defending] `shouldBe` Just 0
      winRate me [won AttackerSide attacking] `shouldBe` Just 100

    it "a draw counts as a game" $
      winRate me [attacking, won DefenderSide defending] `shouldBe` Just 50

    it "the player has the side the engine doesn't" $ do
      playerSide me blank { pgAiSide = Just AttackerSide } `shouldBe` Just DefenderSide
      playerSide me blank { pgAiSide = Just DefenderSide } `shouldBe` Just AttackerSide

    it "an engine standing in under the player's id is told apart" $ do
      let both = blank { pgAttacker = Just me, pgDefender = Just me }
      playerSide me both { pgAiAttacks = True } `shouldBe` Just DefenderSide
      playerSide me both `shouldBe` Just AttackerSide

    it "practice, unfinished and other people's games are left out" $
      winRate me [ won AttackerSide blank
                 , attacking { pgInProgress = True }
                 , won AttackerSide attacking { pgAttacker = Just "them" }
                 ] `shouldBe` Nothing

  describe "Loading past games" $ do
    -- A game is its id and when it was played.
    let answer run got listed l = answerLoad fst snd run got (listed :: [(Int, Int)]) l
        step (Waiting l) f = f l
        step other _       = other
        new = beginLoad 3 noLoad
        run1 = loadRun new

    it "replaces the list after the last answer, newest first and without repeats" $
      case answer run1 (Just [(1, 10)]) [] new
             `step` answer run1 (Just [(2, 30), (1, 10)]) []
             `step` answer run1 (Just [(3, 20)]) [] of
        Loaded _ complete games -> (complete, games) `shouldBe` (True, [(2, 30), (3, 20), (1, 10)])
        other -> expectationFailure (show other)

    it "drops a game that is no longer returned, such as a cancelled one" $
      case answer run1 (Just []) [(9, 90)] new
             `step` answer run1 (Just [(1, 10)]) [(9, 90)]
             `step` answer run1 (Just []) [(9, 90)] of
        Loaded _ _ games -> games `shouldBe` [(1, 10)]
        other -> expectationFailure (show other)

    it "keeps what was listed and reports it when a query fails" $
      case answer run1 (Just [(1, 10)]) [(9, 90)] new
             `step` answer run1 Nothing [(9, 90)]
             `step` answer run1 (Just []) [(9, 90)] of
        Loaded _ complete games -> (complete, games) `shouldBe` (False, [(9, 90), (1, 10)])
        other -> expectationFailure (show other)

    it "ignores answers to an earlier load or after a sign-out" $ do
      answer run1 (Just [(1, 10)]) [] (beginLoad 3 new) `shouldBe` Ignored
      answer run1 (Just [(1, 10)]) [] (cancelLoad new) `shouldBe` Ignored
      answer (loadRun (cancelLoad new)) (Just [(1, 10)]) [] (cancelLoad new) `shouldBe` Ignored

    it "gives the same list whatever order the answers arrive in" $ hedgehog $ do
      -- Ids and times are the same number, so equal ids are the same game.
      batches <- forAll $ Gen.list (Range.linear 1 5)
        (Gen.list (Range.linear 0 6) ((\i -> (i, i)) <$> Gen.int (Range.linear 0 12)))
      shuffled <- forAll $ Gen.shuffle batches
      let l0 = beginLoad (length batches) noLoad
          runAll bs = foldl (\acc b -> acc `step` answer (loadRun l0) (Just (nub b)) []) (Waiting l0) bs
      runAll batches === runAll shuffled

  describe "Exit forts" $ do
    -- A king in an edge pocket walled in on all three open sides: sealed
    -- against attackers, but with nowhere to go.
    let sealedIn n =
          let c = n `div` 2
          in [ (Coords (n - 1) c, King)
             , (Coords (n - 1) (c - 1), Defender)
             , (Coords (n - 1) (c + 1), Defender)
             , (Coords (n - 2) c, Defender)
             ]
        -- The same pocket widened by one square, so the king has somewhere to
        -- move inside the wall.
        withRoom n =
          let c = n `div` 2
          in [ (Coords (n - 1) c, King)
             , (Coords (n - 1) (c - 2), Defender)
             , (Coords (n - 1) (c + 1), Defender)
             , (Coords (n - 2) (c - 1), Defender)
             , (Coords (n - 2) c, Defender)
             , (Coords (n - 2) (c + 1), Defender)
             ]
        withRules rules board = (mkGameState board) { gsRules = rules }

    it "rejects a king with no legal move when the rules demand mobility" $ do
      let gs = withRules copenhagen (mkBoard 11 (sealedIn 11))
      kingEscapedThroughFort gs `shouldBe` False

    it "accepts the same formation where the mobility clause is relaxed" $ do
      let rules = copenhagen { exitFortRequiresMobileKing = False }
          gs = withRules rules (mkBoard 9 (sealedIn 9))
      kingEscapedThroughFort gs `shouldBe` True

    it "accepts a fort the king can move inside under Copenhagen rules" $ do
      let gs = withRules copenhagen (mkBoard 11 (withRoom 11))
      kingEscapedThroughFort gs `shouldBe` True

    it "belong to the Copenhagen boards" $ do
      map (exitForts . rulesFor currentRulesVersion) [Brandubh, Tablut, Classic, Parlett, AleaEvangelii]
        `shouldBe` [False, False, True, True, True]

  -- -----------------------------------------------------------------------
  -- The published rules, and the ones earlier games were played under
  -- -----------------------------------------------------------------------
  describe "Rules" $ do
    let at v ps side = let gs = initialState v
                           n = V.length (gsBoard gs)
                       in gs { gsBoard = mkBoard n [ (squareAt n q, p) | (q, p) <- ps ]
                             , gsBoardHistory = mempty
                             , gsTurn = if side == AttackerSide then 0 else 1 }
        go gs a b = let n = V.length (gsBoard gs) in act gs (MoveAction (squareAt n a) (squareAt n b))
        won gs = winner (gsResult gs)
        reach gs a = let n = V.length (gsBoard gs) in map (squareName n) (getPossibleMovesFrom gs (squareAt n a))
        old gs v = gs { gsRules = rulesFor 1 v }
        shuffleOf [a, b, c, d] = [(a, b), (c, d), (b, a), (d, c)]
        shuffleOf _ = []

    it "soldiers cross the empty throne without stopping on it" $ do
      let gs = at Classic [("f3", Attacker), ("b2", King)] AttackerSide
          n = V.length (gsBoard gs)
      reach gs "f3" `shouldSatisfy` elem "f9"
      reach gs "f3" `shouldSatisfy` notElem "f6"
      isActionPossible gs (MoveAction (squareAt n "f3") (squareAt n "f9")) `shouldBe` True
      isActionPossible gs (MoveAction (squareAt n "f3") (squareAt n "f6")) `shouldBe` False
      reach (old gs Classic) "f3" `shouldSatisfy` notElem "f9"

    it "nobody crosses the throne while the king is on it" $
      reach (at Classic [("f3", Attacker), ("f6", King)] AttackerSide) "f3" `shouldSatisfy` notElem "f9"

    it "a third repetition loses for the defenders, and drew before" $ do
      let moves = concat (replicate 2 (shuffleOf ["d1", "c1", "f8", "g8"]))
          play gs = scanl (\g (a, b) -> go g a b) gs moves
          new = play (initialState Classic)
          before = play (initialStateFor 1 Classic)
      map (finished . gsResult) (init new) `shouldSatisfy` all not
      won (last new) `shouldBe` Just AttackerSide
      map repetitionWarning (take 5 new) `shouldBe` [Nothing, Nothing, Nothing, Nothing, Just DefenderSide]
      any (\g -> finished (gsResult g) && won g == Nothing) before `shouldBe` True

    it "a mirrored position is not a repetition" $ do
      let gs = foldl (\g (a, b) -> go g a b) (initialState Classic)
                 [("d1", "c1"), ("f8", "g8"), ("h1", "i1"), ("g8", "f8"), ("c1", "d1"), ("f8", "g8")]
      finished (gsResult gs) `shouldBe` False

    it "the computer defends without repeating itself into a loss" $ do
      let once = shuffleOf ["d1", "c1", "f8", "g8"]
          gs = foldl (\g (a, b) -> go g a b) (initialState Classic) (once ++ take 3 once)
          Just mv = bestMove (AiConfig 1 200) gs
      finished (gsResult (go gs "g8" "f8")) `shouldBe` True
      finished (gsResult (act gs mv)) `shouldBe` False

    it "the computer defends against an attacker who only moves back and forth" $ do
      let play :: Int -> (Text, Text) -> GameState -> GameState
          play k (a, b) gs
            | k == 0 || finished (gsResult gs) = gs
            | even (gsTurn gs) = play (k - 1) (b, a) (go gs a b)
            | otherwise = maybe gs (play (k - 1) (a, b) . act gs) (bestMove (AiConfig 2 3000) gs)
          end v move = desc (gsResult (play 60 move (initialState v)))
      [ end v move | v <- [Tablut, Brandubh, Classic], move <- [("d1", "c1"), ("a4", "a3")] ]
        `shouldSatisfy` notElem "Position repeated three times"

    it "two attackers capture the king in the open on Brandubh and Tablut" $ do
      won (go (at Brandubh [("b5", King), ("a5", Attacker), ("c1", Attacker), ("f2", Defender)] AttackerSide) "c1" "c5") `shouldBe` Just AttackerSide
      won (go (at Tablut [("c6", King), ("b6", Attacker), ("d1", Attacker), ("g3", Defender)] AttackerSide) "d1" "d6") `shouldBe` Just AttackerSide
      won (go (at Classic [("c8", King), ("b8", Attacker), ("d1", Attacker), ("g3", Defender)] AttackerSide) "d1" "d8") `shouldBe` Nothing

    it "the king is safe when he steps between two attackers" $
      won (go (at Brandubh [("b2", King), ("a5", Attacker), ("c5", Attacker), ("f2", Defender)] DefenderSide) "b2" "b5") `shouldBe` Nothing

    it "beside the throne he falls to three attackers, and on it to four" $ do
      won (go (at Brandubh [("d3", King), ("c3", Attacker), ("e1", Attacker), ("f6", Defender)] AttackerSide) "e1" "e3") `shouldBe` Nothing
      won (go (at Brandubh [("d3", King), ("c3", Attacker), ("e3", Attacker), ("a2", Attacker), ("f6", Defender)] AttackerSide) "a2" "d2") `shouldBe` Just AttackerSide
      let onThrone extra = at Brandubh ([("d4", King), ("c4", Attacker), ("d5", Attacker), ("e1", Attacker), ("f6", Defender)] ++ extra) AttackerSide
      won (go (onThrone []) "e1" "e4") `shouldBe` Nothing
      won (go (onThrone [("d3", Attacker)]) "e1" "e4") `shouldBe` Just AttackerSide

    it "Brandubh corners help to capture the king" $
      won (go (at Brandubh [("b1", King), ("c5", Attacker), ("f6", Defender)] AttackerSide) "c5" "c1") `shouldBe` Just AttackerSide

    it "the king escapes at the edge on Tablut and at a corner elsewhere" $ do
      let run v = won (go (at v [("c3", King), ("f7", Attacker)] DefenderSide) "c3" "c1")
      map run [Tablut, Brandubh, Classic] `shouldBe` [Just DefenderSide, Nothing, Nothing]

    it "Tablut corners are ordinary squares" $ do
      reach (at Tablut [("a4", Attacker), ("e5", King)] AttackerSide) "a4" `shouldSatisfy` elem "a1"
      gsCaptures (go (at Tablut [("b1", Attacker), ("c5", Defender), ("e5", King)] DefenderSide) "c5" "c1") `shouldBe` []

    it "a shield wall takes the defenders beside the king and leaves him" $ do
      let gs = at Classic [("c1", Attacker), ("d2", Attacker), ("e2", Attacker), ("f5", Attacker), ("d1", Defender), ("e1", King), ("b5", Defender)] AttackerSide
      map (squareName 11) (gsCaptures (go gs "f5" "f1")) `shouldBe` ["d1"]
      gsCaptures (go (old gs Classic) "f5" "f1") `shouldBe` []

    it "shield walls belong to the Copenhagen boards" $ do
      let wall v = length (gsCaptures (go (at v [("c1", Attacker), ("d2", Attacker), ("e2", Attacker), ("f5", Attacker), ("d1", Defender), ("e1", Defender), ("b5", King)] AttackerSide) "f5" "f1"))
      map wall [Tablut, Classic] `shouldBe` [0, 2]

  -- -----------------------------------------------------------------------
  -- Property-based tests: Board symmetry
  -- -----------------------------------------------------------------------

  describe "Board symmetry properties" $ do
    it "rotate90 four times is identity" $ hedgehog $ do
      board <- forAll genBoard
      rotate90 (rotate90 (rotate90 (rotate90 board))) === board

    it "mirror twice is identity" $ hedgehog $ do
      board <- forAll genBoard
      mirrorBoard (mirrorBoard board) === board

    it "canonicalBoardKey is invariant under rotation" $ hedgehog $ do
      board <- forAll genBoard
      let key = canonicalBoardKey board
      canonicalBoardKey (rotate90 board) === key

    it "canonicalBoardKey is invariant under mirror" $ hedgehog $ do
      board <- forAll genBoard
      let key = canonicalBoardKey board
      canonicalBoardKey (mirrorBoard board) === key

    it "canonicalBoardKey is invariant under all 8 symmetry variants" $ hedgehog $ do
      board <- forAll genBoard
      let key = canonicalBoardKey board
          keys = map canonicalBoardKey (symmetryVariants board)
      keys === replicate 8 key

    it "symmetryVariants produces exactly 8 boards" $ hedgehog $ do
      board <- forAll genBoard
      length (symmetryVariants board) === 8

    it "rotation preserves board dimensions" $ hedgehog $ do
      board <- forAll genBoard
      let rotated = rotate90 board
      V.length rotated === V.length board
      V.length (V.head rotated) === V.length (V.head board)

    it "mirror preserves board dimensions" $ hedgehog $ do
      board <- forAll genBoard
      let mirrored = mirrorBoard board
      V.length mirrored === V.length board
      V.length (V.head mirrored) === V.length (V.head board)

  -- -----------------------------------------------------------------------
  -- Property-based tests: Movement/action consistency
  -- -----------------------------------------------------------------------

  describe "Movement/action consistency" $ do
    it "every action in getPossibleActions passes isActionPossible" $ hedgehog $ do
      gs <- forAll genGameState
      let actions = getPossibleActions gs
      annotateShow (length actions)
      assert $ all (isActionPossible gs) actions

    it "every action is orthogonal (same row or same column)" $ hedgehog $ do
      gs <- forAll genGameState
      let actions = getPossibleActions gs
      assert $ all (\a -> row (from a) == row (to a)
                       || col (from a) == col (to a)) actions

    it "no action has from == to" $ hedgehog $ do
      gs <- forAll genGameState
      let actions = getPossibleActions gs
      assert $ all (\a -> from a /= to a) actions

-- ---------------------------------------------------------------------------
-- Tips
-- ---------------------------------------------------------------------------

validDate :: T.Text -> Bool
validDate d = case map T.unpack (T.splitOn "-" d) of
  [y, m, dd] -> length y == 4 && length m == 2 && length dd == 2
             && m >= "01" && m <= "12" && dd >= "01" && dd <= "31"
  _ -> False

shouldBe' :: [Tip] -> [Tip] -> Expectation
shouldBe' a b = map tipId a `shouldBe` map tipId b

tipSpec :: Tip -> Spec
tipSpec t = it (T.unpack (tipId t)) $ do
  let gs0    = tipState t
      moves  = tipMoves t
      states = scanl act gs0 moves
      first  = states !! 1
      wins s gs = finished (gsResult gs) && winner (gsResult gs) == Just s
      winning gs = any (wins (turnSide gs) . act gs) (getPossibleActions gs)
      replies = map (act first) (getPossibleActions first)
      capturing gs = any (not . null . gsCaptures . act gs) (getPossibleActions gs)
      landing = to (head moves)
  turnSide gs0 `shouldBe` tipSide t
  -- The line is legal and nothing ends it early.
  [ isActionPossible gs m | (gs, m) <- zip states moves ] `shouldSatisfy` and
  map (finished . gsResult) (init states) `shouldSatisfy` all not
  case tipClaim t of
    WinsNow     -> first `shouldSatisfy` wins (tipSide t)
    ForcesWin   -> do
      replies `shouldSatisfy` (not . null)
      replies `shouldSatisfy` all (\gs -> not (finished (gsResult gs)) && winning gs)
      last states `shouldSatisfy` wins (tipSide t)
    StopsEscape -> do
      gs0 { gsTurn = gsTurn gs0 + 1 } `shouldSatisfy` winning
      first `shouldSatisfy` (not . winning)
      concatMap gsCaptures replies `shouldSatisfy` notElem landing
    Forks       -> do
      gsCaptures first `shouldBe` []
      replies `shouldSatisfy` all capturing
      replies `shouldSatisfy` all (null . gsCaptures)
      gsCaptures (last states) `shouldSatisfy` (not . null)
    StopsCapture -> do
      gs0 { gsTurn = gsTurn gs0 + 1 } `shouldSatisfy` capturing
      concatMap gsCaptures replies `shouldBe` []
    Takes n     -> length (nub (gsCaptures first)) `shouldBe` n
    StandsSafe  -> do
      gsCaptures first `shouldBe` []
      pieceAt (gsBoard first) landing `shouldSatisfy` (/= Empty)
      concatMap gsCaptures replies `shouldSatisfy` notElem landing

-- ---------------------------------------------------------------------------
-- Generators
-- ---------------------------------------------------------------------------

genPiece :: Gen Piece
genPiece = Gen.element [Empty, Attacker, Defender, King]

-- | Generate a random square board with odd side length (matching real Tafl boards).
genBoard :: Gen Board
genBoard = do
  half <- Gen.int (Range.linear 3 9)
  let n = 2 * half + 1   -- odd sizes: 7, 9, 11, ..., 19
  V.replicateM n (V.replicateM n genPiece)

-- | Generate a game state by playing random legal moves from an initial position.
genGameState :: Gen GameState
genGameState = do
  variant <- Gen.element [minBound .. maxBound]
  version <- Gen.int (Range.constant 1 currentRulesVersion)
  let gs0 = initialStateFor version variant
  numMoves <- Gen.int (Range.linear 0 30)
  playRandomMoves numMoves gs0

-- | Play up to n random legal moves, stopping early if the game ends.
playRandomMoves :: Int -> GameState -> Gen GameState
playRandomMoves 0 gs = pure gs
playRandomMoves n gs
  | finished (gsResult gs) = pure gs
  | otherwise = case getPossibleActions gs of
      [] -> pure gs
      actions -> do
        move <- Gen.element actions
        playRandomMoves (n - 1) (act gs move)

-- | Plays a lesson from a step on, down every line that it accepts.
playLesson :: GameState -> [TutorialStep] -> Expectation
playLesson _ [] = pure ()
playLesson before (s : rest) = case tsKind s of
  InfoStep -> playLesson gs rest
  MoveStep m reply -> do
    getPossibleActions gs `shouldSatisfy` (m `elem`)
    sound (act gs m)
    case reply of
      Nothing -> playLesson (act gs m) rest
      Just r -> do
        let gs' = act gs m
        finished (gsResult gs') `shouldBe` False
        getPossibleActions gs' `shouldSatisfy` (r `elem`)
        -- The reply is there to be shown that it can't stop the king.
        meetsGoal (tsSide s) OpensTwoWays gs' `shouldBe` True
        playLesson (act gs' r) rest
  ChallengeStep goal -> do
    let answers = [ g | m <- getPossibleActions gs, let g = act gs m, meetsGoal (tsSide s) goal g ]
    length answers `shouldSatisfy` (> 0)
    -- A challenge has something to find.
    length answers `shouldSatisfy` (<= 5)
    forM_ answers $ \g -> sound g >> playLesson g rest
  where
    gs = maybe carried id (tsPosition s)
    carried | turnSide before == tsSide s = before
            | otherwise = before { gsTurn = gsTurn before + 1 }
    wins side g = [ m | m <- getPossibleActions g, meetsGoal side WinsGame (act g m) ]
    -- A move that doesn't win passes up no win, and leaves none to the other side.
    sound g
      | finished (gsResult g) = pure ()
      | otherwise = do
          wins (tsSide s) gs `shouldBe` []
          wins (turnSide g) g `shouldBe` []
