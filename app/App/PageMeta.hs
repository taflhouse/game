{-# LANGUAGE OverloadedStrings #-}
-- | The title and description each page shows to browsers and search engines.
module App.PageMeta
  ( PageMeta(..)
  , pageMeta
  ) where

import Miso (URI(..))
import Miso.String (MisoString, ms, fromMisoString)

import Tafl.Rules (BoardVariant(..))
import Tafl.Tips

import App.Model
import App.Route
import Tafl.Lessons (TutorialLesson(..), lookupLesson)
import App.View.Club (variantGrid, variantNotes)
import App.View.Tip (tipSummary)

data PageMeta = PageMeta
  { pmTitle       :: MisoString
  , pmDescription :: MisoString
  , pmPath        :: Maybe MisoString   -- ^ address for search engines; Nothing keeps the page out
  } deriving (Eq)

-- | Nothing while the page is still working out what to show. Pages with an
-- address here are saved as HTML at build time (see e2e/prerender.mjs).
pageMeta :: Model -> Maybe PageMeta
pageMeta m = case mScreen m of
  HomeScreen
    | mToday m == "" -> Nothing   -- the tip isn't there yet
    | otherwise -> public homeURI "Play Hnefatafl and other tafl games online" homeDescription
  LearnScreen -> case mTutorialLessonId m of
    Nothing -> public learnURI "Learn to play tafl and Hnefatafl"
      "Interactive tutorials for Tablut, Brandubh and Copenhagen Hnefatafl, starting with how the pieces move."
    Just lid -> case lookupLesson (fromMisoString lid) of
      Just l  -> public (learnLessonURI lid) (ms (tlTitle l) <> ": " <> boardName (tlVariant l) <> " tutorial")
        (ms (tlDescription l) <> " Part of an interactive tutorial in the " <> boardName (tlVariant l) <> " rules.")
      Nothing -> private "Tutorial not found"
  TipsScreen
    | mToday m == "" -> Nothing
    | otherwise -> public tipsURI "Tafl tips and puzzles"
        "Short positions to study on each board, with every move explained."
  TipScreen tid
    | mToday m == "" -> Nothing
    | otherwise -> case lookupPublishedTip (fromMisoString (mToday m)) (fromMisoString tid) of
        Just t  -> public (tipURI tid) (ms (tipTitle t) <> ": " <> boardName (tipVariant t) <> " tip")
          (tipSummary t <> ". " <> ms (tipIntro t))
        Nothing -> private "Tip not found"
  BoardsScreen -> public boardsURI "Tafl boards and variants"
    "Compare nine tafl boards, from Brandubh on 7\xD7\&7 to Alea Evangelii on 19\xD7\&19."
  HistoryScreen -> public historyURI "The history of tafl and Hnefatafl"
    "How tafl spread with the Vikings, gave way to chess, and came back through the journal of Carl Linnaeus."
  BoardScreen Classic -> public (boardURI Classic) "Hnefatafl rules, Copenhagen 11\xD7\&11"
    "Learn the Copenhagen rules of Hnefatafl with diagrams, from the opening position to shield walls and exit forts."
  BoardScreen Tablut -> public (boardURI Tablut) "Tablut rules, 9\xD7\&9"
    "Learn Tablut with diagrams: how pieces move, when the king is captured, and what Linnaeus left out."
  BoardScreen Brandubh -> public (boardURI Brandubh) "Brandubh rules, 7\xD7\&7"
    "Learn the Irish game of Brandubh with diagrams, and see where modern versions disagree."
  BoardScreen v ->
    let (name, provenance, sentence) = variantNotes v
    in public (boardURI v) (name <> " board, " <> variantGrid v)
         (sentence <> " " <> provenance <> ". See the opening position and play online.")
  TournamentsScreen -> public tournamentsURI "Tafl tournaments"
    "Host a tafl tournament for your group in Swiss, round robin or elimination format."
  LadderScreen           -> private "The ladder"
  TournamentScreen       -> private "Tournament"
  CreateTournamentScreen -> private "New tournament"
  SignInScreen           -> private "Sign in"
  SignUpScreen           -> private "Create an account"
  ConfigScreen           -> private "New game"
  ConfigureScreen        -> private "New game"
  JoinScreen             -> private "Join a game"
  GameScreen             -> private "Game"
  ReplayScreen           -> private "Game replay"
  ProfileScreen          -> private "Profile"
  ProfileEditScreen      -> private "Edit profile"
  YourGamesScreen        -> private "Your games"
  PlayerScreen           -> private "Player"
  LoadingScreen          -> Nothing
  LoungeScreen           -> Nothing
  where
    public uri title description = Just (PageMeta (title <> suffix) description (Just ("/" <> uriPath uri)))
    private title = Just (PageMeta (title <> suffix) homeDescription Nothing)
    suffix = " | Taflhouse"
    boardName v = let (name, _, _) = variantNotes v in name
    -- Also in static/index.html.
    homeDescription = "Play tafl online, one of the oldest board games of northern Europe. Take on live opponents or a game engine in your browser."
