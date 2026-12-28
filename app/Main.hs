{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Miso (Effect, ROOT, get, io_, startApp, defaultEvents, getURI, uriSub, Component(..), LogLevel(..), component)
import Miso.DSL (asyncCallback, Function(..), JSVal)
import Supabase.Miso.Realtime (Channel)

import App.Model (Model(..), Screen(..), initModel)
import App.Action (Action(..))
import App.Route (parseRoute, Route(..))
import App.PageMeta (PageMeta(..), pageMeta)
import App.Update (updateModel)
import App.View (viewModel)
import App.FFI (js_onDocumentDblClick, js_onKeyboardShortcut, js_setPageMeta)
import App.Game.Model (GameModel, GameProps, GameRefs(..), initialGameModel)
import App.Game.Action (GameAction(..))
import App.Game.Update (updateGame)
import App.Game.View (viewGame)
import App.Replay.Model (ReplayModel, ReplayProps, initialReplayModel)
import App.Replay.Action (ReplayAction(..))
import App.Replay.Update (updateReplay)
import App.Replay.View (viewReplay)
import App.Tutorial.Model (TutorialModel, TutorialProps, initialTutorialModel)
import App.Tutorial.Action (TutorialAction(..))
import App.Tutorial.Update (updateTutorial)
import App.Tutorial.View (viewTutorial)

#ifdef WASM
foreign export javascript "hs_start" main :: IO ()
#endif

-- | Keep the browser's title and the page's description in step with the screen.
syncPageMeta :: IORef (Maybe PageMeta) -> Effect ROOT () Model Action
syncPageMeta shownRef = do
  m <- get
  case pageMeta m of
    Nothing   -> pure ()
    Just meta -> io_ $ do
      shown <- readIORef shownRef
      when (shown /= Just meta) $ do
        ok <- js_setPageMeta (pmTitle meta) (pmDescription meta) (fromMaybe "" (pmPath meta))
        when ok $ writeIORef shownRef (Just meta)

main :: IO ()
main = do
  metaRef          <- newIORef Nothing
  channelRef       <- newIORef (Nothing :: Maybe Channel)
  chatChannelRef   <- newIORef (Nothing :: Maybe Channel)
  clockRef         <- newIORef (Nothing :: Maybe Int)
  voiceChannelRef  <- newIORef (Nothing :: Maybe Channel)
  peerConnRef      <- newIORef (Nothing :: Maybe JSVal)
  mediaStreamRef   <- newIORef (Nothing :: Maybe JSVal)
  videoStreamRef   <- newIORef (Nothing :: Maybe JSVal)
  loungeChannelRef <- newIORef (Nothing :: Maybe Channel)
  let refs = GameRefs channelRef chatChannelRef clockRef voiceChannelRef peerConnRef mediaStreamRef videoStreamRef
  uri <- getURI
  let screen0 = case parseRoute uri of
        PlayRoute _ -> LoadingScreen
        GameRoute _ -> LoadingScreen
        LoungeRoute -> LoungeScreen
        LearnRoute  -> LearnScreen
        LearnLessonRoute _ -> LearnScreen
        _           -> HomeScreen
      gameComp = (component initialGameModel (updateGame refs) viewGame)
        { mount   = Just GameMount
        , unmount = Just GameUnmount
        }
      replayComp = (component initialReplayModel updateReplay viewReplay)
        { mount   = Just ReplayMount
        , unmount = Just ReplayUnmount
        }
      tutorialComp = (component initialTutorialModel updateTutorial viewTutorial)
        { mount   = Just TutorialMount
        , unmount = Just TutorialUnmount
        }
  startApp defaultEvents (app metaRef loungeChannelRef screen0 gameComp replayComp tutorialComp)
  where
    app metaRef lcRef s gc rc tc = Component
      { model            = initModel { mScreen = s }
      , hydrateModel     = Nothing
      , update           = \action -> updateModel lcRef action >> syncPageMeta metaRef
      , view             = viewModel gc rc tc
      , subs             = [ uriSub HandleURI
                           , \sink -> getURI >>= sink . HandleURI
                           , \sink -> sink CheckSession
                           , \sink -> do
                               cb <- Function <$> asyncCallback (sink DocumentDblClick)
                               js_onDocumentDblClick cb
                           , \sink -> do
                               undoCb <- Function <$> asyncCallback (sink Undo)
                               js_onKeyboardShortcut undoCb
                           ]
      , styles           = []
      , scripts          = []
      , mountPoint       = Nothing
      , logLevel         = Off
      , mailbox          = \val -> Just (GameMailbox val)
      , bindings         = []
      , eventPropagation = False
      , mount            = Nothing
      , unmount          = Nothing
      }
