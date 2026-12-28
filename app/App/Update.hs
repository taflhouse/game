{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
module App.Update (updateModel) where

import Prelude hiding ((.))
import Control.Category ((.))
import Control.Concurrent (threadDelay)
import Control.Monad (filterM, forM_, when)
import Data.Char (isSpace, toLower)
import Data.IORef (IORef, readIORef, writeIORef)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Ord (Down(..))
import qualified Data.Text as T
import Miso hiding ((!!))
import Miso.DSL (fromJSValUnchecked, toJSVal, asyncCallback, asyncCallback1, Function(..))
import Miso.String (MisoString, ms, fromMisoString)
import Miso.JSON (Value, FromJSON(..), ToJSON(..), fromJSON, Result(..), object, (.=), (.:), parseMaybe, withObject)
import Miso.Lens (assign, use)
import Supabase.Miso.Core (runSupabase, successCallback, errorCallback)
import Supabase.Miso.Auth
  ( signUpEmail, signInWithPassword, signOut, signInAnonymously, getSession, getUser
  , resetPasswordForEmail
  , SignUpEmail(..), SignUpEmailOptions(..), SignInCredentials(..), Email(..), Password(..)
  , defaultSignOutOptions, defaultSignInAnonymouslyOptions, defaultSignUpEmailOptions
  , defaultResetPasswordOptions
  , AuthResponse(..), AuthData(..), Session(..), User(..), AppMetadata(..)
  )
import Supabase.Miso.Database (insert, selectWithFilters, updateTable, InsertOptions(..), FetchOptions(..), UpdateOptions(..), eq, neq, gt)
import Supabase.Miso.Realtime (Channel, subscribeToTable, removeChannel)


import Tafl.PastGames (Answered(..), answerLoad, beginLoad, cancelLoad, loadRun)
import Tafl.Rules (BoardVariant(..), variantSlug)
import Tafl.Showcase (Frame(..), showcaseFrames)

import App.JSON (GameRow(..), Profile(..), GameRecord(..), TournamentRow(..), TournamentPlayerRow(..), TournamentPairingRow(..))
import App.Model
import App.Action
import App.Route
import App.FFI

-- ---------------------------------------------------------------------------
-- Update
-- ---------------------------------------------------------------------------

updateModel :: IORef (Maybe Channel) -> Action -> Effect ROOT () Model Action
updateModel loungeChannelRef = \case
  NoOp -> pure ()

  -- Navigation -----------------------------------------------------------

  StartGame ->
    io (StartGameWithId <$> js_generateUUID)

  StartGameWithId uuid -> do
    m <- get
    modify $ \x -> x
      { mGameInitData = Just (NewLocalGame uuid (mVariant m) (mGameMode m)
                               (mAiSide m) (mAiDepth m) (mAiNodeLimit m))
      , mScreen = GameScreen
      }

  GotoHome ->
    io_ $ pushURI homeURI

  GotoSignIn -> do
    clearAuthNotes
    io_ $ pushURI signInURI

  GotoSignUp -> do
    clearAuthNotes
    io_ $ pushURI signUpURI

  GotoConfig ->
    io_ $ pushURI configURI

  GotoJoin ->
    io_ $ pushURI joinBareURI

  GotoLesson lid ->
    io_ $ pushURI (learnLessonURI lid)

  GotoLearn -> do
    modify $ \m -> m { mNavMenuOpen = False }
    io_ $ pushURI learnURI

  GotoTips -> do
    modify $ \m -> m { mTipFilter = Nothing }
    io_ $ pushURI tipsURI

  GotoTip tid ->
    io_ $ pushURI (tipURI tid)

  GotoBoards ->
    io_ $ pushURI boardsURI

  GotoBoard v ->
    io_ $ pushURI (boardURI v)

  GotoHistory ->
    io_ $ pushURI historyURI

  GotoLadder -> do
    modify $ \m -> m { mNavMenuOpen = False }
    io_ $ pushURI ladderURI

  SetTipFilter v ->
    modify $ \m -> m { mTipFilter = v }

  SetToday now ->
    modify $ \m -> m { mToday = now }

  -- Tip playback ---------------------------------------------------------

  -- Plays on from where the line stands, or from the start once it is over.
  PlayTip tid total -> do
    modify $ \m ->
      let demo = mTipDemo m
          step = if tdTip demo == tid && tdStep demo < total then tdStep demo + 1 else 1
      in m { mTipDemo = TipDemo tid step (tdRun demo + 1) (step < total) }
    scheduleTipMove total

  PauseTip ->
    modify $ \m -> m { mTipDemo = (mTipDemo m) { tdPlaying = False, tdRun = tdRun (mTipDemo m) + 1 } }

  -- Back to the start; a line that is playing keeps playing.
  RestartTip tid total -> do
    modify $ \m ->
      let demo = mTipDemo m
      in m { mTipDemo = TipDemo tid 0 (tdRun demo + 1) (tdTip demo == tid && tdPlaying demo) }
    scheduleTipMove total

  ShowTipStep tid step ->
    modify $ \m -> m { mTipDemo = TipDemo tid step (tdRun (mTipDemo m) + 1) False }

  AdvanceTip run total -> do
    m <- get
    let demo = mTipDemo m
        step = tdStep demo + 1
    when (tdRun demo == run && tdPlaying demo) $ do
      modify $ \x -> x { mTipDemo = demo { tdStep = step, tdPlaying = step < total } }
      scheduleTipMove total

  -- The game on the home page ----------------------------------------------

  PlayHero playing -> do
    modify $ \m -> m { mHeroDemo = (mHeroDemo m) { hdPlaying = playing, hdRun = hdRun (mHeroDemo m) + 1 } }
    when playing scheduleHeroMove

  RestartHero -> do
    modify $ \m -> m { mHeroDemo = (mHeroDemo m) { hdStep = 0, hdRun = hdRun (mHeroDemo m) + 1 } }
    playing <- hdPlaying . mHeroDemo <$> get
    when playing scheduleHeroMove

  AdvanceHero run -> do
    m <- get
    let demo = mHeroDemo m
    when (hdRun demo == run && hdPlaying demo && mScreen m == HomeScreen) $ do
      let next = (hdStep demo + 1) `mod` length showcaseFrames
      modify $ \x -> x { mHeroDemo = demo { hdStep = next } }
      scheduleHeroMove

  ToggleConfigExpand ->
    modify $ \m -> m { mConfigExpanded = not (mConfigExpanded m), mConfigModeChosen = False }

  -- Game config ----------------------------------------------------------

  SetGameMode mode -> do
    modify $ \m -> m
      { mGameMode = mode
      , mTimeControl = case mode of
          MultiplayerMode -> BlitzControl 1200000  -- 20 min default
          _               -> NoTimeControl
      }
    io_ $ pushURI (configureURI (gameModeSlug mode))

  SetVariant variant ->
    modify $ \m -> m { mVariant = variant }

  SetAiSide side ->
    modify $ \m -> m { mAiSide = side }

  SetAiDepth d ->
    modify $ \m -> m { mAiDepth = max 1 (min 8 d) }

  SetAiNodeLimit n ->
    modify $ \m -> m { mAiNodeLimit = n }

  -- URI handling ---------------------------------------------------------

  GotoLounge ->
    io_ $ pushURI homeURI

  HandleURI uri -> do
    modify $ \x -> x { mToast = Nothing, mTipDemo = TipDemo "" 0 (tdRun (mTipDemo x) + 1) False }
    withSink $ \sink -> js_nowISO >>= sink . SetToday
    io_ js_scrollToTop
    m <- get
    -- Clean up lounge channel when leaving home screen (lounge)
    when (mScreen m == HomeScreen && not (isHomeRoute (parseRoute uri))) $
      io_ $ do
        mCh <- readIORef loungeChannelRef
        case mCh of
          Just ch -> removeChannel ch
          Nothing -> pure ()
        writeIORef loungeChannelRef Nothing
    case parseRoute uri of
      PlayRoute uuid
        | mScreen m == GameScreen
        , Just initData <- mGameInitData m
        , gameInitUuid initData == uuid -> pure ()
        | otherwise -> do
            modify $ \x -> x { mScreen = LoadingScreen }
            selectWithFilters "games" "*"
              [eq "id" uuid]
              (FetchOptions Nothing Nothing Nothing Nothing)
              ResumeGameLoaded ResumeGameLoadError
      GameRoute uuid ->
        modify $ \x -> x
          { mScreen       = ReplayScreen
          , mReplayGameId = Just uuid
          }
      HomeRoute -> do
        -- Clean up any existing lounge channel before re-subscribing
        io_ $ do
          mCh <- readIORef loungeChannelRef
          case mCh of
            Just ch -> removeChannel ch
            Nothing -> pure ()
          writeIORef loungeChannelRef Nothing
        modify $ \x -> x
          { mScreen = HomeScreen
          , mGameInitData = Nothing
          , mLoungeLoading = True
          , mLoungeFilter = Nothing
          , mLoungeOpen = []
          , mLoungeLive = []
          , mHeroDemo = HeroDemo 0 False (hdRun (mHeroDemo x) + 1)
          }
        withSink $ \sink -> do
          still <- js_reducedMotion
          when (not still) $ sink (PlayHero True)
        loadLoungeGames
        subscribeToTable "lounge" "games" ""
          LoungeRealtimeChange LoungeRealtimeSubscribed LoungeRealtimeError
      PlayerRoute uname -> do
        modify $ \x -> x
          { mScreen = PlayerScreen
          , mPlayerDetail = Nothing
          , mPlayerGames = []
          , mPlayerGamesLoading = True
          }
        selectWithFilters "profiles" "*"
          [eq "username" uname]
          (FetchOptions Nothing Nothing Nothing Nothing)
          PlayerProfileLoaded PlayerProfileLoadError
      SignInRoute -> do
        modify $ \x -> x { mScreen = SignInScreen }
        assign (mAuth . authError) Nothing
        assign (mAuth . authMessage) Nothing
      SignUpRoute -> do
        modify $ \x -> x { mScreen = SignUpScreen }
        assign (mAuth . authError) Nothing
        assign (mAuth . authMessage) Nothing
      ConfigRoute board ->
        modify $ \x -> x { mScreen = ConfigScreen, mVariant = fromMaybe (mVariant x) board, mConfigModeChosen = False
                         , mTimeControl = NoTimeControl }
      ConfigureRoute mSlug ->
        modify $ \x -> x
          { mScreen = ConfigureScreen
          , mGameMode = fromMaybe AiMode (mSlug >>= slugToGameMode)
          }
      ProfileRoute ->
        modify $ \x -> x { mScreen = ProfileScreen }
      ProfileEditRoute -> do
        m' <- get
        modify $ \x -> x
          { mScreen          = ProfileEditScreen
          , mEditUsername     = maybe "" pUsername (mProfile m')
          , mEditDisplayName = maybe "" (maybe "" id . pDisplayName) (mProfile m')
          }
      LoungeRoute ->
        io_ $ pushURI homeURI  -- lounge is now the home screen
      YourGamesRoute -> do
        modify $ \x -> x { mScreen = YourGamesScreen, mGamesLoading = True }
        loadPastGames
      LearnRoute ->
        modify $ \x -> x { mScreen = LearnScreen, mTutorialLessonId = Nothing }
      LearnLessonRoute lid ->
        modify $ \x -> x { mScreen = LearnScreen, mTutorialLessonId = Just lid }
      TipsRoute ->
        modify $ \x -> x { mScreen = TipsScreen }
      TipRoute tid ->
        modify $ \x -> x { mScreen = TipScreen tid }
      BoardsRoute ->
        modify $ \x -> x { mScreen = BoardsScreen }
      BoardRoute v ->
        modify $ \x -> x { mScreen = BoardScreen v }
      HistoryRoute ->
        modify $ \x -> x { mScreen = HistoryScreen }
      LadderRoute -> do
        modify $ \x -> x { mScreen = LadderScreen, mRankingsLoading = True }
        loadRankings
      TournamentsRoute -> do
        modify $ \x -> x
          { mScreen = TournamentsScreen
          , mTournamentsLoading = True
          , mTournaments = []
          }
        loadTournaments
      TournamentRoute tid -> do
        modify $ \x -> x
          { mScreen = TournamentScreen
          , mTournamentLoading = True
          , mTournament = Nothing
          , mTournamentPlayers = []
          , mTournamentPairings = []
          , mTournamentRound = 1
          , mTournamentConfirm = Nothing
          }
        selectWithFilters "tournaments" "*"
          [eq "id" tid]
          (FetchOptions Nothing Nothing Nothing Nothing)
          TournamentLoaded TournamentLoadError
        selectWithFilters "tournament_players" "*"
          [eq "tournament_id" tid]
          (FetchOptions Nothing Nothing (Just ("score", False)) Nothing)
          TournamentPlayersLoaded TournamentLoadError
        selectWithFilters "tournament_pairings" "*"
          [eq "tournament_id" tid]
          (FetchOptions Nothing Nothing (Just ("round_number", True)) Nothing)
          TournamentPairingsLoaded TournamentLoadError
      TournamentCodeRoute code -> do
        modify $ \x -> x
          { mScreen = TournamentScreen
          , mTournamentLoading = True
          , mTournament = Nothing
          , mTournamentPlayers = []
          , mTournamentPairings = []
          , mTournamentRound = 1
          , mTournamentConfirm = Nothing
          }
        withSink $ \sink -> do
          okCb  <- successCallback sink (\_ -> TournamentByCodeLoaded (toJSON ([] :: [Value]))) TournamentByCodeLoaded
          errCb <- errorCallback sink TournamentLoadError
          js_runSupabaseRpc "get_tournament_by_invite_code" (object ["p_code" .= code]) okCb errCb
      CreateTournamentRoute ->
        modify $ \x -> x
          { mScreen = CreateTournamentScreen
          , mTFormName = ""
          , mTFormDescription = ""
          , mTFormFormat = "swiss"
          , mTFormVariant = Tablut
          , mTFormTimeControl = NoTimeControl
          , mTFormIsRated = True
          , mTFormMaxPlayers = ""
          , mTFormIsPrivate = False
          , mTFormRoundInterval = 0
          , mTFormForfeitTimeout = 1440
          }
      JoinRoute mCode -> do
        modify $ \x -> x
          { mScreen        = JoinScreen
          , mJoinCodeInput = fromMaybe (mJoinCodeInput x) mCode
          }
        case mCode of
          -- Resolve the code before asking for a name or signing anyone in.
          -- Games are world-readable, so a visitor to a finished game reaches
          -- the replay without a username and without an anonymous account.
          Just code -> do
            modify $ \x -> x { mJoinResolving = True }
            selectWithFilters "games" "*"
              [eq "invite_code" code]
              (FetchOptions Nothing Nothing Nothing Nothing)
              JoinCodeResolved (\_ -> JoinCodeResolveFailed)
          Nothing -> pure ()

  -- Home UI --------------------------------------------------------------

  ToggleQuoteRef -> do
    m <- get
    let opening = not (mShowQuoteRef m)
        gen = mQuoteRefGen m + 1
    modify $ \x -> x { mShowQuoteRef = opening, mQuoteRefGen = gen }
    when opening $
      withSink $ \sink -> do
        threadDelay 5000000
        sink (DismissQuoteRefTimed gen)

  DismissQuoteRef ->
    modify $ \m -> m { mShowQuoteRef = False }

  DismissQuoteRefTimed gen -> do
    m <- get
    when (mQuoteRefGen m == gen) $
      modify $ \x -> x { mShowQuoteRef = False }

  ChooseTheme mode -> do
    io_ (js_setTheme mode)
    modify $ \m -> m { mThemeMode = mode, mThemeTip = False }

  SetThemeMode mode tip ->
    modify $ \m -> m { mThemeMode = mode, mThemeTip = tip }

  DismissThemeTip -> do
    io_ js_dismissThemeTip
    modify $ \m -> m { mThemeTip = False }

  -- Toast ----------------------------------------------------------------

  ShowToast msg -> do
    modify $ \m -> m { mToast = Just msg }
    withSink $ \sink -> do
      threadDelay 5000000
      sink DismissToast

  DismissToast ->
    modify $ \m -> m { mToast = Nothing }

  -- Config UI ------------------------------------------------------------

  ToggleDepthInfo ->
    modify $ \m -> m { mShowDepthInfo = not (mShowDepthInfo m) }

  ToggleNodesInfo ->
    modify $ \m -> m { mShowNodesInfo = not (mShowNodesInfo m) }

  -- Auth -----------------------------------------------------------------

  SetAuthEmail e ->
    assign (mAuth . authEmail) e

  SetAuthPassword p ->
    assign (mAuth . authPassword) p

  DoSignIn -> do
    email <- use (mAuth . authEmail)
    pwd   <- use (mAuth . authPassword)
    assign (mAuth . authLoading) True
    assign (mAuth . authError) Nothing
    assign (mAuth . authMessage) Nothing
    let creds = SignInCredentials
          { sicEmail    = Email email
          , sicPassword = Password pwd
          }
    signInWithPassword creds AuthSuccess AuthError

  ForgotPassword -> do
    email <- use (mAuth . authEmail)
    if email == ""
      then assign (mAuth . authError) (Just "Please enter your email address.")
      else do
        assign (mAuth . authLoading) True
        assign (mAuth . authError) Nothing
        resetPasswordForEmail (Email email) defaultResetPasswordOptions
          ForgotPasswordSent ForgotPasswordError

  ForgotPasswordSent _ -> do
    assign (mAuth . authLoading) False
    assign (mAuth . authMessage) (Just "Password reset email sent. Check your inbox.")

  ForgotPasswordError msg -> do
    assign (mAuth . authLoading) False
    assign (mAuth . authError) (Just (friendlyAuthError msg))

  LinkExpired path -> do
    modify $ \m -> m { mLinkExpired = True }
    -- Someone who signed up from an invite still means to join that game.
    case T.stripPrefix "/join/" (fromMisoString path) of
      Just code | code /= "" ->
        modify $ \m -> m { mJoinCodeInput = ms code, mDeferredMpAction = Just DeferJoin }
      _ -> pure ()

  PasswordResetOpened ->
    modify $ \m -> m { mPasswordReset = True }

  SubmitNewPassword -> do
    pwd <- use (mAuth . authPassword)
    assign (mAuth . authLoading) True
    assign (mAuth . authError) Nothing
    authRequest "updateUser" (object ["password" .= pwd]) NewPasswordSaved

  NewPasswordSaved _ -> do
    assign mAuth initAuthState
    modify $ \m -> m { mPasswordReset = False }
    withSink $ \sink -> sink (ShowToast "Your new password is saved.")

  KeepOldPassword -> do
    assign mAuth initAuthState
    modify $ \m -> m { mPasswordReset = False }

  DoResendLink -> do
    email <- use (mAuth . authEmail)
    assign (mAuth . authLoading) True
    assign (mAuth . authError) Nothing
    m <- get
    io $ do
      origin <- js_getOrigin
      pure $ DoResendLinkWith $ object $
        [ "type" .= ("signup" :: MisoString), "email" .= email ] ++
        [ "options" .= object ["emailRedirectTo" .= (origin <> "/join/" <> mJoinCodeInput m)]
        | mDeferredMpAction m == Just DeferJoin, mJoinCodeInput m /= "" ]

  DoResendLinkWith details ->
    authRequest "resend" details ResendLinkSent

  -- Supabase gives the same answer whether or not there is such an account.
  ResendLinkSent _ -> do
    assign (mAuth . authLoading) False
    assign (mAuth . authMessage) (Just "If your account still needs confirming, a new link is on its way.")

  DoSignUp -> do
    email <- use (mAuth . authEmail)
    pwd   <- use (mAuth . authPassword)
    m <- get
    assign (mAuth . authLoading) True
    assign (mAuth . authError) Nothing
    assign (mAuth . authMessage) Nothing
    let hasJoinCode = mDeferredMpAction m == Just DeferJoin && mJoinCodeInput m /= ""
    if hasJoinCode
      then io $ do
        origin <- js_getOrigin
        let opts = Just defaultSignUpEmailOptions
              { sueEmailRedirectTo = Just (origin <> "/join/" <> mJoinCodeInput m) }
            signup = SignUpEmail
              { sueEmail = Email email, suePassword = pwd, sueOptions = opts }
        pure (DoSignUpWith signup)
      else do
        let signup = SignUpEmail
              { sueEmail = Email email, suePassword = pwd, sueOptions = Nothing }
        signUpEmail signup AuthSuccess AuthError

  DoSignUpWith signup ->
    signUpEmail signup AuthSuccess AuthError

  AuthSuccess resp ->
    case adSession (arData resp) of
      Just sess -> do
        modify $ \m -> m
          { mSession    = Just sess
          , mLocalGames = []
          -- Nothing from a guest session carries over to the account.
          , mPastGames  = []
          , mGuestName  = Nothing
          , mJoinNameInput = if mGuestName m == Nothing then mJoinNameInput m else ""
          }
        assign mAuth initAuthState
        migrateLocalGames sess
        loadPastGames
        loadProfile sess
        m <- get
        case mDeferredMpAction m of
          Just DeferJoin -> do
            modify $ \x -> x { mDeferredMpAction = Nothing, mPendingRatedJoin = Nothing }
            io_ $ pushURI (joinURI (mJoinCodeInput m))
          _ -> io_ $ pushURI homeURI
      Nothing -> do
        assign mAuth initAuthState
        assign (mAuth . authMessage) (Just "Check your email to confirm your account.")

  AuthError msg -> do
    assign (mAuth . authError) (Just (friendlyAuthError msg))
    assign (mAuth . authLoading) False

  AnonAuthSuccess resp ->
    case adSession (arData resp) of
      Just sess -> do
        let uid   = userId (sessionUser sess)
            gName = guestNameFromId uid
        modify $ \m -> m { mSession = Just sess
                         , mGuestName = Just (if mJoinNameInput m /= ""
                                              then mJoinNameInput m else gName)
                         , mJoinNameInput = if mJoinNameInput m /= ""
                                              then mJoinNameInput m else gName }
        rememberGuestName
        m <- get
        case mDeferredMpAction m of
          Just DeferCreate         -> withSink $ \sink -> sink CreateMultiplayerGame
          Just DeferJoin           -> withSink $ \sink -> sink JoinMultiplayerGame
          Just DeferFindMatch      -> withSink $ \sink -> sink FindMatch
          Just DeferToggleInterest -> withSink $ \sink -> sink ToggleMatchInterest
          Nothing                  -> pure ()
        modify $ \x -> x { mDeferredMpAction = Nothing }
      Nothing ->
        modify $ \m -> m { mToast = Just "Anonymous sign-in failed", mDeferredMpAction = Nothing }

  AnonAuthError msg ->
    modify $ \m -> m { mToast = Just ("Sign-in failed: " <> msg), mDeferredMpAction = Nothing }

  DoSignOut -> do
    m <- get
    when (mScreen m == HomeScreen) $
      io_ $ do
        mCh <- readIORef loungeChannelRef
        case mCh of
          Just ch -> removeChannel ch
          Nothing -> pure ()
        writeIORef loungeChannelRef Nothing
    -- Clean up match interest channel
    case mMatchInterestChannel m of
      Just ch -> io_ $ removeChannel ch
      Nothing -> pure ()
    io_ $ js_setLocalStorage "taflhouse_ready" "false"
    signOut defaultSignOutOptions SignOutSuccess AuthError
    io_ $ js_setLocalStorage guestNameKey ""
    assign (mAuth . authError) Nothing
    modify $ \x -> x
      { mSession         = Nothing
      , mScreen          = HomeScreen
      , mPastGames       = []
      , mGamesLoading    = False
      , mGamesLoad       = cancelLoad (mGamesLoad x)
      , mLocalGames      = []
      , mProfile         = Nothing
      , mNeedsUsername    = False
      , mPasswordReset    = False
      , mProfileFailures  = 0
      , mProfileRetrying  = False
      , mProfileDropdown = False
      , mViewMode        = NormalView
      , mGuestName       = Nothing
      , mGameInitData    = Nothing
      , mMatchInterested      = False
      , mMatchInterestChannel = Nothing
      , mMatchToast           = Nothing
      , mMatchModal           = Nothing
      }
    io_ $ pushURI homeURI

  SignOutSuccess _ -> pure ()

  CheckSession -> do
    withSink $ \sink -> do
      expired <- js_takeExpiredLink
      when (expired /= "") $ sink (LinkExpired expired)
      reset <- js_takePasswordReset
      when reset $ sink PasswordResetOpened
    getSession
      (maybe (SessionRestored Nothing) ValidateSession)
      (\_ -> SessionRestored Nothing)

  ValidateSession sess ->
    getUser
      (\mUser -> case mUser of
        Just _  -> SessionRestored (Just sess)
        Nothing -> DoSignOut)
      (\_ -> DoSignOut)

  SessionRestored mSess ->
    withSink $ \sink -> js_getLocalStorage guestNameKey >>= sink . SessionNamed mSess

  SessionNamed mSess savedName -> do
    modify $ \m -> m { mSession = mSess, mSessionChecked = True }
    -- If a game was fetched while session was being restored, show it now.
    pendingM <- get
    case (mGameInitData pendingM, mScreen pendingM) of
      (Just (ResumeGame gr), LoadingScreen)
        | grwStatus gr == "finished" && not (isParticipant mSess gr) ->
            io_ $ replaceURI (gamePermalinkURI (grwId gr))
        | otherwise ->
            modify $ \x -> x { mScreen = GameScreen }
      _ -> pure ()
    case mSess of
      Just sess
        | amProvider (userAppMetadata (sessionUser sess)) == "anonymous" -> do
            let uid = userId (sessionUser sess)
                gName = if savedName /= "" then savedName else guestNameFromId uid
            modify $ \m' -> m' { mGuestName = Just gName
                               , mJoinNameInput = if mJoinNameInput m' == ""
                                                    then gName else mJoinNameInput m' }
            m' <- get
            when (readyToAutoJoin m') $
              withSink $ \sink -> sink JoinMultiplayerGame
        | otherwise -> do
            loadPastGames
            loadProfile sess
      Nothing -> io_ js_accountReady
    -- Restore "Ready" toggle and preferences from localStorage
    when (mSess /= Nothing) $
      withSink $ \sink -> do
        val <- js_getLocalStorage "taflhouse_ready"
        when (val == "true") $ do
          anyVal   <- js_getLocalStorage "taflhouse_match_any"
          ratedVal <- js_getLocalStorage "taflhouse_match_rated"
          timedVal <- js_getLocalStorage "taflhouse_match_timed"
          sideVal  <- js_getLocalStorage "taflhouse_match_side"
          sink (SetMatchAny (anyVal /= "false"))
          when (ratedVal /= "") $ sink (SetMatchWantRated ratedVal)
          when (timedVal /= "") $ sink (SetMatchWantTimed timedVal)
          when (sideVal  /= "") $ sink (SetMatchWantSide sideVal)
          sink ConfirmMatchFilters
    -- Check push notification status
    withSink $ \sink -> do
      permState <- js_getNotificationPermissionState
      brave     <- js_isBraveBrowser
      firefox   <- js_isFirefoxBrowser
      safari    <- js_isSafariBrowser
      edge      <- js_isEdgeBrowser
      macOS     <- js_isMacOS
      sink (InitPushStatus permState brave firefox safari edge macOS)
    -- Sync the theme mode chosen by the pre-paint script in index.html
    withSink $ \sink -> do
      mode <- js_getThemeMode
      tip  <- js_themeTipDue
      sink (SetThemeMode mode tip)
    -- Decides whether anything links to the ladder (see ladderOpen)
    loadRankings

  -- Games / migration ----------------------------------------------------

  GamesLoaded run val ->
    case fromJSON val of
      Success games -> gamesAnswered run (Just games)
      Error _       -> gamesAnswered run Nothing

  GamesLoadError run ->
    gamesAnswered run Nothing

  ReloadPastGames ->
    loadPastGames

  LocalGamesLoaded games ->
    modify $ \m -> m { mLocalGames = games }

  DoMigrateGames uid games -> do
    -- The last insert to be sent reloads the list, whether it worked or not.
    let done = replicate (length games - 1) NoOp ++ [ReloadPastGames]
    mapM_ (\(gr, next) -> do
      let gameData = object
            [ "user_id"     .= uid
            , "variant"     .= grVariant gr
            , "winner"      .= grWinner gr
            , "result_desc" .= grResultDesc gr
            , "total_moves" .= grTotalMoves gr
            , "game_mode"   .= grGameMode gr
            , "ai_side"     .= grAiSide gr
            , "ai_depth"    .= grAiDepth gr
            , "played_at"   .= grPlayedAt gr
            , "moves"       .= grMoves gr
            , "rules_version" .= grRulesVersion gr
            ]
      insert "games" gameData (InsertOptions Nothing Nothing) (\_ -> next) (\_ -> next)
      ) (zip games done)
    io_ js_clearLocalGames

  -- Profile --------------------------------------------------------------

  SetUsernameInput s ->
    modify $ \m -> m { mUsernameInput = s }

  SubmitUsername -> do
    m <- get
    case mSession m of
      Just sess -> do
        let uid = userId (sessionUser sess)
        assign (mAuth . authError) Nothing
        assign (mAuth . authLoading) True
        insert "profiles"
          (object ["id" .= uid, "username" .= mUsernameInput m])
          (InsertOptions Nothing Nothing)
          ProfileCreated ProfileCreateError
      Nothing -> pure ()

  ProfileCreated _ -> do
    assign (mAuth . authLoading) False
    m <- get
    let uid = maybe "" (userId . sessionUser) (mSession m)
    modify $ \x -> x
      { mProfile       = Just (Profile uid (mUsernameInput m) Nothing 1500.0 350.0 0)
      , mNeedsUsername  = False
      , mUsernameInput  = ""
      }
    m' <- get
    when (readyToAutoJoin m') $
      withSink $ \sink -> sink JoinMultiplayerGame

  ProfileCreateError msg -> do
    assign (mAuth . authError) (Just (friendlyProfileError msg))
    assign (mAuth . authLoading) False

  ProfileLoaded val ->
    case fromJSON val of
      Success profiles -> do
        io_ js_accountReady
        modify $ \m -> m { mProfileFailures = 0, mProfileRetrying = False }
        case (profiles :: [Profile]) of
          (p:_) -> do
            modify $ \m -> m { mProfile = Just p, mNeedsUsername = False }
            m' <- get
            when (readyToAutoJoin m') $
              withSink $ \sink -> sink JoinMultiplayerGame
          []    -> modify $ \m -> m { mNeedsUsername = True }
      Error _ -> withSink $ \sink -> sink (ProfileLoadError "")

  -- This says nothing about whether the player has a username, so never ask
  -- for one here. Try again after a second, then offer a Retry button (see
  -- profileFailed). Supabase's own library also repeats a dropped request.
  ProfileLoadError _ -> do
    modify $ \m -> m { mProfileFailures = mProfileFailures m + 1, mProfileRetrying = False }
    failures <- mProfileFailures <$> get
    if failures < profileTries
      then withSink $ \sink -> do
        threadDelay 1000000
        sink LoadProfileAgain
      else io_ js_accountReady

  LoadProfileAgain -> do
    m <- get
    mapM_ loadProfile (mSession m)

  RetryProfile -> do
    modify $ \m -> m { mProfileRetrying = True }
    m <- get
    mapM_ loadProfile (mSession m)

  ToggleProfileDropdown ->
    modify $ \m -> m { mProfileDropdown = not (mProfileDropdown m), mNavMenuOpen = False }

  ToggleNavMenu ->
    modify $ \m -> m { mNavMenuOpen = not (mNavMenuOpen m), mProfileDropdown = False }

  GotoYourGames -> do
    modify $ \m -> m { mProfileDropdown = False }
    io_ $ pushURI yourGamesURI

  GotoProfile -> do
    modify $ \m -> m { mProfileDropdown = False }
    io_ $ pushURI profileURI

  GotoProfileEdit -> do
    m <- get
    modify $ \x -> x
      { mProfileDropdown  = False
      , mEditUsername      = maybe "" pUsername (mProfile m)
      , mEditDisplayName   = maybe "" (maybe "" id . pDisplayName) (mProfile m)
      }
    io_ $ pushURI profileEditURI

  SetEditUsername s ->
    modify $ \m -> m { mEditUsername = s }

  SetEditDisplayName s ->
    modify $ \m -> m { mEditDisplayName = s }

  SubmitProfileEdit -> do
    m <- get
    case mSession m of
      Just sess -> do
        let uid   = userId (sessionUser sess)
            uData = object
              [ "username"     .= mEditUsername m
              , "display_name" .= mEditDisplayName m
              ]
        updateTable "profiles" uData
          [eq "id" uid]
          (UpdateOptions Nothing)
          ProfileUpdated ProfileUpdateError
      Nothing -> pure ()

  ProfileUpdated _ -> do
    m <- get
    let oldProfile = mProfile m
        pid = maybe "" pId oldProfile
        r  = maybe 1500.0 pRating oldProfile
        rd = maybe 350.0 pRatingRd oldProfile
        gr = maybe 0 pGamesRated oldProfile
    modify $ \x -> x
      { mProfile = Just (Profile pid (mEditUsername m) (Just (mEditDisplayName m)) r rd gr) }
    io_ $ pushURI profileURI

  ProfileUpdateError msg ->
    assign (mAuth . authError) (Just (friendlyProfileError msg))

  -- Multiplayer setup ----------------------------------------------------

  CreateMultiplayerGame -> do
    m <- get
    case mSession m of
      Nothing -> do
        modify $ \x -> x { mDeferredMpAction = Just DeferCreate }
        signInAnonymously defaultSignInAnonymouslyOptions AnonAuthSuccess AnonAuthError
      Just _ -> do
        when (mJoinNameInput m /= "") $ do
          modify $ \x -> x { mGuestName = Just (mJoinNameInput x) }
          rememberGuestName
        io $ do
          invCode <- generateInviteCode
          uuid    <- js_generateUUID
          origin  <- js_getOrigin
          qrUrl   <- js_generateQRDataURL (origin <> "/join/" <> invCode)
          pure (InitMultiplayerGame invCode uuid qrUrl)

  InitMultiplayerGame invCode uuid qrUrl -> do
    m <- get
    let isAnon = case mSession m of
          Just sess -> amProvider (userAppMetadata (sessionUser sess)) == "anonymous"
          Nothing   -> True
        rated = mIsRated m && not isAnon
    modify $ \x -> x
      { mGameInitData = Just (NewMultiplayerGame (mVariant m) (mTimeControl m)
                               (mSidePreference m) invCode uuid qrUrl rated
                               False Nothing Nothing (mInviteExpiry m))
      , mScreen = GameScreen
      }

  JoinMultiplayerGame -> do
    modify $ \x -> x { mPendingRatedJoin = Nothing }
    m <- get
    if not (hasDisplayName m || mJoinNameInput m /= "")
      then pure ()  -- Wait for name input
      else do
        -- For non-anonymous logged-in users without a profile, save the name
        when (mJoinNameInput m /= "") $
          case (mSession m, mProfile m) of
            (Just sess, Nothing)
              | amProvider (userAppMetadata (sessionUser sess)) /= "anonymous" -> do
                  let uid = userId (sessionUser sess)
                  insert "profiles"
                    (object ["id" .= uid, "username" .= mJoinNameInput m])
                    (InsertOptions Nothing Nothing)
                    (\_ -> NoOp) (\_ -> NoOp)
                  modify $ \x -> x
                    { mProfile = Just (Profile uid (mJoinNameInput x) Nothing 1500.0 350.0 0)
                    , mNeedsUsername = False
                    }
            _ -> pure ()
        m' <- get
        case mSession m' of
          Nothing -> do
            modify $ \x -> x { mDeferredMpAction = Just DeferJoin }
            signInAnonymously defaultSignInAnonymouslyOptions AnonAuthSuccess AnonAuthError
          Just _ -> do
            when (mJoinNameInput m' /= "") $ do
              modify $ \x -> x { mGuestName = Just (mJoinNameInput x) }
              rememberGuestName
            let code = mJoinCodeInput m'
            when (code /= "") $
              selectWithFilters "games" "*"
                [eq "invite_code" code, eq "status" ("waiting" :: MisoString)]
                (FetchOptions Nothing Nothing Nothing Nothing)
                GameFoundToJoin GameJoinError

  -- A name is only needed to take a seat. Anyone arriving at a game that is
  -- already under way or over is a viewer, so send them straight there: /play
  -- resumes for a participant and spectates for everyone else. Only a game
  -- still waiting for an opponent falls through to the join flow.
  JoinCodeResolved val ->
    case fromJSON val of
      Success rows -> case (rows :: [GameRow]) of
        (gr:_) | grwStatus gr `elem` ["finished", "active"] -> do
                   modify $ \m -> m { mJoinResolving = False }
                   io_ $ replaceURI $ if grwStatus gr == "finished"
                     then gamePermalinkURI (grwId gr)
                     else playURI (grwId gr)
        _ -> resumeJoinFlow
      Error _ -> resumeJoinFlow

  -- The lookup failed. Fall through to the ordinary join flow rather than
  -- stranding the visitor on a spinner.
  JoinCodeResolveFailed -> resumeJoinFlow

  GameFoundToJoin val ->
    case fromJSON val of
      Success rows -> case (rows :: [GameRow]) of
        (gr:_) -> do
          m <- get
          let isAnon = case mSession m of
                Just sess -> amProvider (userAppMetadata (sessionUser sess)) == "anonymous"
                Nothing   -> True
          if grwIsRated gr && isAnon
            then modify $ \x -> x { mPendingRatedJoin = Just gr }
            else modify $ \x -> x
              { mGameInitData = Just (JoinGame gr)
              , mScreen       = GameScreen
              }
        [] -> do
          m <- get
          let code = mJoinCodeInput m
          if code /= ""
            then selectWithFilters "games" "*"
                   [eq "invite_code" code]
                   (FetchOptions Nothing Nothing Nothing Nothing)
                   InviteCodeLookup (\_ -> ShowToast "No game found with that code.")
            else modify $ \m' -> m' { mToast = Just "No waiting game found with that code." }
      Error _ ->
        modify $ \m -> m { mToast = Just "Failed to look up game." }

  InviteCodeLookup val ->
    case fromJSON val of
      Success rows -> case (rows :: [GameRow]) of
        (gr:_) -> do
          m <- get
          let target
                -- The invite outlived the game. Send the visitor to the
                -- permalink so the link still shows the game it pointed at,
                -- rather than dropping them on the lounge with no explanation.
                | grwStatus gr == "finished"    = gamePermalinkURI (grwId gr)
                | isParticipant (mSession m) gr = playURI (grwId gr)
                | otherwise                     = loungeURI
          io_ $ replaceURI target
        [] -> modify $ \m -> m { mToast = Just "No game found with that code." }
      Error _ -> modify $ \m -> m { mToast = Just "Failed to look up game." }

  GameJoinError msg ->
    modify $ \m -> m { mToast = Just ("Join error: " <> msg) }

  ResumeGameLoaded val ->
    case fromJSON val of
      Success rows -> case (rows :: [GameRow]) of
        (gr:_) -> do
          m <- get
          if mSessionChecked m && grwStatus gr == "finished" && not (isParticipant (mSession m) gr)
            then io_ $ replaceURI (gamePermalinkURI (grwId gr))
            else modify $ \x -> x
              { mGameInitData = Just (ResumeGame gr)
              -- Wait for session check before mounting so the game component
              -- sees the restored session and correctly identifies the player.
              , mScreen = if mSessionChecked m then GameScreen else mScreen x
              }
        [] -> modify $ \m -> m { mToast = Just "Game not found." }
      Error _ -> modify $ \m -> m { mToast = Just "Failed to load game." }

  ResumeGameLoadError msg ->
    modify $ \m -> m { mToast = Just ("Load error: " <> msg) }

  SetJoinCodeInput s ->
    modify $ \m -> m { mJoinCodeInput = s }

  SetJoinNameInput s ->
    modify $ \m -> m { mJoinNameInput = s }

  SetSidePreference s ->
    modify $ \m -> m { mSidePreference = s }

  SetTimeControl tc ->
    modify $ \m -> m { mTimeControl = tc }

  SetRated b ->
    modify $ \m -> m { mIsRated = b }

  SetInviteExpiry e ->
    modify $ \m -> m { mInviteExpiry = e }

  JoinRatedWithSignIn -> do
    modify $ \x -> x { mDeferredMpAction = Just DeferJoin }
    io_ $ pushURI signInURI

  JoinRatedAsGuest -> do
    m <- get
    case mPendingRatedJoin m of
      Just gr -> modify $ \x -> x
        { mPendingRatedJoin = Nothing
        , mGameInitData     = Just (JoinGame gr)
        , mScreen           = GameScreen
        }
      Nothing -> pure ()

  -- Matchmaking ----------------------------------------------------------

  FindMatch -> do
    m <- get
    case mSession m of
      Nothing -> do
        modify $ \x -> x { mDeferredMpAction = Just DeferFindMatch }
        signInAnonymously defaultSignInAnonymouslyOptions AnonAuthSuccess AnonAuthError
      Just _ -> do
        when (mJoinNameInput m /= "") $ do
          modify $ \x -> x { mGuestName = Just (mJoinNameInput x) }
          rememberGuestName
        let isAnon = case mSession m of
              Just sess -> amProvider (userAppMetadata (sessionUser sess)) == "anonymous"
            rated = mIsRated m && not isAnon
            creatorR  = if rated then Just (maybe 1500.0 pRating (mProfile m)) else Nothing
            creatorRd' = if rated then Just (maybe 350.0 pRatingRd (mProfile m)) else Nothing
        io $ do
          invCode <- generateInviteCode
          uuid    <- js_generateUUID
          origin  <- js_getOrigin
          qrUrl   <- js_generateQRDataURL (origin <> "/join/" <> invCode)
          pure (InitMatchmakingGame invCode uuid qrUrl rated creatorR creatorRd')

  InitMatchmakingGame invCode uuid qrUrl rated creatorR creatorRd' -> do
    m <- get
    let sidePref = mSidePreference m
        resolvedPref = if sidePref == "either"
          then case filter (/= '-') (fromMisoString uuid :: String) of
                 (c:_) -> if c < '8' then "attacker" else "defender"
                 []    -> "attacker"
          else sidePref
    modify $ \x -> x
      { mGameInitData = Just (NewMultiplayerGame (mVariant m) (mTimeControl m)
                               resolvedPref invCode uuid qrUrl rated
                               True creatorR creatorRd' Expiry10Min)
      , mScreen = GameScreen
      }

  -- Match interest (passive side) ----------------------------------------

  ToggleMatchInterest -> do
    m <- get
    if mMatchInterested m
      then do
        -- Turn OFF: unsubscribe and clear state
        case mMatchInterestChannel m of
          Just ch -> io_ $ removeChannel ch
          Nothing -> pure ()
        modify $ \x -> x
          { mMatchInterested      = False
          , mMatchInterestChannel = Nothing
          , mMatchToast           = Nothing
          , mMatchModal           = Nothing
          }
        io_ $ js_setLocalStorage "taflhouse_ready" "false"
      else do
        -- Check if user has seen explanation before
        withSink $ \sink -> do
          seen <- js_getLocalStorage "taflhouse_ready_seen"
          if seen /= "true"
            then sink ShowReadyPopover       -- step 0: explanation
            else sink ConfirmReadyPopover    -- step 1: filters

  ShowReadyPopover ->
    modify $ \x -> x { mMatchReadyStep = Just 0 }

  DismissReadyPopover ->
    modify $ \x -> x { mMatchReadyStep = Nothing }

  ConfirmReadyPopover -> do
    -- Transition from explanation to filters step
    io_ $ js_setLocalStorage "taflhouse_ready_seen" "true"
    modify $ \x -> x { mMatchReadyStep = Just 1 }

  ConfirmMatchFilters -> do
    m <- get
    modify $ \x -> x { mMatchReadyStep = Nothing }
    -- Persist filter preferences
    io_ $ do
      js_setLocalStorage "taflhouse_match_any" (if mMatchAny m then "true" else "false")
      js_setLocalStorage "taflhouse_match_rated" (mMatchWantRated m)
      js_setLocalStorage "taflhouse_match_timed" (mMatchWantTimed m)
      js_setLocalStorage "taflhouse_match_side" (mMatchWantSide m)
    activateMatchInterest

  SetMatchAny v -> modify $ \x -> x { mMatchAny = v }
  SetMatchWantRated v -> modify $ \x -> x { mMatchWantRated = v }
  SetMatchWantTimed v -> modify $ \x -> x { mMatchWantTimed = v }
  SetMatchWantSide v -> modify $ \x -> x { mMatchWantSide = v }

  MatchInterestSubscribed ch -> do
    modify $ \x -> x { mMatchInterestChannel = Just ch }

  MatchInterestError _ -> pure ()

  MatchInterestChange val -> do
    m <- get
    when (mMatchInterested m) $
      case parseRealtimePayload val of
        Nothing -> pure ()
        Just gr ->
          when (matchesPrefs m gr) $
            modify $ \x -> x { mMatchToast = Just gr }

  MatchInterestInitialLoad val -> do
    m <- get
    when (mMatchInterested m) $
      case fromJSON val of
        Success rows ->
          case bestMatch m (filter (matchesPrefs m) (rows :: [GameRow])) of
            Just best -> modify $ \x -> x { mMatchToast = Just best }
            Nothing   -> pure ()
        Error _ -> pure ()

  MatchInterestInitialError _ -> pure ()

  ViewMatchDetails gr -> do
    modify $ \x -> x { mMatchModal = Just gr, mMatchToast = Nothing }
    -- Notify creator that someone is viewing
    updateTable "games"
      (object ["interest_status" .= ("viewing" :: MisoString)])
      [eq "id" (grwId gr)]
      (UpdateOptions Nothing)
      DeclineMatchUpdated DeclineMatchError

  AcceptMatch gr -> do
    m <- get
    -- Turn off interest toggle and unsubscribe
    case mMatchInterestChannel m of
      Just ch -> io_ $ removeChannel ch
      Nothing -> pure ()
    modify $ \x -> x
      { mMatchInterested      = False
      , mMatchInterestChannel = Nothing
      , mMatchToast           = Nothing
      , mMatchModal           = Nothing
      , mGameInitData         = Just (JoinGame gr)
      , mScreen               = GameScreen
      }

  DeclineMatch gameId -> do
    modify $ \x -> x { mMatchModal = Nothing }
    updateTable "games"
      (object ["interest_status" .= ("declined" :: MisoString)])
      [eq "id" gameId]
      (UpdateOptions Nothing)
      DeclineMatchUpdated DeclineMatchError

  DeclineMatchUpdated _ -> pure ()

  DeclineMatchError _ -> pure ()

  DismissMatchToast ->
    modify $ \x -> x { mMatchToast = Nothing }

  -- Rankings / Player detail -----------------------------------------------

  RankingsLoaded val ->
    case fromJSON val of
      Success profiles -> modify $ \x -> x { mRankings = profiles, mRankingsLoading = False }
      Error _          -> modify $ \x -> x { mRankings = [], mRankingsLoading = False }

  RankingsLoadError _ ->
    modify $ \x -> x { mRankings = [], mRankingsLoading = False }

  GotoPlayer uname ->
    io_ $ pushURI (playerURI uname)

  PlayerProfileLoaded val ->
    case fromJSON val of
      Success profiles -> case (profiles :: [Profile]) of
        (p:_) -> do
          modify $ \x -> x { mPlayerDetail = Just p }
          let pid = pId p
          -- Load games where this player was attacker
          selectWithFilters "games" "*"
            [eq "attacker_id" pid, eq "is_rated" True, neq "result_desc" ("in_progress" :: MisoString)]
            (FetchOptions Nothing Nothing (Just ("created_at", False)) Nothing)
            PlayerGamesLoaded PlayerGamesLoadError
          -- Load games where this player was defender
          selectWithFilters "games" "*"
            [eq "defender_id" pid, eq "is_rated" True, neq "result_desc" ("in_progress" :: MisoString)]
            (FetchOptions Nothing Nothing (Just ("created_at", False)) Nothing)
            PlayerGamesLoaded PlayerGamesLoadError
        [] -> modify $ \x -> x { mPlayerGamesLoading = False }
      Error _ -> modify $ \x -> x { mPlayerGamesLoading = False }

  PlayerProfileLoadError _ ->
    modify $ \x -> x { mPlayerGamesLoading = False }

  PlayerGamesLoaded val ->
    case fromJSON val of
      Success games -> modify $ \x -> x
        { mPlayerGames = dedup (mPlayerGames x ++ (games :: [GameRow]))
        , mPlayerGamesLoading = False
        }
      Error _ -> modify $ \x -> x { mPlayerGamesLoading = False }

  PlayerGamesLoadError _ ->
    modify $ \x -> x { mPlayerGamesLoading = False }

  -- Lounge ---------------------------------------------------------------

  LoungeOpenLoaded val ->
    case fromJSON val of
      Success games -> modify $ \x -> x { mLoungeOpen = games, mLoungeLoading = False }
      Error _       -> modify $ \x -> x { mLoungeOpen = [], mLoungeLoading = False }

  LoungeLiveLoaded val ->
    case fromJSON val of
      Success games ->
        withSink $ \sink -> do
          recent <- filterRecentGames games
          sink (LoungeLiveFiltered recent)
      Error _       -> modify $ \x -> x { mLoungeLive = [], mLoungeLoading = False }

  LoungeLiveFiltered games ->
    modify $ \x -> x { mLoungeLive = games, mLoungeLoading = False }

  LoungeLoadError _ ->
    modify $ \x -> x { mLoungeLoading = False }

  LoungeRealtimeChange _ -> do
    m <- get
    when (mScreen m == HomeScreen) $
      loadLoungeGames

  LoungeRealtimeSubscribed ch ->
    io_ $ writeIORef loungeChannelRef (Just ch)

  LoungeRealtimeError _ -> pure ()

  SetLoungeFilter mFilter ->
    modify $ \x -> x { mLoungeFilter = mFilter }

  JoinFromLounge code ->
    io_ $ pushURI (joinURI code)

  -- Home -----------------------------------------------------------------

  SetHomeCodeInput s ->
    modify $ \x -> x { mHomeCodeInput = s }

  -- An empty code falls through to the bare join screen, which asks for one.
  SubmitHomeCode -> do
    m <- get
    let code = map toLower (filter (not . isSpace) (fromMisoString (mHomeCodeInput m) :: String))
    modify $ \x -> x { mHomeCodeInput = "" }
    io_ $ pushURI (if null code then joinBareURI else joinURI (ms code))

  -- "Play" on a board or tip page: preselect the board, then open setup.
  PlayVariant v -> do
    modify $ \x -> x { mVariant = v }
    io_ $ pushURI configURI

  -- Replay ---------------------------------------------------------------

  GotoReplay gid ->
    io_ $ pushURI (emptyURI { uriPath = "games/" <> gid })

  GotoPlay gid ->
    io_ $ pushURI (playURI gid)

  -- View mode (replay only; game component manages its own) --------------

  ToggleZenMode -> do
    m <- get
    let entering = mViewMode m == NormalView
    modify $ \x -> x { mViewMode = if entering then ZenView else NormalView
                      , mZenHint  = entering }
    -- Hiding the app's own chrome does nothing about the browser's, which is
    -- what leaves a URL bar over zen mode on a phone. Ask for real fullscreen
    -- too; a no-op where the API is missing.
    io_ $ if entering then js_enterFullscreen else js_exitFullscreen
    when entering $
      withSink $ \sink -> do
        threadDelay 4000000
        sink DismissZenHint

  DismissZenHint ->
    modify $ \m -> m { mZenHint = False }

  DocumentDblClick -> do
    m <- get
    when (mScreen m == ReplayScreen) $
      updateModel loungeChannelRef ToggleZenMode

  ToggleFullscreen ->
    modify $ \m -> m { mIsFullscreen = not (mIsFullscreen m) }

  Undo -> pure ()  -- game component handles undo internally

  -- Tournaments -----------------------------------------------------------

  GotoTournaments -> do
    modify $ \m -> m { mNavMenuOpen = False }
    io_ $ pushURI tournamentsURI

  TournamentsLoaded val ->
    case fromJSON val of
      Success ts -> modify $ \x -> x { mTournaments = ts, mTournamentsLoading = False }
      Error _    -> modify $ \x -> x { mTournaments = [], mTournamentsLoading = False }

  TournamentsLoadError _ ->
    modify $ \x -> x { mTournamentsLoading = False }

  GotoTournament tid ->
    io_ $ pushURI (tournamentURI tid)

  TournamentLoaded val ->
    case fromJSON val of
      Success ts -> case (ts :: [TournamentRow]) of
        (t:_) -> modify $ \x -> x { mTournament = Just t, mTournamentLoading = False
                                   , mTournamentRound = trCurrentRound t }
        []    -> modify $ \x -> x { mTournamentLoading = False }
      Error _ -> modify $ \x -> x { mTournamentLoading = False }

  TournamentPlayersLoaded val ->
    case fromJSON val of
      Success ps -> modify $ \x -> x { mTournamentPlayers = ps }
      Error _    -> pure ()

  TournamentPairingsLoaded val ->
    case fromJSON val of
      Success ps -> modify $ \x -> x { mTournamentPairings = ps }
      Error _    -> pure ()

  TournamentLoadError _ ->
    modify $ \x -> x { mTournamentLoading = False }

  TournamentRealtimeChange val -> do
    m <- get
    when (mScreen m == TournamentScreen) $
      case mTournament m of
        Just t -> do
          selectWithFilters "tournaments" "*"
            [eq "id" (trId t)]
            (FetchOptions Nothing Nothing Nothing Nothing)
            TournamentLoaded TournamentLoadError
          selectWithFilters "tournament_players" "*"
            [eq "tournament_id" (trId t)]
            (FetchOptions Nothing Nothing (Just ("score", False)) Nothing)
            TournamentPlayersLoaded TournamentLoadError
          selectWithFilters "tournament_pairings" "*"
            [eq "tournament_id" (trId t)]
            (FetchOptions Nothing Nothing (Just ("round_number", True)) Nothing)
            TournamentPairingsLoaded TournamentLoadError
        Nothing -> pure ()

  TournamentRealtimeSubscribed _ -> pure ()

  TournamentRealtimeError _ -> pure ()

  SetTournamentRound r ->
    modify $ \x -> x { mTournamentRound = r }

  GotoCreateTournament ->
    io_ $ pushURI createTournamentURI

  SetTFormName s       -> modify $ \x -> x { mTFormName = s }
  SetTFormDescription s -> modify $ \x -> x { mTFormDescription = s }
  SetTFormFormat s     -> modify $ \x -> x { mTFormFormat = s }
  SetTFormVariant v    -> modify $ \x -> x { mTFormVariant = v }
  SetTFormTimeControl tc -> modify $ \x -> x { mTFormTimeControl = tc }
  SetTFormIsRated b    -> modify $ \x -> x { mTFormIsRated = b }
  SetTFormMaxPlayers s -> modify $ \x -> x { mTFormMaxPlayers = s }
  SetTFormIsPrivate b  -> modify $ \x -> x { mTFormIsPrivate = b }
  SetTFormRoundInterval n -> modify $ \x -> x { mTFormRoundInterval = n }
  SetTFormForfeitTimeout n -> modify $ \x -> x { mTFormForfeitTimeout = n }

  CreateTournament -> do
    m <- get
    case mSession m of
      Nothing -> pure ()
      Just _ ->
        if mTFormIsPrivate m
          then io $ do
            tid <- js_generateUUID
            code <- generateInviteCode
            pure (TournamentCreated (object ["tid" .= tid, "invite_code" .= code]))
          else io $ do
            tid <- js_generateUUID
            pure (TournamentCreated (object ["tid" .= tid]))

  TournamentCreated val -> do
    m <- get
    case mSession m of
      Nothing -> pure ()
      Just sess -> do
        let tid = case parseMaybe (withObject "tc" (.: "tid")) val of
              Just t  -> (t :: MisoString)
              Nothing -> ""
            mCode = parseMaybe (withObject "tc" (.: "invite_code")) val :: Maybe MisoString
            uid = userId (sessionUser sess)
            name = maybe "" pUsername (mProfile m)
            varSlug = ms (variantSlug (mTFormVariant m))
            maxP = case reads (fromMisoString (mTFormMaxPlayers m) :: String) of
                     ((n, _):_) -> Just (n :: Int)
                     _          -> Nothing
            (tcType, tcPlayerMs, tcMoveSec) = case mTFormTimeControl m of
              NoTimeControl     -> (Nothing, Nothing, Nothing)
              BlitzControl ms'  -> (Just ("blitz" :: MisoString), Just ms', Nothing)
              DailyControl sec  -> (Just ("daily" :: MisoString), Nothing, Just sec)
            tData = object $
              [ "id"              .= tid
              , "organizer_id"    .= uid
              , "organizer_name"  .= name
              , "name"            .= mTFormName m
              , "format"          .= mTFormFormat m
              , "variant"         .= varSlug
              , "is_rated"        .= mTFormIsRated m
              , "is_private"      .= mTFormIsPrivate m
              , "round_interval_minutes" .= mTFormRoundInterval m
              , "forfeit_timeout_minutes" .= mTFormForfeitTimeout m
              ]
              ++ maybe [] (\d -> ["description" .= d]) (if mTFormDescription m == "" then Nothing else Just (mTFormDescription m))
              ++ maybe [] (\tc -> ["time_control" .= tc]) tcType
              ++ maybe [] (\ms' -> ["time_per_player_ms" .= ms']) tcPlayerMs
              ++ maybe [] (\s -> ["time_per_move_seconds" .= s]) tcMoveSec
              ++ maybe [] (\n -> ["max_players" .= n]) maxP
              ++ maybe [] (\c -> ["invite_code" .= c]) mCode
        insert "tournaments" tData (InsertOptions Nothing Nothing)
          (\_ -> GotoTournament tid) TournamentCreateError

  TournamentCreateError msg ->
    modify $ \x -> x { mToast = Just ("Error creating tournament: " <> msg) }

  -- Joining is validated server-side (open, not full, invite code, username).
  JoinTournament tid -> do
    m <- get
    case (mSession m, mProfile m) of
      (Just _, Just _) -> withSink $ \sink -> do
        let code = mTournament m >>= trInviteCode
        okCb  <- successCallback sink (\_ -> TournamentJoined (object [])) TournamentJoined
        errCb <- errorCallback sink TournamentJoinError
        js_runSupabaseRpc "join_tournament"
          (object ["p_tournament_id" .= tid, "p_invite_code" .= code]) okCb errCb
      _ -> modify $ \x -> x { mToast = Just "Please sign in and create a profile first." }

  LeaveTournament tid -> tournamentRpc "leave_tournament" tid

  CancelTournament tid -> tournamentRpc "cancel_tournament" tid

  ConfirmTournamentAction act ->
    modify $ \x -> x { mTournamentConfirm = act }

  TournamentActionDone _ -> do
    modify $ \x -> x { mTournamentConfirm = Nothing }
    m <- get
    forM_ (mTournament m) $ \t -> reloadTournament (trId t)

  TournamentActionError msg ->
    modify $ \x -> x { mTournamentConfirm = Nothing, mToast = Just msg }

  TournamentJoined _ -> do
    m <- get
    case mTournament m of
      Just t -> do
        selectWithFilters "tournament_players" "*"
          [eq "tournament_id" (trId t)]
          (FetchOptions Nothing Nothing (Just ("score", False)) Nothing)
          TournamentPlayersLoaded TournamentLoadError
      Nothing -> pure ()

  TournamentJoinError msg ->
    modify $ \x -> x { mToast = Just msg }

  StartTournament tid -> do
    withSink $ \sink -> do
      okCb  <- successCallback sink (\_ -> TournamentStarted (object [])) (\v -> TournamentStarted v)
      errCb <- errorCallback sink (\msg -> TournamentStartError msg)
      js_invokeEdgeFunction "tournament-advance"
        (object ["tournament_id" .= tid, "action" .= ("start" :: MisoString)])
        okCb errCb

  TournamentStarted _ -> do
    m <- get
    case mTournament m of
      Just t -> do
        selectWithFilters "tournaments" "*"
          [eq "id" (trId t)]
          (FetchOptions Nothing Nothing Nothing Nothing)
          TournamentLoaded TournamentLoadError
        selectWithFilters "tournament_pairings" "*"
          [eq "tournament_id" (trId t)]
          (FetchOptions Nothing Nothing (Just ("round_number", True)) Nothing)
          TournamentPairingsLoaded TournamentLoadError
      Nothing -> pure ()

  CopyTournamentLink path -> do
    io_ $ do
      origin <- js_getOrigin
      js_copyToClipboard (origin <> "/" <> path)
    withSink $ \sink -> sink (ShowToast "Invite link copied!")

  TournamentStartError msg ->
    modify $ \x -> x { mToast = Just ("Error starting tournament: " <> msg) }

  SetTournamentCodeInput s ->
    modify $ \x -> x { mTournamentCodeInput = s }

  LookupTournamentByCode -> do
    m <- get
    let code = mTournamentCodeInput m
    when (code /= "") $
      io_ $ pushURI (tournamentCodeURI code)

  -- Private tournaments aren't readable by non-members until they join, so the
  -- invite-code route loads the row via RPC, then players/pairings by id.
  TournamentByCodeLoaded val ->
    case fromJSON val of
      Success ts -> case (ts :: [TournamentRow]) of
        (t:_) -> do
          modify $ \x -> x { mTournament = Just t, mTournamentLoading = False
                           , mTournamentRound = trCurrentRound t }
          selectWithFilters "tournament_players" "*"
            [eq "tournament_id" (trId t)]
            (FetchOptions Nothing Nothing (Just ("score", False)) Nothing)
            TournamentPlayersLoaded TournamentLoadError
          selectWithFilters "tournament_pairings" "*"
            [eq "tournament_id" (trId t)]
            (FetchOptions Nothing Nothing (Just ("round_number", True)) Nothing)
            TournamentPairingsLoaded TournamentLoadError
        [] -> modify $ \x -> x { mTournamentLoading = False
                               , mToast = Just "No tournament found with that code." }
      Error _ -> modify $ \x -> x { mTournamentLoading = False
                                  , mToast = Just "Failed to look up tournament." }

  -- Push notifications (app-level) ----------------------------------------

  InitPushStatus permState brave firefox safari edge macOS ->
    modify $ \m -> m { mPushStatus = permState, mIsBrave = brave, mIsFirefox = firefox, mIsSafari = safari, mIsEdge = edge, mIsMacOS = macOS }

  ShowPushBraveHelp ->
    modify $ \m -> m { mPushBraveHelp = True }

  BackFromPushBraveHelp ->
    modify $ \m -> m { mPushBraveHelp = False }

  TogglePushPopover ->
    modify $ \m -> m { mPushPopover = not (mPushPopover m) }

  DismissPushPopover ->
    modify $ \m -> m { mPushPopover = False, mPushBraveHelp = False }

  EnablePushNotifications -> do
    modify $ \m -> m { mPushPopover = False }
    withSink $ \sink -> do
      permOk  <- Function <$> asyncCallback1 (\_ -> sink (PushPermissionResult "granted"))
      permErr <- Function <$> asyncCallback1 (\errVal -> do
        errStr <- fromJSValUnchecked errVal
        sink (PushPermissionResult errStr))
      js_requestNotificationPermission permOk permErr

  PushPermissionResult result
    | result == "granted" -> do
        modify $ \m -> m { mPushStatus = "granted" }
        -- Now subscribe and save the push subscription
        withSink $ \sink -> do
          subOk  <- Function <$> asyncCallback1 (\subVal -> do
            subStr <- fromJSValUnchecked subVal
            sink (PushSubscriptionReady subStr))
          subErr <- Function <$> asyncCallback1 (\errVal -> do
            errStr <- fromJSValUnchecked errVal
            sink (PushSubscriptionError errStr))
          js_subscribeToPush subOk subErr
    | result == "denied" -> do
        modify $ \m -> m { mPushStatus = "denied" }
        updateModel loungeChannelRef (ShowToast "Notifications blocked by browser")
    | otherwise ->
        modify $ \m -> m { mPushStatus = "denied" }

  PushSubscriptionReady subJson -> do
    m <- get
    case mSession m of
      Just sess -> do
        let uid = userId (sessionUser sess)
        withSink $ \sink -> do
          saveOk  <- Function <$> asyncCallback (sink PushSubscriptionSaved)
          saveErr <- Function <$> asyncCallback1 (\errVal -> do
            errStr <- fromJSValUnchecked errVal
            sink (PushSubscriptionError errStr))
          js_savePushSubscription subJson uid saveOk saveErr
      Nothing -> pure ()

  PushSubscriptionSaved ->
    updateModel loungeChannelRef (ShowToast "Notifications enabled")

  PushSubscriptionError errMsg
    | errMsg == "brave_push_blocked" ->
        modify $ \m -> m { mPushPopover = True, mPushBraveHelp = True }
    | otherwise -> pure ()

  -- Game component mailbox -----------------------------------------------

  GameMailbox val ->
    case parseMaybe (withObject "Mailbox" (\o -> o .: "type")) val of
      Just ("toast" :: MisoString) ->
        case parseMaybe (withObject "Mailbox" (\o -> o .: "msg")) val of
          Just msg -> updateModel loungeChannelRef (ShowToast msg)
          Nothing  -> pure ()
      -- A spectator named themselves to chat and the game component signed
      -- them in anonymously. Adopt the name and re-read the session so the
      -- rest of the app sees the identity that was just created.
      Just "guest_identity" -> do
        case parseMaybe (withObject "Mailbox" (\o -> o .: "name")) val of
          Just name -> do
            modify $ \m -> m { mGuestName = Just name }
            rememberGuestName
          Nothing   -> pure ()
        updateModel loungeChannelRef CheckSession
      Just "game_finished" -> loadPastGames
      Just "rating_updated" -> do
        m <- get
        case mSession m of
          Just sess -> loadProfile sess
          Nothing   -> pure ()
      Just "rated_downgraded" ->
        updateModel loungeChannelRef (ShowToast "Your opponent joined as a guest. The game is now casual.")
      Just "game_unmounted" -> do
        let closed = parseMaybe (withObject "Mailbox" (\o -> o .: "id")) val :: Maybe MisoString
        -- Zen is per-component, so clear the root's copy on the way out or the
        -- next game screen mounts with the navbar already hidden.
        modify $ \m -> m
          { mViewMode = NormalView
          -- A rematch has loaded by the time the game before it closes. Keep it.
          , mGameInitData = case mGameInitData m of
              Just next | Just gid <- closed, gameInitUuid next /= gid -> Just next
              _ -> Nothing
          }
      Just "toggle_zen" -> updateModel loungeChannelRef ToggleZenMode
      Just "toggle_fullscreen" -> updateModel loungeChannelRef ToggleFullscreen
      Just "replay_unmounted" ->
        modify $ \m -> m { mReplayGameId = Nothing }
      _ -> pure ()

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

guestNameKey :: MisoString
guestNameKey = "taflhouse_guest_name"

-- | Keep a guest's name in the browser, to greet them with on the next visit.
rememberGuestName :: Effect ROOT () Model Action
rememberGuestName = do
  m <- get
  case mGuestName m of
    Just name -> io_ $ js_setLocalStorage guestNameKey name
    Nothing   -> pure ()

-- | Is the user a participant (attacker or defender) in this game?
isParticipant :: Maybe Session -> GameRow -> Bool
isParticipant Nothing _ = False
isParticipant (Just sess) gr =
  let uid = userId (sessionUser sess)
  in grwAttackerId gr == Just uid || grwDefenderId gr == Just uid

-- | A Supabase request that the library has no function for.
authRequest :: MisoString -> Value -> (Value -> Action) -> Effect ROOT () Model Action
authRequest name details done = withSink $ \sink -> do
  ok     <- successCallback sink AuthError done
  failed <- errorCallback sink AuthError
  arg    <- toJSVal details
  runSupabase "auth" name [arg] ok failed

-- | Messages on the sign-in and sign-up pages belong to the visit they came up in.
clearAuthNotes :: Effect ROOT () Model Action
clearAuthNotes = do
  assign (mAuth . authMessage) Nothing
  assign (mAuth . authError) Nothing
  modify $ \m -> m { mLinkExpired = False }

-- | Load past games (Supabase if authenticated, localStorage if guest).
loadPastGames :: Effect ROOT () Model Action
loadPastGames = do
  m <- get
  case mSession m of
    Nothing ->
      withSink $ \sink -> do
        okCb  <- successCallback sink
          (\_ -> LocalGamesLoaded [])
          LocalGamesLoaded
        errCb <- errorCallback sink
          (\_ -> LocalGamesLoaded [])
        js_loadLocalGames okCb errCb
    -- Every game is publicly readable, so ask for this user's by column. The
    -- filters can't express OR; gamesAnswered merges the results.
    Just sess -> do
      let uid = userId (sessionUser sess)
          columns = ["user_id", "attacker_id", "defender_id"]
          load = beginLoad (length columns) (mGamesLoad m)
          run = loadRun load
      modify $ \x -> x { mGamesLoading = True, mGamesLoad = load }
      forM_ columns $ \column ->
        selectWithFilters "games" "*"
          [eq column uid, neq "status" ("cancelled" :: MisoString)]
          (FetchOptions Nothing Nothing (Just ("played_at", False)) Nothing)
          (GamesLoaded run) (\_ -> GamesLoadError run)

-- | Take in one query's answer, or its failure (see 'answerLoad').
gamesAnswered :: Int -> Maybe [GameRecord] -> Effect ROOT () Model Action
gamesAnswered run answer = do
  m <- get
  case answerLoad grId grPlayedAt run answer (mPastGames m) (mGamesLoad m) of
    Ignored -> pure ()
    Waiting load -> modify $ \x -> x { mGamesLoad = load }
    Loaded load complete games -> modify $ \x -> x
      { mGamesLoad    = load
      , mGamesLoading = False
      , mPastGames    = games
      , mToast        = if complete then mToast x
                        else Just "Some of your games didn't load. Reload the page to try again."
      }

-- | Migrate local games to Supabase on auth success.
migrateLocalGames :: Session -> Effect ROOT () Model Action
migrateLocalGames sess =
  withSink $ \sink -> do
    okCb  <- successCallback sink
      (\_ -> NoOp)
      (\games -> if null (games :: [GameRecord]) then NoOp
                 else DoMigrateGames (userId (sessionUser sess)) games)
    errCb <- errorCallback sink
      (\_ -> NoOp)
    js_loadLocalGames okCb errCb

-- | Load the user's profile from Supabase.
loadProfile :: Session -> Effect ROOT () Model Action
loadProfile sess = do
  let uid = userId (sessionUser sess)
  selectWithFilters "profiles" "*"
    [eq "id" uid]
    (FetchOptions Nothing Nothing Nothing Nothing)
    ProfileLoaded ProfileLoadError

-- | Does the user already have a display name (profile username or guest name)?
-- | Auto-join fires from the route change, session restore and profile load.
-- None of them may run while the invite code is still being resolved, or the
-- name prompt appears before we know whether the game is even joinable.
readyToAutoJoin :: Model -> Bool
readyToAutoJoin m = mScreen m == JoinScreen
                 && mJoinCodeInput m /= ""
                 && not (mJoinResolving m)

-- | Clear the preflight and continue into the ordinary join flow.
resumeJoinFlow :: Effect ROOT () Model Action
resumeJoinFlow = do
  modify $ \x -> x { mJoinResolving = False }
  m <- get
  when (hasDisplayName m) $
    withSink $ \sink -> sink JoinMultiplayerGame

hasDisplayName :: Model -> Bool
hasDisplayName m = case mProfile m of
  Just p | pUsername p /= "" -> True
  _ -> mGuestName m /= Nothing

-- | Load all open and live games for the lounge (filtering is done client-side).
loadLoungeGames :: Effect ROOT () Model Action
loadLoungeGames = do
  selectWithFilters "games" "*"
    [eq "status" ("waiting" :: MisoString)]
    (FetchOptions Nothing Nothing Nothing Nothing)
    LoungeOpenLoaded LoungeLoadError
  selectWithFilters "games" "*"
    [eq "status" ("active" :: MisoString), eq "result_desc" ("in_progress" :: MisoString)]
    (FetchOptions Nothing Nothing Nothing Nothing)
    LoungeLiveLoaded LoungeLoadError

-- | Filter active games to only those with activity in the last 30 minutes.
filterRecentGames :: [GameRow] -> IO [GameRow]
filterRecentGames = filterM isRecent
  where
    thirtyMinMs = 30 * 60 * 1000 :: Int
    windowMs moves
      | moves < 10 = (moves + 1) * 60 * 1000
      | otherwise  = thirtyMinMs
    isRecent gr = case grwLastMoveAt gr of
      Just ts -> do
        elapsed <- js_elapsedMs ts
        pure (elapsed < windowMs (grwTotalMoves gr))
      Nothing -> pure False

-- | Check if a Route is the HomeRoute.
isHomeRoute :: Route -> Bool
isHomeRoute HomeRoute = True
isHomeRoute _         = False

-- | Parse a GameRow from a Supabase Realtime payload (extracts @new@ field).
parseRealtimePayload :: Value -> Maybe GameRow
parseRealtimePayload val =
  parseMaybe (\v -> withObject "RealtimePayload" (\o -> o .: "new" >>= parseJSON) v) val

-- | Does a matchmaking GameRow pass the user's preference filters?
matchesPrefs :: Model -> GameRow -> Bool
matchesPrefs m gr =
  grwStatus gr == "waiting"
  && grwIsMatchmaking gr
  -- Don't show own games
  && not (isOwnGame m gr)
  -- Variant must match the selected variant
  && grwVariant gr == ms (variantSlug (mVariant m))
  -- Preference filters (Any overrides all)
  && (mMatchAny m || passesFilters)
  where
    passesFilters =
      ratedOk && timedOk && sideOk

    ratedOk = case mMatchWantRated m of
      "rated"  -> grwIsRated gr
      "casual" -> not (grwIsRated gr)
      _        -> True  -- "either"

    timedOk = case mMatchWantTimed m of
      "timed"   -> grwTimeControl gr /= Nothing
      "untimed" -> grwTimeControl gr == Nothing
      _         -> True  -- "either"

    sideOk = case mMatchWantSide m of
      "attacker" -> grwAttackerId gr == Nothing   -- attacker slot open
      "defender" -> grwDefenderId gr == Nothing   -- defender slot open
      _          -> True  -- "either"

    isOwnGame mdl gr' = case mSession mdl of
      Just sess -> let uid = userId (sessionUser sess)
                   in grwAttackerId gr' == Just uid || grwDefenderId gr' == Just uid
      Nothing   -> False

-- | Pick the best match from a list of eligible games:
-- closest in rating (tiebreak: longest-waiting game first).
bestMatch :: Model -> [GameRow] -> Maybe GameRow
bestMatch _ []  = Nothing
bestMatch m grs =
  let myRating = maybe 1500.0 pRating (mProfile m)
      ratingDiff gr = case grwCreatorRating gr of
        Just r  -> abs (myRating - r)
        Nothing -> 0  -- unrated/casual games have no gap
      -- Sort by rating proximity, then by ID (earlier ID = longer waiting)
      sorted = sortOn (\gr -> (ratingDiff gr, grwId gr)) grs
  in case sorted of
       (best:_) -> Just best
       []       -> Nothing

-- | Load ranked players for the leaderboard.
loadRankings :: Effect ROOT () Model Action
loadRankings =
  selectWithFilters "profiles" "*"
    [gt "games_rated" (0 :: Int)]
    (FetchOptions Nothing Nothing (Just ("rating", False)) (Just ladderSize))
    RankingsLoaded RankingsLoadError

-- | Deduplicate game rows by ID.
dedup :: [GameRow] -> [GameRow]
dedup = go []
  where
    go _    []     = []
    go seen (g:gs)
      | grwId g `elem` seen = go seen gs
      | otherwise           = g : go (grwId g : seen) gs

-- | Load public tournaments for the tournament list.
loadTournaments :: Effect ROOT () Model Action
loadTournaments =
  selectWithFilters "tournaments" "*"
    [neq "status" ("cancelled" :: MisoString), eq "is_private" False]
    (FetchOptions Nothing Nothing (Just ("created_at", False)) (Just 50))
    TournamentsLoaded TournamentsLoadError

-- | Activate the match interest toggle: ensure auth, subscribe, and query.
activateMatchInterest :: Effect ROOT () Model Action
activateMatchInterest = do
  m <- get
  case mSession m of
    Nothing -> do
      modify $ \x -> x { mDeferredMpAction = Just DeferToggleInterest }
      signInAnonymously defaultSignInAnonymouslyOptions AnonAuthSuccess AnonAuthError
    Just _ -> do
      modify $ \x -> x { mMatchInterested = True }
      io_ $ js_setLocalStorage "taflhouse_ready" "true"
      subscribeToTable "matchinterest" "games" "is_matchmaking=eq.true"
        MatchInterestChange MatchInterestSubscribed MatchInterestError
      selectWithFilters "games" "*"
        [ eq "status" ("waiting" :: MisoString)
        , eq "is_matchmaking" True
        ]
        (FetchOptions Nothing Nothing Nothing Nothing)
        MatchInterestInitialLoad MatchInterestInitialError

-- | Call a tournament RPC that takes only the tournament id.
tournamentRpc :: MisoString -> MisoString -> Effect ROOT () Model Action
tournamentRpc fnName tid = withSink $ \sink -> do
  okCb  <- successCallback sink (\_ -> TournamentActionDone (object [])) TournamentActionDone
  errCb <- errorCallback sink TournamentActionError
  js_runSupabaseRpc fnName (object ["p_tournament_id" .= tid]) okCb errCb

reloadTournament :: MisoString -> Effect ROOT () Model Action
reloadTournament tid = do
  selectWithFilters "tournaments" "*"
    [eq "id" tid]
    (FetchOptions Nothing Nothing Nothing Nothing)
    TournamentLoaded TournamentLoadError
  selectWithFilters "tournament_players" "*"
    [eq "tournament_id" tid]
    (FetchOptions Nothing Nothing (Just ("score", False)) Nothing)
    TournamentPlayersLoaded TournamentLoadError

-- | Queue the next move of the tip being played, leaving time to read the note.
scheduleTipMove :: Int -> Effect ROOT () Model Action
scheduleTipMove total = do
  demo <- mTipDemo <$> get
  when (tdPlaying demo) $
    withSink $ \sink -> do
      threadDelay 2400000
      sink (AdvanceTip (tdRun demo) total)

-- | Queue the next move of the home page game: longer when an arrow has just
-- appeared, and longest on the final position.
scheduleHeroMove :: Effect ROOT () Model Action
scheduleHeroMove = do
  demo <- mHeroDemo <$> get
  let step = hdStep demo
      arrows = concatMap frArrows (take 1 (drop step showcaseFrames))
      pause
        | step == 0                          = 1500000
        | step == length showcaseFrames - 1  = 4000000
        | not (null arrows)                  = 1400000
        | otherwise                          = 950000
  withSink $ \sink -> do
    threadDelay pause
    sink (AdvanceHero (hdRun demo))
