{-# LANGUAGE OverloadedStrings #-}
module App.View (viewModel) where

import Data.Maybe (isNothing)
import Miso
import Miso.String (MisoString, ms)
import Miso.CSS (style_)
import Miso.Property (textProp)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP
import qualified Miso.Svg as SVG
import qualified Miso.Svg.Property as SP

import Supabase.Miso.Auth (Session(..), User(..), AppMetadata(..))

import App.JSON (Profile(..), GameRow(..))
import App.Model
import App.PageMeta (PageMeta(..), pageMeta)
import App.Route (variantLabelFor)
import App.Action
import App.Game.Model (GameProps(..), GameModel)
import App.Game.Action (GameAction)
import App.Replay.Model (ReplayProps(..), ReplayModel)
import App.Replay.Action (ReplayAction)
import App.Tutorial.Model (TutorialProps(..), TutorialModel)
import App.Tutorial.Action (TutorialAction)
import App.View.Auth (viewSignIn, viewSignUp, viewNewPassword, viewUsernameGate, viewProfileFailed)
import App.View.Home (viewYourGames, viewPlayerDetail)
import App.View.Config (viewConfig, viewConfigure)
import App.View.Profile (viewProfile, viewProfileEdit)
import App.View.Join (viewJoin)
import App.View.Club (brandLogo, goto, viewFooter)
import App.View.Ladder (viewLadder)
import App.View.Learn (viewLearnNav, viewTips, viewTip, viewBoards, viewBoard, viewHistory)
import App.View.Lounge (viewLounge)
import App.View.Tournament (viewTournaments, viewTournamentDetail, viewCreateTournament)

-- ---------------------------------------------------------------------------
-- View: Top-level layout
-- ---------------------------------------------------------------------------

viewModel
  :: Component Model GameProps GameModel GameAction
  -> Component Model ReplayProps ReplayModel ReplayAction
  -> Component Model TutorialProps TutorialModel TutorialAction
  -> () -> Model -> View Model Action
viewModel gameComp replayComp tutorialComp _ m =
  -- The screen check keeps a stale ZenView from hiding the navbar elsewhere.
  let zen = mViewMode m == ZenView
            && (mScreen m == ReplayScreen || mScreen m == GameScreen)
  in H.div_
    (  [ HP.class_ "fixed inset-0 flex flex-col bg-background font-sans" ]
    -- The public page drawn here, once the date has brought in its tips. The
    -- title changes before the page is drawn, so e2e/prerender.mjs waits for this.
    ++ [ textProp "data-drawn" path | mToday m /= "", Just path <- [pageMeta m >>= pmPath] ]
    )
    [ if zen then text "" else viewNavbar m
    , H.div_
        [ HP.class_ "flex-1 overflow-y-auto overscroll-none"
        , HP.id_ "app-scroll"
        ]
        [ H.div_
            -- Padding and min-height are set inline on purpose. Tailwind isn't
            -- run by the build - static/assets/styles.css is a checked-in
            -- generated sheet - so any class not already in it silently does
            -- nothing. min-h-full, pt-8 and py-8 are all absent from it, which
            -- is why the zen board sat flush against the top of the viewport
            -- and why justify-center had no free space to centre within.
            [ HP.class_ (if zen
                then "flex flex-col items-center justify-center px-4 mx-auto w-full max-w-7xl"
                else "flex flex-col items-center px-4 mx-auto w-full max-w-7xl")
            , style_ (("min-height", "100%") :
                if zen
                  then [("padding-top", "2rem"), ("padding-bottom", "2rem")]
                  else [("padding-top", "2rem"), ("padding-bottom", "3rem")])
            ]
            [ if mPasswordReset m && mSession m /= Nothing
                then viewNewPassword m
              else if mNeedsUsername m && mGuestName m == Nothing && mScreen m /= SignInScreen && mScreen m /= SignUpScreen
                then viewUsernameGate m
              else if profileFailed m && mScreen m /= SignInScreen && mScreen m /= SignUpScreen
                then viewProfileFailed m
                else case mScreen m of
                  HomeScreen        -> viewLounge m
                  SignInScreen      -> viewSignIn m
                  SignUpScreen      -> viewSignUp m
                  ConfigScreen      -> viewConfig m
                  ConfigureScreen   -> viewConfigure m
                  JoinScreen        -> viewJoin m
                  GameScreen        -> viewGameScreen gameComp m
                  ReplayScreen      -> viewReplayScreen replayComp m
                  ProfileScreen     -> viewProfile m
                  ProfileEditScreen -> viewProfileEdit m
                  YourGamesScreen   -> viewYourGames m
                  PlayerScreen      -> viewPlayerDetail m
                  LearnScreen       -> viewLearnScreen tutorialComp m
                  TipsScreen        -> viewTips m
                  TipScreen tid     -> viewTip tid m
                  BoardsScreen      -> viewBoards m
                  BoardScreen v     -> viewBoard v m
                  HistoryScreen     -> viewHistory m
                  LadderScreen      -> viewLadder m
                  LoungeScreen      -> viewLounge m  -- legacy, redirects to home
                  TournamentsScreen      -> viewTournaments m
                  TournamentScreen       -> viewTournamentDetail m
                  CreateTournamentScreen -> viewCreateTournament m
                  LoadingScreen     -> text ""
            , if hasFooter m then viewFooter (ladderOpen m) (not (null (mPastGames m))) (mSession m /= Nothing && isNothing (mGuestName m)) else text ""
            ]
        ]
    , viewToast m
    , viewMatchToast m
    , viewMatchModal m
    ]

-- | Mount the game component when init data is available.
viewGameScreen :: Component Model GameProps GameModel GameAction -> Model -> View Model Action
viewGameScreen gameComp m = case mGameInitData m of
  Just initData ->
    mountWithProps_ ("game-" <> gameInitUuid initData)
      (GameProps (mSession m) (mProfile m) (mGuestName m) initData (mIsRated m))
      gameComp
  Nothing ->
    H.div_
      [ HP.class_ "text-center text-muted-foreground animate-pulse"
      , style_ [("margin-top", "4em")]
      ]
      [ text "Loading..." ]

-- | Mount the replay component when game ID is available.
viewReplayScreen :: Component Model ReplayProps ReplayModel ReplayAction -> Model -> View Model Action
viewReplayScreen replayComp m = case mReplayGameId m of
  Just gameId ->
    mountWithProps_ "replay"
      (ReplayProps gameId (mViewMode m == ZenView) (mIsFullscreen m) (mZenHint m))
      replayComp
  Nothing ->
    H.div_
      [ HP.class_ "text-center text-muted-foreground animate-pulse"
      , style_ [("margin-top", "4em")]
      ]
      [ text "Loading..." ]

-- | The browsing pages carry the site footer. Games, lessons in progress and
-- forms don't.
hasFooter :: Model -> Bool
hasFooter m = case mScreen m of
  HomeScreen        -> True
  LoungeScreen      -> True
  LearnScreen       -> isNothing (mTutorialLessonId m)
  TipsScreen        -> True
  TipScreen _       -> True
  BoardsScreen      -> True
  BoardScreen _     -> True
  HistoryScreen     -> True
  LadderScreen      -> True
  TournamentsScreen -> True
  _                 -> False

-- | Mount the tutorial component, under the section's tabs while no lesson is
-- open. The key carries the lesson, so moving between lessons by any route
-- (links, Back, the navbar) starts the component fresh.
viewLearnScreen :: Component Model TutorialProps TutorialModel TutorialAction -> Model -> View Model Action
viewLearnScreen tutorialComp m =
  H.div_
    [ HP.class_ "w-full" ]
    [ if isNothing (mTutorialLessonId m)
        then H.div_ [ HP.class_ "club-home" ] [ viewLearnNav (mScreen m) ]
        else text ""
    , mountWithProps_ ("tutorial-" <> maybe "list" id (mTutorialLessonId m))
        (TutorialProps (mTutorialLessonId m))
        tutorialComp
    ]

viewToast :: Model -> View Model Action
viewToast m = case mToast m of
  Nothing -> text ""
  Just msg ->
    H.div_ []
      [ H.div_
          [ style_ [ ("position", "fixed"), ("inset", "0"), ("z-index", "9998") ]
          , SVG.onClick DismissToast
          ] []
      , H.div_
          [ HP.class_ "card px-4 py-2 text-sm text-foreground shadow-lg"
          , style_ [ ("position", "fixed"), ("bottom", "1.5rem"), ("left", "50%")
                   , ("transform", "translateX(-50%)"), ("z-index", "9999")
                   , ("user-select", "text"), ("cursor", "text")
                   ]
          ]
          [ text msg ]
      ]

-- ---------------------------------------------------------------------------
-- Navbar
-- ---------------------------------------------------------------------------

viewNavbar :: Model -> View Model Action
viewNavbar m =
  H.div_
    [ HP.class_ "navbar-shell border-b border-border bg-background/95 backdrop-blur shrink-0"
    ]
    [ H.div_
        [ HP.class_ "flex items-center justify-between px-4 py-3 mx-auto w-full max-w-7xl"
        ]
        [ -- Left: brand, then the pages
          H.div_
            [ HP.class_ "flex items-center" ]
            [ H.a_
                (  [ HP.class_ "navbar-brand flex items-center gap-2 cursor-pointer select-none"
                   , style_ [("touch-action", "manipulation")]
                   ]
                ++ goto GotoHome )
                [ brandLogo, text "Taflhouse" ]
            , H.div_
                [ HP.class_ "nav-pages" ]
                ([ learnLink, tournamentsLink ] ++ [ ladderLink | ladderOpen m ])
            ]
        , -- Right: status and settings icons, then the account
          H.div_
            [ HP.class_ "flex items-center gap-2" ]
            [ viewLfgToggle m
            , viewPushBell m
            , viewThemeSwitch m
            , H.div_ [ HP.class_ "nav-account" ] (navAuthButtons m)
            , viewNavMenu m
            ]
        ]
    ]

-- | "Tournaments" link in the navbar. Hidden below 768px (see 'viewNavMenu'
-- and the @.nav-wide-only@ rule in static/assets/styles.css).
tournamentsLink :: View Model Action
tournamentsLink =
  H.a_
    (  [ HP.class_ "nav-link nav-wide-only text-sm text-muted-foreground hover:text-foreground cursor-pointer"
       , style_ [("touch-action", "manipulation")]
       ]
    ++ goto GotoTournaments )
    [ text "Tournaments" ]

-- | "Learn" link in the navbar. Hidden below 768px (see 'viewNavMenu').
learnLink :: View Model Action
learnLink =
  H.a_
    (  [ HP.class_ "nav-link nav-wide-only text-sm text-muted-foreground hover:text-foreground cursor-pointer"
       , style_ [("touch-action", "manipulation")]
       ]
    ++ goto GotoLearn )
    [ text "Learn" ]

-- | "Ladder" link in the navbar. Hidden below 768px (see 'viewNavMenu').
ladderLink :: View Model Action
ladderLink =
  H.a_
    (  [ HP.class_ "nav-link nav-wide-only text-sm text-muted-foreground hover:text-foreground cursor-pointer"
       , style_ [("touch-action", "manipulation")]
       ]
    ++ goto GotoLadder )
    [ text "Ladder" ]

-- | Hamburger menu holding the standalone nav links below 768px, where
-- there isn't room to show them as standalone nav links (see 'tournamentsLink').
viewNavMenu :: Model -> View Model Action
viewNavMenu m =
  H.div_
    [ HP.class_ "nav-narrow-only"
    , style_ [("position", "relative")]
    ]
    [ H.button_
        [ HP.class_ "p-2 rounded-md text-foreground hover:bg-muted cursor-pointer"
        , style_ [("touch-action", "manipulation"), ("background", "none"), ("border", "none")]
        , SVG.onClick ToggleNavMenu
        , HP.title_ "Menu"
        ]
        [ SVG.svg_
            [ SP.viewBox_ "0 0 24 24"
            , HP.width_ "18"
            , HP.height_ "18"
            , SP.fill_ "none"
            , SP.stroke_ "currentcolor"
            , SP.strokeWidth_ "2"
            , SP.strokeLinecap_ "round"
            , SP.strokeLinejoin_ "round"
            ]
            [ SVG.path_ [ SP.d_ "M4 6h16" ]
            , SVG.path_ [ SP.d_ "M4 12h16" ]
            , SVG.path_ [ SP.d_ "M4 18h16" ]
            ]
        ]
    , if mNavMenuOpen m
        then H.div_
          [ HP.class_ "card p-2 flex flex-col gap-1"
          , style_ [ ("position", "absolute"), ("right", "0"), ("top", "100%")
                   , ("margin-top", "0.5em"), ("min-width", "8rem"), ("z-index", "50")
                   ]
          ]
          (  [ item "Learn" GotoLearn, item "Tournaments" GotoTournaments ]
          ++ [ item "Ladder" GotoLadder | ladderOpen m ]
          )
        else text ""
    ]
  where
    item label action =
      H.button_
        [ HP.class_ "text-sm text-left px-3 py-1.5 rounded hover:bg-muted cursor-pointer bg-transparent border-0 text-foreground w-full"
        , style_ [("touch-action", "manipulation")]
        , SVG.onClick action
        ]
        [ text label ]

-- | Bell icon for push notifications — shows current permission state.
viewPushBell :: Model -> View Model Action
viewPushBell m =
  let status = mPushStatus m
      -- Color: green if granted, muted if default, red-ish if denied/unsupported
      bellColor = case () of
        _ | status == "granted"     -> "#22c55e"
          | status == "denied"      -> "#ef4444"
          | status == "unsupported" -> "#6b7280"
          | otherwise               -> "currentColor"  -- "default"
      titleText = case () of
        _ | status == "granted"     -> "Notifications enabled"
          | status == "denied"      -> "Notifications blocked"
          | status == "unsupported" -> "Notifications not supported"
          | otherwise               -> "Enable notifications"
  in if status == "unsupported"
     then text ""  -- hide bell entirely on unsupported browsers
     else H.div_
       [ HP.class_ "nav-anchor" ]
       [ H.button_
         [ HP.class_ "p-2 rounded-md cursor-pointer hover:bg-muted"
         , style_ [ ("touch-action", "manipulation"), ("background", "none"), ("border", "none")
                  , ("display", "inline-flex"), ("align-items", "center") ]
         , SVG.onClick TogglePushPopover
         , HP.title_ titleText
         ]
         [ SVG.svg_
             [ SP.viewBox_ "0 0 24 24"
             , HP.width_ "18"
             , HP.height_ "18"
             , SP.fill_ "none"
             , SP.stroke_ bellColor
             , SP.strokeWidth_ "2"
             , SP.strokeLinecap_ "round"
             , SP.strokeLinejoin_ "round"
             ]
             [ SVG.path_ [ SP.d_ "M18 8A6 6 0 0 0 6 8c0 7-3 9-3 9h18s-3-2-3-9" ]
             , SVG.path_ [ SP.d_ "M13.73 21a2 2 0 0 1-3.46 0" ]
             ]
         ]
       , viewPushPopover m
       ]

-- | Push notification popover — soft-ask before triggering browser permission.
viewPushPopover :: Model -> View Model Action
viewPushPopover m
  | not (mPushPopover m) = text ""
  | mPushBraveHelp m     = viewPushPopoverBraveHelp
  | mPushStatus m == "granted" = viewPushPopoverGranted (mIsBrave m) (mIsFirefox m) (mIsSafari m) (mIsEdge m)
  | mPushStatus m == "denied"  = viewPushPopoverDenied (mIsBrave m)
  | otherwise                  = viewPushPopoverAsk (mIsBrave m) (mIsMacOS m)

viewPushPopoverGranted :: Bool -> Bool -> Bool -> Bool -> View Model Action
viewPushPopoverGranted isBrave isFirefox isSafari isEdge =
  H.div_ []
    [ pushPopoverBackdrop
    , pushPopoverCard
        [ H.div_ [ HP.class_ "text-sm font-bold mb-2" ]
            [ text "Notifications are active" ]
        , H.div_ [ HP.class_ "text-xs text-muted-foreground mb-3" ]
            [ text (if isSafari
                then "To turn them off, go to Safari \x2192 Settings \x2192 Websites \x2192 Notifications and set this site to Deny."
                else let iconName
                           | isBrave   = "settings icon"
                           | isFirefox = "settings icon"
                           | isEdge    = "lock icon"
                           | otherwise = "info icon"
                     in "To turn them off, click the " <> iconName <> " in your address bar and set Notifications to Block.") ]
        , if isBrave
          then H.div_ [ HP.class_ "text-xs text-muted-foreground mb-3 p-2 rounded bg-muted" ]
            [ text "Or paste "
            , H.span_ [ HP.class_ "font-mono select-all" ]
                [ text "brave://settings/content/notifications" ]
            , text " in your address bar to manage notification settings."
            ]
          else text ""
        , pushPopoverButtons
            [ ("Done", DismissPushPopover, True) ]
        ]
    ]

viewPushPopoverDenied :: Bool -> View Model Action
viewPushPopoverDenied isBrave =
  H.div_ []
    [ pushPopoverBackdrop
    , pushPopoverCard
        [ H.div_ [ HP.class_ "text-sm font-bold mb-2" ]
            [ text "Notifications blocked" ]
        , H.div_ [ HP.class_ "text-xs text-muted-foreground mb-3" ]
            [ if isBrave
              then H.div_ []
                [ text "Brave blocks push notifications by default. "
                , H.span_
                    [ HP.class_ "underline cursor-pointer hover:text-foreground"
                    , style_ [("touch-action", "manipulation")]
                    , SVG.onClick ShowPushBraveHelp
                    ]
                    [ text "See how to enable them" ]
                , text "."
                ]
              else text "Your browser has blocked notifications for this site. Click the lock icon in the address bar and allow notifications, then reload the page."
            ]
        , pushPopoverButtons
            [ ("Dismiss", DismissPushPopover, False) ]
        ]
    ]

viewPushPopoverAsk :: Bool -> Bool -> View Model Action
viewPushPopoverAsk isBrave isMacOS =
  H.div_ []
    [ pushPopoverBackdrop
    , pushPopoverCard
        [ H.div_ [ HP.class_ "text-sm font-bold mb-2" ]
            [ text "Get move notifications" ]
        , H.div_ [ HP.class_ "text-xs text-muted-foreground mb-3" ]
            [ text "Get notified when your opponent moves in a multiplayer game. Works in the background and when the tab is closed." ]
        , if isBrave
          then H.div_ [ HP.class_ "text-xs text-muted-foreground mb-3 p-2 rounded bg-muted" ]
            [ text "Brave users: you likely need to enable push messaging first. "
            , H.span_
                [ HP.class_ "underline cursor-pointer hover:text-foreground"
                , style_ [("touch-action", "manipulation")]
                , SVG.onClick ShowPushBraveHelp
                ]
                [ text "See instructions" ]
            , text "."
            ]
          else text ""
        , if isMacOS
          then H.div_ [ HP.class_ "text-xs text-muted-foreground mb-3 p-2 rounded bg-muted" ]
            [ text "If no prompt appears, check that notifications are allowed for your browser in System Settings \x2192 Notifications." ]
          else text ""
        , pushPopoverButtons
            [ ("Not now", DismissPushPopover, False)
            , ("Enable", EnablePushNotifications, True)
            ]
        ]
    ]

pushPopoverBackdrop :: View Model Action
pushPopoverBackdrop =
  H.div_
    [ style_ [ ("position", "fixed"), ("inset", "0"), ("z-index", "9998") ]
    , SVG.onClick DismissPushPopover
    ] []

pushPopoverCard :: [View Model Action] -> View Model Action
pushPopoverCard children =
  H.div_
    [ HP.class_ "card p-4 shadow-lg nav-popover" ]
    children

pushPopoverButtons :: [(MisoString, Action, Bool)] -> View Model Action
pushPopoverButtons btns =
  H.div_ [ HP.class_ "flex gap-2 justify-end" ]
    [ btn | (label, action, isPrimary) <- btns
    , let cls = if isPrimary
                then "btn btn-sm bg-green-600 hover:bg-green-700 text-white border-green-500"
                else "btn btn-outline btn-sm text-foreground"
          btn = H.button_
                  [ HP.class_ cls
                  , style_ [("touch-action", "manipulation")]
                  , SVG.onClick action
                  ]
                  [ text label ]
    ]

-- | Popover content: Brave step-by-step instructions (replaces normal popover).
viewPushPopoverBraveHelp :: View Model Action
viewPushPopoverBraveHelp =
  H.div_ []
    [ pushPopoverBackdrop
    , H.div_
        [ HP.class_ "card p-4 shadow-lg nav-popover nav-popover-help" ]
        [ H.div_ [ HP.class_ "mb-1" ]
            [ H.span_
                [ HP.class_ "text-xs text-muted-foreground hover:text-foreground cursor-pointer"
                , style_ [("touch-action", "manipulation")]
                , SVG.onClick BackFromPushBraveHelp
                ]
                [ text "\x2190 Back" ]
            ]
        , H.div_ [ HP.class_ "text-sm font-bold text-center mb-3" ]
            [ text "Enable Notifications on Brave" ]
        , H.p_ [ HP.class_ "text-xs text-muted-foreground mb-4" ]
            [ text "Brave disables push messaging by default. Follow the steps below to turn it on." ]
        , notifHelpStep "1" "Open Brave privacy settings"
            [ H.p_ [ HP.class_ "mb-2" ] [ text "Paste the following into your address bar:" ]
            , H.div_ [ HP.class_ "p-2 rounded bg-muted font-mono text-xs select-all" ]
                [ text "brave://settings/privacy" ]
            , H.p_ [ HP.class_ "mt-2 text-xs text-muted-foreground" ]
                [ text "You need to paste it yourself because browsers block links to settings pages." ]
            ]
        , notifHelpStep "2" "Enable Google push messaging"
            [ H.p_ [ HP.class_ "mb-2" ] [ text "Find the toggle labeled:" ]
            , H.div_ [ HP.class_ "p-2 rounded bg-muted text-xs font-bold" ]
                [ text "Use Google services for push messaging" ]
            , H.p_ [ HP.class_ "mt-2 text-xs text-muted-foreground" ]
                [ text "Turn this on. Brave will restart the push service." ]
            ]
        , notifHelpStep "3" "Allow notifications for this site"
            [ text "Return to this tab and click the "
            , bellInlineIcon
            , text " bell icon, then click "
            , H.span_ [ HP.class_ "font-bold" ] [ text "Enable" ]
            , text ". Your browser will ask for permission. Click "
            , H.span_ [ HP.class_ "font-bold" ] [ text "Allow" ]
            , text "."
            ]
        , notifHelpStep "4" "Done"
            [ text "A green bell icon confirms notifications are active." ]
        , H.div_ [ HP.class_ "flex justify-end mt-3" ]
            [ H.button_
                [ HP.class_ "btn btn-sm bg-green-600 hover:bg-green-700 text-white border-green-500"
                , style_ [("touch-action", "manipulation")]
                , SVG.onClick DismissPushPopover
                ]
                [ text "Got it" ]
            ]
        ]
    ]

notifHelpStep :: MisoString -> MisoString -> [View Model Action] -> View Model Action
notifHelpStep num title children =
  H.div_ [ HP.class_ "mb-4" ]
    [ H.div_ [ HP.class_ "flex items-start gap-3" ]
        [ H.div_
            [ HP.class_ "shrink-0 rounded-full text-xs font-bold"
            , style_ [ ("width", "22px"), ("height", "22px"), ("line-height", "22px")
                     , ("text-align", "center"), ("margin-top", "1px")
                     , ("background-color", "var(--foreground)")
                     , ("color", "var(--background)") ]
            ]
            [ text num ]
        , H.div_ []
            [ H.h3_ [ HP.class_ "text-sm font-bold mb-1" ] [ text title ]
            , H.div_ [ HP.class_ "text-xs text-muted-foreground" ] children
            ]
        ]
    ]

bellInlineIcon :: View Model Action
bellInlineIcon =
  SVG.svg_
    [ SP.viewBox_ "0 0 24 24"
    , HP.width_ "14"
    , HP.height_ "14"
    , SP.fill_ "none"
    , SP.stroke_ "currentcolor"
    , SP.strokeWidth_ "2"
    , SP.strokeLinecap_ "round"
    , SP.strokeLinejoin_ "round"
    , style_ [("display", "inline-block"), ("vertical-align", "middle")]
    ]
    [ SVG.path_ [ SP.d_ "M18 8A6 6 0 0 0 6 8c0 7-3 9-3 9h18s-3-2-3-9" ]
    , SVG.path_ [ SP.d_ "M13.73 21a2 2 0 0 1-3.46 0" ]
    ]

-- | "Looking for game" toggle in the navbar — colored circle indicator.
viewLfgToggle :: Model -> View Model Action
viewLfgToggle m =
  let active = mMatchInterested m
      color = if active then "#22c55e" else "#f97316"
  in H.div_
    [ HP.class_ "nav-anchor" ]
    [ H.button_
        [ HP.class_ "p-2 rounded-md cursor-pointer hover:bg-muted"
        , style_ [ ("touch-action", "manipulation"), ("background", "none"), ("border", "none")
                 , ("display", "inline-flex"), ("align-items", "center") ]
        , SVG.onClick ToggleMatchInterest
        , HP.title_ (if active then "Stop looking for games" else "Look for games")
        ]
        [ H.span_
            [ style_ [ ("width", "10px"), ("height", "10px"), ("border-radius", "50%")
                     , ("background", color), ("display", "inline-block") ] ]
            []
        ]
    , viewReadyPopover m
    ]

-- | Light/Dark/System switch. Light until the player chooses; "system" follows
-- the OS live. See 'js_getThemeMode' / 'js_setTheme' and the pre-paint script
-- in static/index.html.
viewThemeSwitch :: Model -> View Model Action
viewThemeSwitch m =
  H.div_
    [ HP.class_ "nav-anchor" ]
    [ H.button_
        [ HP.class_ (if showTip then "theme-switch-btn theme-switch-lit" else "theme-switch-btn")
        , style_ [("touch-action", "manipulation")]
        , SVG.onClick (ChooseTheme next)
        , HP.title_ label
        ]
        [ icon ]
    , if showTip then viewThemeTip else text ""
    ]
  where
    showTip = mThemeTip m && mScreen m == HomeScreen
    current = mThemeMode m
    (next, icon) = case current of
      "light" -> ("dark",   iconSun)
      "dark"  -> ("system", iconMoon)
      _       -> ("light",  iconMonitor)
    label = case current of
      "light" -> "Light theme (click for dark)"
      "dark"  -> "Dark theme (click for system)"
      _       -> "Match system (click for light)"

-- | Points at the theme switch, for players whose device is in dark mode.
viewThemeTip :: View Model Action
viewThemeTip =
  H.div_
    [ HP.class_ "card theme-tip", HP.role_ "status" ]
    [ H.p_ [] [ text "Switch between light, dark and your device's setting here." ]
    , H.button_
        [ HP.class_ "club-btn club-btn-outline"
        , style_ [("touch-action", "manipulation")]
        , SVG.onClick DismissThemeTip
        ]
        [ text "Got it" ]
    ]

themeIconAttrs =
  [ SP.viewBox_ "0 0 24 24"
  , SP.fill_ "none"
  , SP.stroke_ "currentcolor"
  , SP.strokeWidth_ "2"
  , SP.strokeLinecap_ "round"
  , SP.strokeLinejoin_ "round"
  ]

iconSun :: View Model Action
iconSun =
  SVG.svg_
    themeIconAttrs
    [ SVG.circle_ [ SP.cx_ "12", SP.cy_ "12", SP.r_ "4" ]
    , SVG.path_ [ SP.d_ "M12 2v2" ]
    , SVG.path_ [ SP.d_ "M12 20v2" ]
    , SVG.path_ [ SP.d_ "m4.93 4.93 1.41 1.41" ]
    , SVG.path_ [ SP.d_ "m17.66 17.66 1.41 1.41" ]
    , SVG.path_ [ SP.d_ "M2 12h2" ]
    , SVG.path_ [ SP.d_ "M20 12h2" ]
    , SVG.path_ [ SP.d_ "m6.34 17.66-1.41 1.41" ]
    , SVG.path_ [ SP.d_ "m19.07 4.93-1.41 1.41" ]
    ]

iconMoon :: View Model Action
iconMoon =
  SVG.svg_
    themeIconAttrs
    [ SVG.path_ [ SP.d_ "M12 3a6 6 0 0 0 9 9 9 9 0 1 1-9-9Z" ] ]

iconMonitor :: View Model Action
iconMonitor =
  SVG.svg_
    themeIconAttrs
    [ SVG.rect_ [ SP.x_ "2", SP.y_ "3", HP.width_ "20", HP.height_ "14", SP.rx_ "2" ]
    , SVG.line_ [ SP.x1_ "8", SP.x2_ "16", SP.y1_ "21", SP.y2_ "21" ]
    , SVG.line_ [ SP.x1_ "12", SP.x2_ "12", SP.y1_ "17", SP.y2_ "21" ]
    ]

profileItem :: MisoString -> Action -> View Model Action
profileItem label action =
  H.button_
    [ HP.class_ "text-sm text-left px-3 py-1.5 rounded hover:bg-muted cursor-pointer bg-transparent border-0 text-foreground w-full"
    , style_ [("touch-action", "manipulation")]
    , SVG.onClick action
    ]
    [ text label ]

navAuthButtons :: Model -> [View Model Action]
navAuthButtons m =
    case mSession m of
      Just _ | isNothing (mGuestName m) ->
        [ H.div_
            [ style_ [("position", "relative")] ]
            [ H.span_
                [ HP.class_ "nav-label text-sm text-muted-foreground hover:text-foreground cursor-pointer flex items-center gap-1"
                , style_ [("touch-action", "manipulation")]
                , SVG.onClick ToggleProfileDropdown
                ]
                [ -- User icon
                  SVG.svg_
                    [ SP.viewBox_ "0 0 24 24"
                    , HP.width_ "18"
                    , HP.height_ "18"
                    , SP.fill_ "none"
                    , SP.stroke_ "currentcolor"
                    , SP.strokeWidth_ "2"
                    , SP.strokeLinecap_ "round"
                    , SP.strokeLinejoin_ "round"
                    ]
                    [ SVG.path_ [ SP.d_ "M19 21v-2a4 4 0 0 0-4-4H9a4 4 0 0 0-4 4v2" ]
                    , SVG.circle_ [ SP.cx_ "12", SP.cy_ "7", SP.r_ "4" ]
                    ]
                , H.span_
                    [ HP.class_ "hidden sm:inline" ]
                    [ text (maybe "" pUsername (mProfile m)) ]
                ]
            , if mProfileDropdown m
                then H.div_
                  [ HP.class_ "card p-2 flex flex-col gap-1"
                  , style_ [ ("position", "absolute"), ("right", "0"), ("top", "100%")
                           , ("margin-top", "0.5em"), ("min-width", "8rem"), ("z-index", "50")
                           ]
                  ]
                  (  [ profileItem "Your Games" GotoYourGames | not (null (mPastGames m)) ]
                  ++ [ profileItem "Profile" GotoProfile, profileItem "Logout" DoSignOut ]
                  )
                else text ""
            ]
        ]
      _ ->
        [ H.span_
            [ HP.class_ "nav-link text-sm text-muted-foreground hover:text-foreground cursor-pointer whitespace-nowrap shrink-0"
            , style_ [("touch-action", "manipulation")]
            , SVG.onClick GotoSignIn
            ]
            [ text "Sign In" ]
        ]

-- ---------------------------------------------------------------------------
-- Match toast & modal (for passive matchmaking interest flow)
-- ---------------------------------------------------------------------------

-- | Toast notification shown when a matchmaking game is available.
-- Requires user action — no auto-dismiss.
viewMatchToast :: Model -> View Model Action
viewMatchToast m = case mMatchToast m of
  Nothing -> text ""
  Just gr ->
    H.div_
      [ HP.class_ "card px-4 py-3 shadow-lg"
      , style_ [ ("position", "fixed"), ("bottom", "1.5rem"), ("left", "50%")
               , ("transform", "translateX(-50%)"), ("z-index", "9997")
               , ("min-width", "16rem"), ("max-width", "22rem")
               ]
      ]
      [ H.div_ [ HP.class_ "text-sm font-bold mb-1" ]
          [ text (variantLabelFor (grwVariant gr) <> " match available!") ]
      , H.div_ [ HP.class_ "text-xs text-muted-foreground mb-3" ]
          [ text (matchSummary gr) ]
      , H.div_ [ HP.class_ "flex gap-2" ]
          [ H.button_
              [ HP.class_ "btn btn-sm bg-green-600 hover:bg-green-700 text-white border-green-500"
              , style_ [("touch-action", "manipulation")]
              , SVG.onClick (ViewMatchDetails gr)
              ]
              [ text "View Details" ]
          , H.button_
              [ HP.class_ "btn btn-outline btn-sm text-foreground"
              , style_ [("touch-action", "manipulation")]
              , SVG.onClick DismissMatchToast
              ]
              [ text "Dismiss" ]
          ]
      ]

-- | Full-screen modal showing game details for a matchmaking game.
viewMatchModal :: Model -> View Model Action
viewMatchModal m = case mMatchModal m of
  Nothing -> text ""
  Just gr ->
    H.div_ []
      [ -- Backdrop
        H.div_
          [ style_ [ ("position", "fixed"), ("inset", "0"), ("z-index", "9998")
                   , ("background", "rgba(0,0,0,0.5)")
                   ]
          , SVG.onClick (DeclineMatch (grwId gr))
          ] []
      , -- Card
        H.div_
          [ HP.class_ "card p-6 shadow-xl"
          , style_ [ ("position", "fixed"), ("top", "50%"), ("left", "50%")
                   , ("transform", "translate(-50%, -50%)"), ("z-index", "9999")
                   , ("min-width", "18rem"), ("max-width", "24rem")
                   ]
          ]
          [ H.h3_ [ HP.class_ "text-lg font-bold mb-4" ]
              [ text "Match Details" ]
          , H.div_ [ HP.class_ "flex flex-col gap-2 mb-4" ]
              [ detailRow "Variant" (variantLabelFor (grwVariant gr))
              , detailRow "Type" (if grwIsRated gr then "Rated" else "Casual")
              , detailRow "Time" (timeControlSummary gr)
              , case grwCreatorRating gr of
                  Just r -> detailRow "Creator Rating" (ms (show (round r :: Int)))
                  Nothing -> text ""
              , detailRow "Side Available"
                  (if grwAttackerId gr == Nothing then "Attacker"
                   else if grwDefenderId gr == Nothing then "Defender"
                   else "Unknown")
              ]
          , H.div_ [ HP.class_ "flex gap-2 justify-end" ]
              [ H.button_
                  [ HP.class_ "btn btn-outline btn-sm text-foreground"
                  , style_ [("touch-action", "manipulation")]
                  , SVG.onClick (DeclineMatch (grwId gr))
                  ]
                  [ text "Decline" ]
              , H.button_
                  [ HP.class_ "btn btn-sm bg-green-600 hover:bg-green-700 text-white border-green-500"
                  , style_ [("touch-action", "manipulation")]
                  , SVG.onClick (AcceptMatch gr)
                  ]
                  [ text "Accept" ]
              ]
          ]
      ]

-- | A single key–value row for the match details modal.
detailRow :: MisoString -> MisoString -> View Model Action
detailRow label val =
  H.div_ [ HP.class_ "flex justify-between text-sm" ]
    [ H.span_ [ HP.class_ "text-muted-foreground" ] [ text label ]
    , H.span_ [ HP.class_ "font-medium" ] [ text val ]
    ]

-- | Brief summary of a game for the toast notification.
matchSummary :: GameRow -> MisoString
matchSummary gr =
  timeControlSummary gr <> " \xb7 " <> (if grwIsRated gr then "Rated" else "Casual")

-- | Human-readable time control summary from a GameRow.
timeControlSummary :: GameRow -> MisoString
timeControlSummary gr = case grwTimeControl gr of
  Just "blitz" -> case grwTimePerPlayerMs gr of
    Just msVal -> ms (show (msVal `div` 60000)) <> " min"
    Nothing    -> "Blitz"
  Just "daily" -> case grwTimePerMoveSec gr of
    Just s  -> ms (show (s `div` 3600)) <> " hr/move"
    Nothing -> "Daily"
  _ -> "No time control"

-- ---------------------------------------------------------------------------
-- Ready popover (first-click explanation)
-- ---------------------------------------------------------------------------

-- | Popover: step 0 = explanation, step 1 = filter preferences.
viewReadyPopover :: Model -> View Model Action
viewReadyPopover m = case mMatchReadyStep m of
  Nothing -> text ""
  Just 0  -> viewReadyExplain
  Just _  -> viewReadyFilters m

-- | Step 0: explain what the toggle does.
viewReadyExplain :: View Model Action
viewReadyExplain =
  H.div_ []
    [ -- Backdrop
      H.div_
        [ style_ [ ("position", "fixed"), ("inset", "0"), ("z-index", "9998") ]
        , SVG.onClick DismissReadyPopover
        ] []
    , -- Card
      H.div_
        [ HP.class_ "card p-4 shadow-lg nav-popover nav-popover-narrow" ]
        [ H.div_ [ HP.class_ "text-sm font-bold mb-2" ]
            [ text "Get notified of matches" ]
        , H.div_ [ HP.class_ "text-xs text-muted-foreground mb-3" ]
            [ text "We'll tell you when someone creates a game on your chosen board. You can look at the details before accepting." ]
        , H.div_ [ HP.class_ "flex gap-2 justify-end" ]
            [ H.button_
                [ HP.class_ "btn btn-outline btn-sm text-foreground"
                , style_ [("touch-action", "manipulation")]
                , SVG.onClick DismissReadyPopover
                ]
                [ text "Not now" ]
            , H.button_
                [ HP.class_ "btn btn-sm bg-green-600 hover:bg-green-700 text-white border-green-500"
                , style_ [("touch-action", "manipulation")]
                , SVG.onClick ConfirmReadyPopover
                ]
                [ text "Enable" ]
            ]
        ]
    ]

-- | Step 1: match filter preferences.
viewReadyFilters :: Model -> View Model Action
viewReadyFilters m =
  H.div_ []
    [ -- Backdrop
      H.div_
        [ style_ [ ("position", "fixed"), ("inset", "0"), ("z-index", "9998") ]
        , SVG.onClick DismissReadyPopover
        ] []
    , -- Card
      H.div_
        [ HP.class_ "card p-4 shadow-lg nav-popover nav-popover-filters" ]
        [ H.div_ [ HP.class_ "text-sm font-bold mb-3" ]
            [ text "Match preferences" ]
        -- "Any" override
        , H.label_
            [ HP.class_ "flex items-center gap-2 cursor-pointer mb-3"
            , style_ [("touch-action", "manipulation")]
            ]
            [ H.input_
                [ HP.type_ "checkbox"
                , HP.class_ "accent-green-600"
                , HP.checked_ (mMatchAny m)
                , SVG.onClick (SetMatchAny (not (mMatchAny m)))
                ]
            , H.span_ [ HP.class_ "text-sm" ] [ text "Accept any match" ]
            ]
        -- Segmented controls (dimmed when "Any" is checked)
        , H.div_
            [ HP.class_ (if mMatchAny m then "opacity-40 pointer-events-none" else "")
            ]
            [ -- Rated / Casual / Either
              filterSection "Type"
                [ ("Rated", "rated"), ("Casual", "casual"), ("Either", "either") ]
                (mMatchWantRated m)
                SetMatchWantRated
            -- Timed / Untimed / Either
            , filterSection "Time"
                [ ("Timed", "timed"), ("Untimed", "untimed"), ("Either", "either") ]
                (mMatchWantTimed m)
                SetMatchWantTimed
            -- Side preference
            , filterSection "Side"
                [ ("Attacker", "attacker"), ("Defender", "defender"), ("Either", "either") ]
                (mMatchWantSide m)
                SetMatchWantSide
            ]
        -- Done button
        , H.div_ [ HP.class_ "flex gap-2 justify-end mt-3" ]
            [ H.button_
                [ HP.class_ "btn btn-outline btn-sm text-foreground"
                , style_ [("touch-action", "manipulation")]
                , SVG.onClick DismissReadyPopover
                ]
                [ text "Cancel" ]
            , H.button_
                [ HP.class_ "btn btn-sm bg-green-600 hover:bg-green-700 text-white border-green-500"
                , style_ [("touch-action", "manipulation")]
                , SVG.onClick ConfirmMatchFilters
                ]
                [ text "Done" ]
            ]
        ]
    ]

-- | A labeled row of segmented toggle buttons.
filterSection
  :: MisoString
  -> [(MisoString, MisoString)]  -- (label, value) pairs
  -> MisoString                  -- current value
  -> (MisoString -> Action)      -- setter action
  -> View Model Action
filterSection label opts current setter =
  H.div_ [ HP.class_ "mb-2" ]
    [ H.div_ [ HP.class_ "text-xs text-muted-foreground mb-1" ] [ text label ]
    , H.div_ [ HP.class_ "flex rounded-md overflow-hidden border border-border" ]
        (map mkBtn opts)
    ]
  where
    mkBtn (lbl, val) =
      H.button_
        [ HP.class_ (if val == current
            then "flex-1 text-xs py-1 px-2 bg-muted text-foreground font-medium border-0 cursor-pointer"
            else "flex-1 text-xs py-1 px-2 bg-transparent text-muted-foreground border-0 cursor-pointer hover:bg-muted/50")
        , style_ [("touch-action", "manipulation")]
        , SVG.onClick (setter val)
        ]
        [ text lbl ]
