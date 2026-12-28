{-# LANGUAGE OverloadedStrings #-}
module App.Tutorial.View (viewTutorial) where

import Miso hiding ((!!))
import Miso.String (MisoString, ms)
import Miso.CSS (style_)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP
import qualified Miso.Svg as SVG
import qualified Miso.Svg.Property as SP

import Tafl.Board
import Tafl.Game.State (GameState(..))
import Tafl.Lessons
import Tafl.Rules (BoardVariant(..), variantSlug)

import App.Board (sqSize, normalBoardWidthCss, viewPlayBoard, viewBoardContainer,
                  renderPiece, renderLastMove, renderSelected, renderMoveDot, renderClickSquare,
                  renderCapturePoofs)
import App.Tutorial.Model
import App.Route (learnURI, learnLessonURI, playBoardURI)
import App.View.Club (linkTo, openingBoard, pageHead, variantNotes)
import App.View.ClubBoard (viewClubBoard)
import App.Tutorial.Action

-- ---------------------------------------------------------------------------
-- Top-level view
-- ---------------------------------------------------------------------------

viewTutorial :: TutorialProps -> TutorialModel -> View TutorialModel TutorialAction
viewTutorial props m = case tmLesson m of
  Nothing -> viewLessonSelect m
  Just lesson -> viewActiveLesson lesson m

-- ---------------------------------------------------------------------------
-- Lesson select screen
-- ---------------------------------------------------------------------------

viewLessonSelect :: TutorialModel -> View TutorialModel TutorialAction
viewLessonSelect m =
  H.section_
    [ HP.class_ "club-home club-page club-page-narrow", HP.aria_ "labelledby" "lessons-title" ]
    (  [ pageHead "lessons-title" "Learn to play tafl"
           [ H.p_ [ HP.class_ "club-subtle" ]
               [ text "Tafl is a family of old board games in which a king tries to escape a larger attacking army. Learn the moves on Tablut first. Brandubh and Copenhagen use other boards and change a few rules." ]
           , H.p_ [ HP.class_ "club-small club-muted club-lesson-count" ]
               [ text (ms (show completedCount) <> " of " <> ms (show (length allLessons)) <> " parts complete") ] ]
       , H.div_ [ HP.class_ "club-progress", HP.aria_ "hidden" "true" ]
           [ H.span_ [ HP.class_ (if isDone m l then "club-progress-done" else "") ] [] | l <- allLessons ]
       ]
    ++ [ viewTutorialSection v m nextId | v <- tutorials ]
    )
  where
    completedCount = length (filter (isDone m) allLessons)
    nextId = case filter (not . isDone m) allLessons of
      l : _ -> Just (ms (tlId l))
      []    -> Nothing

isDone :: TutorialModel -> TutorialLesson -> Bool
isDone m l = ms (tlId l) `elem` tmCompletedLessons m

boardName :: BoardVariant -> MisoString
boardName v = let (name, _, _) = variantNotes v in name

viewTutorialSection :: BoardVariant -> TutorialModel -> Maybe MisoString -> View TutorialModel TutorialAction
viewTutorialSection v m nextId =
  H.div_
    [ HP.class_ "club-lesson-group" ]
    [ H.div_
        [ HP.class_ "club-lesson-game" ]
        [ H.div_ [ HP.class_ "club-board-shell" ] [ viewClubBoard (openingBoard ("lessons-" <> ms (variantSlug v)) v) ]
        , H.div_ []
            [ H.h2_ [ HP.class_ "club-h3" ] [ text (boardName v) ]
            , H.p_ [ HP.class_ "club-small club-muted" ] [ text about ]
            ]
        ]
    , H.ul_ [ HP.class_ "club-list" ] (map row (tutorialLessons v))
    ]
  where
    about = case v of
      Tablut   -> "The basics, on a 9\xD7\&9 board. The king escapes at any edge square."
      Brandubh -> "A quicker game on a 7\xD7\&7 board. The king has to reach a corner."
      _        -> "The modern tournament game, on an 11\xD7\&11 board with shield walls and exit forts. Line, Tawlbwrdd, Lewis and the larger boards share its rules."
    lid = ms . tlId
    isNext l = Just (lid l) == nextId
    row l =
      H.li_ []
        [ H.a_
            (  [ HP.class_ (if isNext l then "club-list-link club-lesson-row club-lesson-next" else "club-list-link club-lesson-row")
               , style_ [("touch-action", "manipulation")]
               ]
            ++ linkTo (learnLessonURI (lid l)) (TSelectLesson (lid l)) )
            [ H.span_ [ HP.class_ (if isDone m l then "club-tick club-tick-done" else "club-tick"), HP.aria_ "hidden" "true" ]
                [ text (if isDone m l then "\x2713" else "") ]
            , H.span_ []
                [ H.span_ [ HP.class_ "club-strong" ] [ text (ms (tlTitle l)) ]
                , H.span_ [ HP.class_ "club-small club-muted club-block" ] [ text (ms (tlDescription l)) ]
                ]
            , status l
            ]
        ]
    status l
      | isDone m l               = H.span_ [ HP.class_ "club-badge club-badge-open" ] [ text "Completed" ]
      | isNext l                 = H.span_ [ HP.class_ "club-badge club-badge-next" ]
                                     [ text (if null (tmCompletedLessons m) then "Start here" else "Up next") ]
      | otherwise                = text ""

-- ---------------------------------------------------------------------------
-- Active lesson view
-- ---------------------------------------------------------------------------

viewActiveLesson :: TutorialLesson -> TutorialModel -> View TutorialModel TutorialAction
viewActiveLesson lesson m =
  let step = tlSteps lesson !! tmStepIndex m
      gs = tmGameState m
      n = boardSize (gsBoard gs)
  in H.div_
    [ HP.class_ "club-lesson" ]
    [ H.div_
        [ HP.class_ "club-lesson-head" ]
        [ H.a_
            (  [ HP.class_ "text-sm text-muted-foreground hover:text-foreground cursor-pointer"
               , style_ [("touch-action", "manipulation")]
               ]
            ++ linkTo learnURI TBackToLessons )
            [ text "\x2190 All tutorials" ]
        , H.p_ [ HP.class_ "club-small club-muted" ]
            [ text (boardName (tlVariant lesson) <> ", part " <> ms (show number) <> " of " <> ms (show (length siblings))) ]
        , H.h1_ [ HP.class_ "text-lg font-bold text-foreground" ] [ text (ms (tlTitle lesson)) ]
        , basics
        ]
    , H.div_
        [ HP.class_ "club-lesson-board" ]
        [ viewBoardContainer False False n (viewTutorialBoard gs step m) ]
    , H.div_
        [ HP.class_ "club-lesson-body" ]
        [ -- Auto-advance countdown (InfoStep only)
          viewAutoAdvanceBar lesson step m
        , viewInstructionCard lesson step m
        , viewLessonText (tmStepIndex m) lesson
        ]
    , -- Congrats overlay
      if tmShowCongrats m then viewCongratsOverlay lesson else text ""
    ]
  where
    siblings = tutorialLessons (tlVariant lesson)
    number = length (takeWhile ((/= tlId lesson) . tlId) siblings) + 1
    -- For someone who opens another tutorial first.
    basics = case tutorialLessons Tablut of
      l : _ | tlVariant lesson /= Tablut ->
        H.p_ [ HP.class_ "club-small club-muted" ]
          [ text "New to tafl? "
          , H.a_ (HP.class_ "club-link" : linkTo (learnLessonURI (ms (tlId l))) (TSelectLesson (ms (tlId l))))
              [ text "Start with the Tablut tutorial" ] ]
      _ -> text ""

-- | Every step written out, for reading ahead or looking something up. The
-- step on the board is marked.
viewLessonText :: Int -> TutorialLesson -> View TutorialModel TutorialAction
viewLessonText current lesson =
  H.details_
    [ HP.class_ "club-details club-lesson-text" ]
    [ H.summary_ [] [ text "See every step" ]
    , H.ol_ [] [ H.li_ [ HP.aria_ "current" "step" | i == current ]
                  (text (ms (tsInstruction s)) : [ text (" " <> ms d) | Just d <- [tsDetail s] ])
              | (i, s) <- zip [0 ..] (tlSteps lesson) ]
    ]

-- ---------------------------------------------------------------------------
-- Tutorial board (reuses App.Board primitives with overlays)
-- ---------------------------------------------------------------------------

viewTutorialBoard :: GameState -> TutorialStep -> TutorialModel -> View TutorialModel TutorialAction
viewTutorialBoard gs step m =
  let board = gsBoard gs
      n = boardSize board
      pieceK r c = "p-" <> ms r <> "-" <> ms c

      -- Determine which pieces should be dimmed
      dimmedPieces = case tsKind step of
        MoveStep allowed _ ->
          [ (r, c) | r <- [0..n-1], c <- [0..n-1]
          , let p = pieceAt board (Coords r c)
          , p /= Empty
          , Coords r c /= from allowed
          , canControl (tsSide step) p
          ]
        _ -> []

  in viewPlayBoard gs
    [ SVG.g_ [] (map (renderHighlight "tutorial-pulse") (tsPulse step) ++ map (renderHighlight "tutorial-glow") (tsGlow step))
    , SVG.g_ [] [ renderSelected sq | Just sq <- [tmSelected m] ]
    , SVG.g_ [] (renderLastMove gs)
    -- Pieces (with dimming)
    , SVG.g_ []
        [ SVG.g_
            [ style_ [("opacity", "0.3")] | (r, c) `elem` dimmedPieces ]
            [ renderPiece (pieceK r c) True r c (pieceAt board (Coords r c)) ]
        | r <- [0..n-1], c <- [0..n-1]
        , pieceAt board (Coords r c) /= Empty
        ]
    , SVG.g_ [] (map renderMoveDot (tmValidMoves m))
    , SVG.g_ [] (renderCapturePoofs (tmCapturePoofs m))
    , SVG.g_ []
        [ renderClickSquare "pointer" (TCellClicked sq) sq
        | r <- [0..n-1], c <- [0..n-1], let sq = Coords r c ]
    ]

renderHighlight :: MisoString -> Coords -> View TutorialModel TutorialAction
renderHighlight effect (Coords r c) =
  SVG.rect_
    [ SP.x_ (ms (c * sqSize + 1))
    , SP.y_ (ms (r * sqSize + 1))
    , HP.width_ (ms (sqSize - 2))
    , HP.height_ (ms (sqSize - 2))
    , HP.class_ ("board-hint " <> effect)
    ]

-- ---------------------------------------------------------------------------
-- Auto-advance countdown bar (InfoStep only)
-- ---------------------------------------------------------------------------

-- | InfoStep screens have no "Next" button — they display for
-- 'infoStepDurationSeconds' and then advance on their own. This bar shows
-- that countdown as a thin fill that grows left-to-right, with a pause/play
-- toggle alongside it.
--
-- The fill's progress is driven entirely by a CSS animation rather than by
-- re-setting its width on every tick from Haskell: the tick loop's cadence
-- isn't reliable enough (render cost/scheduling jitter) to drive a smooth
-- width transition directly, which showed up as visible stutter. CSS
-- animation-play-state pauses/resumes natively, and the `key_` (tied to the
-- lesson/step) forces the browser to mount a fresh element — restarting the
-- animation — whenever the step changes.
viewAutoAdvanceBar :: TutorialLesson -> TutorialStep -> TutorialModel -> View TutorialModel TutorialAction
viewAutoAdvanceBar lesson step m = case tsKind step of
  InfoStep ->
    H.div_
      [ HP.class_ "w-full flex items-center gap-2"
      , style_ [("max-width", normalBoardWidthCss), ("margin-top", "1em")]
      ]
      [ H.div_
          [ HP.class_ "flex-1 rounded-full overflow-hidden"
          , style_ [("height", "3px"), ("background", "var(--muted)")]
          ]
          [ H.div_
              [ key_ (ms (tlId lesson) <> "-" <> ms (show (tmStepIndex m)))
              , style_
                  [ ("height", "100%")
                  , ("background", "var(--primary)")
                  , ("animation-name", "tutorial-countdown-anim")
                  , ("animation-duration", ms (show infoStepDurationSeconds) <> "s")
                  , ("animation-timing-function", "linear")
                  , ("animation-fill-mode", "forwards")
                  , ("animation-play-state", if tmAutoAdvancePaused m then "paused" else "running")
                  ]
              ]
              []
          ]
      , H.button_
          [ HP.class_ "text-muted-foreground hover:text-foreground shrink-0"
          , style_ [("touch-action", "manipulation")]
          , SVG.onClick TTogglePause
          , HP.title_ (if tmAutoAdvancePaused m then "Resume" else "Pause")
          ]
          [ text (if tmAutoAdvancePaused m then "\x25B6" else "\x23F8") ]
      ]
  _ -> text ""

-- ---------------------------------------------------------------------------
-- Instruction card
-- ---------------------------------------------------------------------------

viewInstructionCard :: TutorialLesson -> TutorialStep -> TutorialModel -> View TutorialModel TutorialAction
viewInstructionCard lesson step m =
  let totalSteps = length (tlSteps lesson)
      currentStep = tmStepIndex m + 1
      isInfoStep = case tsKind step of
        InfoStep -> True
        _        -> False
      -- Stuck-on-last-step recovery: if the congrats overlay was shown then
      -- dismissed by clicking outside it, there'd be no way back to the
      -- "Next Lesson"/"All Lessons" choice without this. tmStepComplete only
      -- becomes True once this step's own challenge is actually solved (and
      -- survives the dismiss, since TDismissCongrats doesn't reset it), so
      -- this can't be used to skip the challenge itself — unlike checking
      -- tmCompletedLessons, which stays True on replay before it's re-solved.
      isLastStep = tmStepIndex m == totalSteps - 1
      lessonAlreadyDone = isLastStep && tmStepComplete m
  in H.div_
    [ HP.class_ "w-full mt-4"
    , style_ [("max-width", normalBoardWidthCss)]
    ]
    [ -- Instruction text
      H.div_
        [ HP.class_ "card p-4" ]
        [ H.p_
            [ HP.class_ "text-sm text-foreground" ]
            [ text (ms (tsInstruction step)) ]
        , case tsDetail step of
            Just detail ->
              H.p_
                [ HP.class_ "text-xs text-muted-foreground mt-2" ]
                [ text (ms detail) ]
            Nothing -> text ""
        , -- Hint (shown after failures)
          if tmShowHint m
            then case tsHint step of
              Just hint ->
                H.p_
                  [ HP.class_ "text-xs mt-2 italic"
                  , style_ [("color", "var(--piece-king)")]
                  ]
                  [ text (ms hint) ]
              Nothing -> text ""
            else text ""
        , -- Buttons
          H.div_
            [ HP.class_ "flex items-center justify-between mt-4" ]
            [ H.div_
                [ HP.class_ "flex gap-2" ]
                [ -- Always there, so that Next stays where it was last clicked.
                  H.button_
                    ([ HP.class_ "btn btn-outline btn-sm text-foreground"
                     , style_ [("touch-action", "manipulation")]
                     , SVG.onClick TBackStep
                     ] ++ [ HP.disabled_ | tmStepIndex m == 0 ])
                    [ text "Back" ]
                , if isInfoStep || lessonAlreadyDone
                    then H.button_
                      [ HP.class_ "btn btn-sm bg-primary text-primary-foreground"
                      , style_ [("touch-action", "manipulation")]
                      , SVG.onClick TNextStep
                      ]
                      [ text "Next" ]
                    else text ""
                ]
            , -- Step counter
              H.span_
                [ HP.class_ "text-xs text-muted-foreground" ]
                [ text ("Step " <> ms (show currentStep) <> " of " <> ms (show totalSteps)) ]
            ]
        ]
    ]

-- ---------------------------------------------------------------------------
-- Congrats overlay
-- ---------------------------------------------------------------------------

viewCongratsOverlay :: TutorialLesson -> View TutorialModel TutorialAction
viewCongratsOverlay lesson =
  H.div_ []
    [ H.div_
        [ style_ [ ("position", "fixed"), ("inset", "0"), ("z-index", "9998")
                 , ("background", "rgba(0,0,0,0.5)")
                 ]
        , SVG.onClick TDismissCongrats
        ] []
    , H.div_
        [ HP.class_ "card p-6 shadow-xl"
        , style_ [ ("position", "fixed"), ("top", "50%"), ("left", "50%")
                 , ("transform", "translate(-50%, -50%)"), ("z-index", "9999")
                 , ("min-width", "16rem"), ("max-width", "22rem")
                 , ("text-align", "center")
                 ]
        ]
        [ H.h3_ [ HP.class_ "text-lg font-bold mb-2" ] [ text title ]
        , H.p_ [ HP.class_ "text-sm text-muted-foreground mb-4" ] [ text message ]
        , H.div_
            [ HP.class_ "flex gap-2 justify-center" ]
            [ H.button_
                [ HP.class_ "btn btn-outline btn-sm text-foreground"
                , style_ [("touch-action", "manipulation")]
                , SVG.onClick TBackToLessons
                ]
                [ text "All tutorials" ]
            , onward
            ]
        ]
    ]
  where
    board = tlVariant lesson
    name = boardName board
    primary = [ HP.class_ "btn btn-sm bg-primary text-primary-foreground", style_ [("touch-action", "manipulation")] ]
    (title, message, onward) = case nextLesson lesson of
      Just l ->
        ( "Part complete!", "You've completed \"" <> ms (tlTitle lesson) <> "\"."
        , H.button_ (primary ++ [ SVG.onClick (TSelectLesson (ms (tlId l))) ]) [ text "Next part" ] )
      Nothing ->
        ( name <> " complete!", "You've finished the " <> name <> " tutorial. Time to play!"
        , H.a_ (primary ++ linkTo (playBoardURI board) (TPlayBoard board)) [ text ("Play " <> name) ] )
