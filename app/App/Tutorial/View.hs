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

import App.Board (sqSize, normalBoardWidthCss, viewPlayBoard, viewBoardContainer, viewEvalBar,
                  renderPiece, renderLastMove, renderSelected, renderMoveDot, renderClickSquare,
                  renderCapturePoofs)
import App.Tutorial.Model
import App.Route (learnURI, learnLessonURI)
import App.View.Club (linkTo, pageHead)
import App.Tutorial.Action
import App.Tutorial.Lessons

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
    (  [ pageHead "lessons-title" "Lessons"
           [ H.p_ [ HP.class_ "club-subtle" ]
               [ text (ms (show completedCount) <> " of " <> ms (show (length allLessons)) <> " complete") ] ]
       , H.div_ [ HP.class_ "club-progress", HP.aria_ "hidden" "true" ]
           [ H.span_ [ HP.class_ (if isDone m l then "club-progress-done" else "") ] [] | l <- allLessons ]
       ]
    ++ [ viewModuleSection label md m nextId
       | (label, md) <- [("Beginner", BeginnerModule), ("Intermediate", IntermediateModule), ("Advanced", AdvancedModule)] ]
    )
  where
    completedCount = length (filter (isDone m) allLessons)
    nextId = case filter (not . isDone m) allLessons of
      l : _ -> Just (tlId l)
      []    -> Nothing

isDone :: TutorialModel -> TutorialLesson -> Bool
isDone m l = tlId l `elem` tmCompletedLessons m

viewModuleSection :: MisoString -> TutorialModule -> TutorialModel -> Maybe MisoString -> View TutorialModel TutorialAction
viewModuleSection title md m nextId =
  H.div_
    [ HP.class_ "club-lesson-group" ]
    [ H.h3_ [ HP.class_ "club-h3" ] [ text title ]
    , H.ul_ [ HP.class_ "club-list" ] (map row (moduleLessons md))
    ]
  where
    row l =
      H.li_ []
        [ H.a_
            (  [ HP.class_ "club-list-link club-lesson-row"
               , style_ [("touch-action", "manipulation")]
               ]
            ++ linkTo (learnLessonURI (tlId l)) (TSelectLesson (tlId l)) )
            [ H.span_ [ HP.class_ (if isDone m l then "club-tick club-tick-done" else "club-tick"), HP.aria_ "hidden" "true" ]
                [ text (if isDone m l then "\x2713" else "") ]
            , H.span_ []
                [ H.span_ [ HP.class_ "club-strong" ] [ text (tlTitle l) ]
                , H.span_ [ HP.class_ "club-small club-muted club-block" ] [ text (tlDescription l) ]
                ]
            , status l
            ]
        ]
    status l
      | isDone m l               = H.span_ [ HP.class_ "club-badge club-badge-open" ] [ text "Completed" ]
      | Just (tlId l) == nextId  = H.span_ [ HP.class_ "club-badge" ] [ text "Up next" ]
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
    [ HP.class_ "flex flex-col items-center w-full" ]
    [ -- Back to lessons link
      H.div_
        [ HP.class_ "w-full max-w-2xl mb-4"
        , style_ [("margin-top", "2em")]
        ]
        [ H.a_
            (  [ HP.class_ "text-sm text-muted-foreground hover:text-foreground cursor-pointer"
               , style_ [("touch-action", "manipulation")]
               ]
            ++ linkTo learnURI TBackToLessons )
            [ text "\x2190 All Lessons" ]
        ]
    , -- Title
      H.h1_
        [ HP.class_ "text-lg font-bold text-foreground mb-4" ]
        [ text (tlTitle lesson) ]
    , -- Board + optional eval bar
      H.div_
        [ HP.class_ "flex items-stretch gap-2" ]
        [ if tlShowEvalBar lesson
            then viewEvalBar (tmEvalScore m)
            else text ""
        , viewBoardContainer False False n
            (viewTutorialBoard gs step m)
        ]
    , -- Auto-advance countdown (InfoStep only)
      viewAutoAdvanceBar lesson step m
    , -- Instruction card
      viewInstructionCard lesson step m
    , viewLessonText lesson
    , -- Congrats overlay
      if tmShowCongrats m then viewCongratsOverlay lesson else text ""
    ]

-- | Every step written out, for reading ahead or looking something up.
viewLessonText :: TutorialLesson -> View TutorialModel TutorialAction
viewLessonText lesson =
  H.details_
    [ HP.class_ "club-details club-lesson-text" ]
    [ H.summary_ [] [ text "Read the whole lesson" ]
    , H.ol_ [] [ H.li_ [] (text (tsInstruction s) : [ text (" " <> d) | Just d <- [tsDetail s] ]) | s <- tlSteps lesson ]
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
        MoveStep (Just allowed) _ _ ->
          [ (r, c) | r <- [0..n-1], c <- [0..n-1]
          , let p = pieceAt board (Coords r c)
          , p /= Empty
          , Coords r c `notElem` allowed
          , canControl (tsPlayerSide step) p
          ]
        _ -> []

  in viewPlayBoard gs
    [ SVG.g_ [] (map renderHighlight (tsHighlightSquares step))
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

renderHighlight :: HighlightSquare -> View TutorialModel TutorialAction
renderHighlight (HighlightSquare (Coords r c) style') =
  SVG.rect_
    [ SP.x_ (ms (c * sqSize + 1))
    , SP.y_ (ms (r * sqSize + 1))
    , HP.width_ (ms (sqSize - 2))
    , HP.height_ (ms (sqSize - 2))
    , HP.class_ (case style' of
        PulseHighlight -> "board-hint tutorial-pulse"
        GlowHighlight  -> "board-hint tutorial-glow")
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
              [ key_ (tlId lesson <> "-" <> ms (show (tmStepIndex m)))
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
            [ text (tsInstruction step) ]
        , case tsDetail step of
            Just detail ->
              H.p_
                [ HP.class_ "text-xs text-muted-foreground mt-2" ]
                [ text detail ]
            Nothing -> text ""
        , -- Hint (shown after failures)
          if tmShowHint m
            then case tsHint step of
              Just hint ->
                H.p_
                  [ HP.class_ "text-xs mt-2 italic"
                  , style_ [("color", "var(--piece-king)")]
                  ]
                  [ text hint ]
              Nothing -> text ""
            else text ""
        , -- Buttons
          H.div_
            [ HP.class_ "flex items-center justify-between mt-4" ]
            [ H.div_
                [ HP.class_ "flex gap-2" ]
                [ if tmStepIndex m > 0
                    then H.button_
                      [ HP.class_ "btn btn-outline btn-sm text-foreground"
                      , style_ [("touch-action", "manipulation")]
                      , SVG.onClick TBackStep
                      ]
                      [ text "Back" ]
                    else text ""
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
  let isLastLesson = tlId lesson == tlId (last allLessons)
  in H.div_ []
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
        (if isLastLesson
          then
            [ H.h3_
                [ HP.class_ "text-lg font-bold mb-2" ]
                [ text "Tutorial Complete!" ]
            , H.p_
                [ HP.class_ "text-sm text-muted-foreground mb-4" ]
                [ text "You've finished all the lessons. Time to play!" ]
            , H.div_
                [ HP.class_ "flex gap-2 justify-center" ]
                [ H.button_
                    [ HP.class_ "btn btn-outline btn-sm text-foreground"
                    , style_ [("touch-action", "manipulation")]
                    , SVG.onClick TBackToLessons
                    ]
                    [ text "All Lessons" ]
                , H.a_
                    [ HP.class_ "btn btn-sm bg-primary text-primary-foreground"
                    , style_ [("touch-action", "manipulation")]
                    , HP.href_ "/new-game"
                    ]
                    [ text "Play Now" ]
                ]
            ]
          else
            [ H.h3_
                [ HP.class_ "text-lg font-bold mb-2" ]
                [ text "Lesson Complete!" ]
            , H.p_
                [ HP.class_ "text-sm text-muted-foreground mb-4" ]
                [ text ("You've completed \"" <> tlTitle lesson <> "\".") ]
            , H.div_
                [ HP.class_ "flex gap-2 justify-center" ]
                [ H.button_
                    [ HP.class_ "btn btn-outline btn-sm text-foreground"
                    , style_ [("touch-action", "manipulation")]
                    , SVG.onClick TBackToLessons
                    ]
                    [ text "All Lessons" ]
                , H.button_
                    [ HP.class_ "btn btn-sm bg-primary text-primary-foreground"
                    , style_ [("touch-action", "manipulation")]
                    , SVG.onClick (nextLessonAction lesson)
                    ]
                    [ text "Next Lesson" ]
                ]
            ]
        )
    ]

-- | Get the action to navigate to the next lesson, or back to lesson list.
nextLessonAction :: TutorialLesson -> TutorialAction
nextLessonAction lesson =
  let allIds = map tlId allLessons
      go [] = TBackToLessons
      go [_] = TBackToLessons
      go (x:y:xs)
        | x == tlId lesson = TSelectLesson y
        | otherwise        = go (y:xs)
  in go allIds
