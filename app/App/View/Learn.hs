{-# LANGUAGE OverloadedStrings #-}
-- | The Learn section around the lessons: tips and the boards. The lessons
-- themselves are the tutorial component (App.Tutorial.View).
module App.View.Learn
  ( viewLearnNav
  , viewTips
  , viewTip
  , viewBoards
  , viewBoard
  ) where

import Data.List (nub, sort)
import Miso
import Miso.CSS (style_)
import Miso.String (MisoString, ms, fromMisoString)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP
import qualified Miso.Svg as SVG

import Tafl.Board (Board, Coords(..), Piece(..), boardSize, pieceAt)
import Tafl.Game (initialState)
import Tafl.Game.State (GameState(..))
import Tafl.Rules (BoardVariant(..))
import Tafl.Tips

import App.Action
import App.Model
import App.View.Club
import App.View.ClubBoard
import App.View.Tip

-- | Lessons, Tips and Boards, shown at the top of each page in the section.
viewLearnNav :: Screen -> View Model Action
viewLearnNav screen =
  H.nav_
    [ HP.class_ "club-tabs", HP.aria_ "label" "Learn" ]
    [ tab "Lessons" GotoLearn (screen == LearnScreen)
    , tab "Tips" GotoTips (case screen of { TipsScreen -> True; TipScreen _ -> True; _ -> False })
    , tab "Boards" GotoBoards (case screen of { BoardsScreen -> True; BoardScreen _ -> True; _ -> False })
    ]
  where
    tab label action active =
      H.button_
        ( [ HP.class_ (if active then "club-tab club-tab-active" else "club-tab"), SVG.onClick action ]
       ++ [ HP.aria_ "current" "page" | active ] )
        [ text label ]

learnPage :: Model -> [View Model Action] -> View Model Action
learnPage m body = H.div_ [ HP.class_ "club-home" ] (viewLearnNav (mScreen m) : body)

published :: Model -> [Tip]
published = publishedTips . fromMisoString . mToday

-- ---------------------------------------------------------------------------
-- Tips
-- ---------------------------------------------------------------------------

viewTips :: Model -> View Model Action
viewTips m = learnPage m
  [ H.section_
      [ HP.class_ "club-page", HP.aria_ "labelledby" "tips-title" ]
      [ sectionHead "tips-title" "Tips"
          [ H.p_ [ HP.class_ "club-subtle" ] [ text "Short positions to study on each board." ] ]
      , H.div_
          [ HP.class_ "club-filter", HP.role_ "group", HP.aria_ "label" "Filter tips by board" ]
          (pill "All boards" Nothing : [ pill (boardName v) (Just v) | v <- boards ])
      , viewTipList True shown
      ]
  ]
  where
    tips = published m
    boards = sort (nub (map tipVariant tips))
    shown = case mTipFilter m of
      Nothing -> tips
      Just v  -> filter ((== v) . tipVariant) tips
    pill label v =
      let active = mTipFilter m == v
      in H.button_
           [ HP.class_ (if active then "club-pill club-pill-active" else "club-pill")
           , HP.aria_ "pressed" (if active then "true" else "false")
           , SVG.onClick (SetTipFilter v)
           ]
           [ text label ]

-- | Rows linking to each tip. The board is left out on a board's own page.
viewTipList :: Bool -> [Tip] -> View Model Action
viewTipList showBoard tips = H.ul_ [ HP.class_ "club-list" ] (map row tips)
  where
    row t =
      H.li_ []
        [ H.button_
            [ HP.class_ "club-list-link", SVG.onClick (GotoTip (ms (tipId t))) ]
            [ H.span_ [ HP.class_ "club-h3" ] [ text (tipTitleMs t) ]
            , H.span_ [ HP.class_ "club-small club-muted" ]
                [ text (if showBoard then tipSummary t else ms (tipIntro t)) ]
            ]
        ]

viewTip :: MisoString -> Model -> View Model Action
viewTip tid m = learnPage m $ case lookupPublishedTip (fromMisoString (mToday m)) (fromMisoString tid) of
  _ | mToday m == "" -> []
  Nothing ->
    [ H.section_
        [ HP.class_ "club-page" ]
        [ sectionHead "tip-title" "Tip not found"
            [ H.p_ [ HP.class_ "club-subtle" ] [ navLink "See all tips" GotoTips ] ]
        ]
    ]
  Just t ->
    [ H.section_
        [ HP.class_ "club-page" ]
        [ H.p_ [ HP.class_ "club-subtle" ] [ text (tipSummary t) ]
        , viewTipStudy (mTipDemo m) t
        , H.div_
            [ HP.class_ "club-more" ]
            [ playButton (tipVariant t)
            , navLink ("About " <> boardName (tipVariant t)) (GotoBoard (tipVariant t))
            , navLink "All tips" GotoTips
            ]
        ]
    ]

-- ---------------------------------------------------------------------------
-- Boards
-- ---------------------------------------------------------------------------

boardName :: BoardVariant -> MisoString
boardName v = let (name, _, _) = variantNotes v in name

playButton :: BoardVariant -> View Model Action
playButton v =
  H.button_
    [ HP.class_ "club-btn club-btn-primary"
    , style_ [("touch-action", "manipulation")]
    , SVG.onClick (PlayVariant v)
    ]
    [ text ("Play " <> boardName v) ]

viewBoards :: Model -> View Model Action
viewBoards m = learnPage m
  [ H.section_
      [ HP.class_ "club-page", HP.aria_ "labelledby" "catalogue-title" ]
      [ sectionHead "catalogue-title" "Boards"
          [ H.p_ [ HP.class_ "club-subtle" ] [ text "Nine variants, from 7\xD7\&7 to 19\xD7\&19." ] ]
      , H.div_
          [ HP.class_ "club-table-wrap" ]
          [ H.table_
              [ HP.class_ "club-table club-catalogue" ]
              [ H.caption_ [ HP.class_ "sr-only" ] [ text "Board variants available on Taflhouse" ]
              , H.thead_ []
                  [ H.tr_ []
                      [ H.th_ [ HP.scope_ "col", HP.class_ "club-col-no" ] [ text "No." ]
                      , H.th_ [ HP.scope_ "col" ] [ text "Board" ]
                      , H.th_ [ HP.scope_ "col" ] [ text "Grid" ]
                      , H.th_ [ HP.scope_ "col", HP.class_ "club-hide-md" ] [ text "Provenance" ]
                      , H.th_ [ HP.scope_ "col", HP.class_ "club-hide-lg" ] [ text "In a sentence" ]
                      , H.th_ [ HP.scope_ "col", HP.class_ "club-right" ] [ H.span_ [ HP.class_ "sr-only" ] [ text "Action" ] ]
                      ]
                  ]
              , H.tbody_ [] (zipWith row [1 ..] [minBound .. maxBound])
              ]
          ]
      ]
  ]
  where
      row :: Int -> BoardVariant -> View Model Action
      row i v =
        let (name, provenance, sentence) = variantNotes v
        in H.tr_
             [ HP.class_ (if v == Classic then "club-row-feature" else "") ]
             [ H.td_ [ HP.class_ "club-numeral" ] [ text (roman i) ]
             , H.th_ [ HP.scope_ "row", HP.class_ "club-board-name" ]
                 ( H.button_ [ HP.class_ "club-lesson-link", SVG.onClick (GotoBoard v) ] [ text name ]
                 : [ H.span_ [ HP.class_ "club-badge" ] [ text "House standard" ] | v == Classic ] )
             , H.td_ [ HP.class_ "club-tabular" ] [ text (variantGrid v) ]
             , H.td_ [ HP.class_ "club-hide-md" ] [ text provenance ]
             , H.td_ [ HP.class_ "club-hide-lg club-muted" ] [ text sentence ]
             , H.td_ [ HP.class_ "club-right" ]
                 [ H.button_
                     [ HP.class_ "club-link"
                     , HP.aria_ "label" ("Play " <> name)
                     , SVG.onClick (PlayVariant v)
                     ]
                     [ text "Play" ]
                 ]
             ]

viewBoard :: BoardVariant -> Model -> View Model Action
viewBoard v m = learnPage m
  [ H.section_
      [ HP.class_ "club-page", HP.aria_ "labelledby" "board-title" ]
      [ H.div_
          [ HP.class_ "club-study" ]
          [ H.figure_
              [ HP.class_ "club-study-figure" ]
              [ H.div_ [ HP.class_ "club-board-shell" ] [ viewClubBoard setup ] ]
          , H.div_
              [ HP.class_ "club-study-text" ]
              [ H.h2_ [ HP.class_ "club-h2", HP.id_ "board-title" ] [ text name ]
              , H.p_ [ HP.class_ "club-subtle" ] [ text provenance ]
              , H.p_ [ HP.class_ "club-prose" ] [ text sentence ]
              , H.dl_
                  [ HP.class_ "club-facts" ]
                  (concat
                    [ fact "Grid" (variantGrid v)
                    , fact "Attackers" (count Attacker)
                    , fact "Defenders" (count Defender <> " and the king")
                    , fact "The king escapes at" (if v == AleaEvangelii then "A corner, four squares each" else "A corner")
                    ])
              , H.div_ [ HP.class_ "club-more" ] [ playButton v, navLink "All boards" GotoBoards ]
              ]
          ]
      ]
  , case filter ((== v) . tipVariant) (published m) of
      [] -> text ""
      tips ->
        H.section_
          [ HP.class_ "club-page", HP.aria_ "labelledby" "board-tips-title" ]
          [ H.h2_ [ HP.class_ "club-h2", HP.id_ "board-tips-title" ] [ text ("Tips for " <> name) ]
          , viewTipList False tips
          ]
  ]
  where
    (name, provenance, sentence) = variantNotes v
    start :: Board
    start = gsBoard (initialState v)
    n = boardSize start
    count p = ms (show (length [ () | r <- [0 .. n - 1], c <- [0 .. n - 1], pieceAt start (Coords r c) == p ]))
    fact k val = [ H.dt_ [] [ text k ], H.dd_ [] [ text val ] ]
    setup = ClubBoard
      { cbId          = "board"
      , cbSize        = n
      , cbCornerWidth = if v == AleaEvangelii then 2 else 1
      , cbTitle       = name <> ", " <> variantGrid v <> ", opening position"
      , cbDesc        = count Attacker <> " attackers around the edges, " <> count Defender <> " defenders around the king in the centre."
      , cbPieces      = boardFromState start
      , cbNow = stillBoard
      , cbLastMove = Nothing
      , cbHighlights  = []
      , cbArrows      = []
      , cbConfetti    = Nothing
      }
