{-# LANGUAGE OverloadedStrings #-}
-- | The Learn section around the lessons: tips and the boards. The lessons
-- themselves are the tutorial component (App.Tutorial.View).
module App.View.Learn
  ( viewLearnNav
  , viewTips
  , viewTip
  , viewBoards
  , viewBoard
  , viewHistory
  ) where

import Data.List (nub, sort)
import Data.Text (Text)
import Miso
import Miso.CSS (style_)
import Miso.String (MisoString, ms, fromMisoString)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP
import qualified Miso.Svg as SVG

import Tafl.Board (Board, Coords(..), MoveAction(..), Piece(..), boardSize, pieceAt)
import Tafl.Game (initialState)
import Tafl.Game.State (GameState(..))
import Tafl.Rules (BoardVariant(..), RuleSet(..))
import Tafl.Guide
import Tafl.Lessons (TutorialLesson(..), tutorialFor, tutorialLessons)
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
    , tab "Boards and rules" GotoBoards (case screen of { BoardsScreen -> True; BoardScreen _ -> True; _ -> False })
    , tab "History" GotoHistory (screen == HistoryScreen)
    ]
  where
    tab label action active =
      H.a_
        ( HP.class_ (if active then "club-tab club-tab-active" else "club-tab") : goto action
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
      [ pageHead "tips-title" "Tips"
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
        [ H.a_
            (HP.class_ "club-list-link" : goto (GotoTip (ms (tipId t))))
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
        [ pageHead "tip-title" "Tip not found"
            [ H.p_ [ HP.class_ "club-subtle" ] [ navLink "See all tips" GotoTips ] ]
        ]
    ]
  Just t ->
    [ H.section_
        [ HP.class_ "club-page" ]
        [ H.p_ [ HP.class_ "club-subtle" ] [ text (tipSummary t) ]
        , viewTipStudy H.h1_ (mTipDemo m) t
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
      [ pageHead "catalogue-title" "Boards"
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
                 ( H.a_ (HP.class_ "club-lesson-link" : goto (GotoBoard v)) [ text name ]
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
              [ H.h1_ [ HP.class_ "club-h2", HP.id_ "board-title" ] [ text name ]
              , H.p_ [ HP.class_ "club-subtle" ] [ text provenance ]
              , H.p_ [ HP.class_ "club-prose" ] [ text sentence ]
              , H.dl_
                  [ HP.class_ "club-facts" ]
                  (concat
                    [ fact "Grid" (variantGrid v)
                    , fact "Attackers" (count Attacker)
                    , fact "Defenders" (count Defender <> " and the king")
                    , fact "The king escapes at" escape
                    ])
              , if null guide
                  then H.p_ [ HP.class_ "club-prose" ] [ text "Played here under the ", navLink "Copenhagen rules" (GotoBoard Classic), text "." ]
                  else text ""
              , H.div_ [ HP.class_ "club-more" ] ([ playButton v ] ++ lessons ++ [ navLink "All boards" GotoBoards ])
              ]
          ]
      ]
  , if null guide then text "" else viewGuide v guide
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
    guide = rulesGuide v
    lessons = [ navLink (boardName (tlVariant l) <> " lessons") (GotoLesson (ms (tlId l)))
              | l <- take 1 (tutorialLessons (tutorialFor v)) ]
    opening = initialState v
    rules = gsRules opening
    start :: Board
    start = gsBoard opening
    escape | edgeEscape rules = "Any edge square"
           | cornerBaseWidth rules > 1 = "A corner, four squares each"
           | otherwise = "A corner"
    n = boardSize start
    count p = ms (show (length [ () | r <- [0 .. n - 1], c <- [0 .. n - 1], pieceAt start (Coords r c) == p ]))
    fact k val = [ H.dt_ [] [ text k ], H.dd_ [] [ text val ] ]
    setup = ClubBoard
      { cbId          = "board"
      , cbSize        = n
      , cbCornerWidth = cornerBaseWidth rules
      , cbTitle       = name <> ", " <> variantGrid v <> ", opening position"
      , cbDesc        = count Attacker <> " attackers around the edges, " <> count Defender <> " defenders around the king in the centre."
      , cbPieces      = boardFromState start
      , cbNow = stillBoard
      , cbLastMove = Nothing
      , cbHighlights  = []
      , cbArrows      = []
      , cbConfetti    = Nothing
      }

-- | The full rules, with the diagrams drawn from "Tafl.Guide".
viewGuide :: BoardVariant -> [Section] -> View Model Action
viewGuide v sections =
  H.section_
    [ HP.class_ "club-page", HP.aria_ "labelledby" "rules-title" ]
    (  [ H.h2_ [ HP.class_ "club-h2", HP.id_ "rules-title" ]
           [ text (if v == Classic then "Rules of Copenhagen Hnefatafl" else "Rules of " <> boardName v) ] ]
    ++ zipWith section [1 :: Int ..] sections
    ++ [ sourceList (rulesSources v) ]
    )
  where
    section i s =
      H.div_ [ HP.class_ "club-rule" ]
        (  [ H.div_ []
               ( H.h3_ [ HP.class_ "club-h3" ] [ text (ms (secTitle s)) ]
               : [ H.p_ [ HP.class_ "club-prose" ] [ text (ms p) ] | p <- secText s ] ) ]
        ++ [ figure i s d | Just d <- [secDiagram s] ]
        )
    figure i s d =
      let gs = diagramState v d
          MoveAction a b = diagramMove v d
      in H.figure_
           [ HP.class_ "club-study-figure" ]
           [ H.div_ [ HP.class_ "club-board-shell club-board-shell-sm" ]
               [ viewClubBoard ClubBoard
                   { cbId          = "rule-" <> ms (show i)
                   , cbSize        = boardSize (gsBoard gs)
                   , cbCornerWidth = cornerBaseWidth (gsRules gs)
                   , cbTitle       = ms (secTitle s)
                   , cbDesc        = ms (dgCaption d)
                   , cbPieces      = boardFromState (gsBoard gs)
                   , cbNow         = stillBoard
                   , cbLastMove    = Nothing
                   , cbHighlights  = []
                   , cbArrows      = [(a, b)]
                   , cbConfetti    = Nothing
                   }
               ]
           , H.figcaption_ [ HP.class_ "club-small club-muted club-rule-caption" ] [ text (ms (dgCaption d)) ]
           ]

sourceList :: [(Text, Text)] -> View Model Action
sourceList sources =
  H.div_ [ HP.class_ "club-rule" ]
    [ H.div_ []
        [ H.h3_ [ HP.class_ "club-h3" ] [ text "Sources" ]
        , H.ul_ [ HP.class_ "club-sources" ]
            [ H.li_ [] [ H.a_ [ HP.class_ "club-link", HP.href_ (ms url) ] [ text (ms name) ] ] | (name, url) <- sources ]
        ]
    ]

-- ---------------------------------------------------------------------------
-- History
-- ---------------------------------------------------------------------------

viewHistory :: Model -> View Model Action
viewHistory m = learnPage m
  [ H.section_
      [ HP.class_ "club-page", HP.aria_ "labelledby" "history-title" ]
      (  [ pageHead "history-title" "The history of Hnefatafl"
             [ H.p_ [ HP.class_ "club-prose" ]
                 [ text "Tafl is a family of board games in which a king and his defenders face a larger force. Hnefatafl is the best known of them." ] ] ]
      ++ map part parts
      ++ [ sourceList sources ]
      )
  ]
  where
    part (title, paragraphs, links) =
      H.div_ [ HP.class_ "club-rule" ]
        [ H.div_ []
            (  [ H.h2_ [ HP.class_ "club-h3" ] [ text title ] ]
            ++ [ H.p_ [ HP.class_ "club-prose" ] [ text p ] | p <- paragraphs ]
            ++ [ H.div_ [ HP.class_ "club-more" ] links | not (null links) ]
            )
        ]
    parts =
      [ ( "Before the Vikings"
        , [ "The Romans played Ludus Latrunculorum, a battle game with captures between two enemy pieces. It may have travelled north and inspired tafl."
          , "Part of a gaming board from about 400 was found in a bog at Vimose, in Denmark. Its grid would suit the Roman game. No find from before the eighth century is certain to be tafl."
          ], [] )
      , ( "The Viking age"
        , [ "Glass playing pieces from Storhaug, in Norway, include a large dark blue one that looks like a king. Norse travellers carried the game to Britain, Ireland, Iceland and Greenland."
          , "Boards came in many sizes. One from Trondheim, made in the twelfth century, has eleven squares along each side."
          ], [] )
      , ( "Brandubh in Ireland"
        , [ "Irish stories describe Brandubh as a contest of five pieces against eight."
          , "A wooden board from around the tenth century was found at Ballinderry in 1932. It has seven holes along each side for pegged pieces, with the centre and corners marked. The National Museum of Ireland looks after it."
          ], [ navLink "Brandubh rules" (GotoBoard Brandubh) ] )
      , ( "England and Wales"
        , [ "Alea Evangelii, played on 19\xD7\&19, is the largest version on record. It survives in a medieval manuscript at Corpus Christi College, Oxford. The text sets the game at the court of King Athelstan, in the tenth century."
          , "Robert ap Ifan described the Welsh game of tawlbwrdd in 1587. His version has 37 pieces on an 11\xD7\&11 board."
          ], [] )
      , ( "Chess takes over"
        , [ "By the end of the Middle Ages, chess had replaced tafl across most of Europe. Printed books helped to settle one set of chess rules. Tafl was already too rare to benefit."
          ], [] )
      , ( "Linnaeus and Tablut"
        , [ "In 1732 the young botanist Carl Linnaeus travelled through Lapland and came across Tablut, a game of the S\xE1mi people. He drew the board and noted the rules in Latin. No other early account is as complete."
          , "James Edward Smith published an English translation in 1811, with errors that lasted for two centuries."
          ], [ navLink "Tablut rules" (GotoBoard Tablut) ] )
      , ( "The revival"
        , [ "Jaques of London based Imperial Contest on Tablut in 1855, with the Crimean War as its theme. During the twentieth century, H. J. R. Murray and other historians tried to reconstruct the older games."
          , "Aage Nielsen, Adam Bartley and Tim Millar published the Copenhagen rules in 2012. They are a modern design for the 11\xD7\&11 board."
          ], [ navLink "Copenhagen rules" (GotoBoard Classic) ] )
      ] :: [(MisoString, [MisoString], [View Model Action])]
    sources =
      [ ("The History of Hnefatafl, Damian Walker", "https://web.archive.org/web/20211208120028/http://tafl.cyningstan.com/page/3/the-history-of-hnefatafl")
      , ("The Ballinderry gaming board, National Museum of Ireland", "https://source.museum.ie/en-IE/Collections-Research/Irish-Antiquities-Division-Collections/Collections-List-(1)/Viking/The-Ballinderry-gaming-board")
      , ("Tablut and Tawlbwrdd, Aage Nielsen", "https://aagenielsen.dk/tablut_summary.php")
      ]
