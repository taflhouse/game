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

import Tafl.Board (MoveAction(..), Piece(..), boardSize)
import Tafl.Game (initialState)
import Tafl.Game.State (GameState(..))
import Tafl.Rules (BoardVariant(..), RuleSet(..), variantSlug)
import Tafl.Guide
import Tafl.Lessons (TutorialLesson(..), escapeSquares, tutorialFor, tutorialLessons)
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
    [ tab "Tutorials" GotoLearn (screen == LearnScreen)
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
          [ H.p_ [ HP.class_ "club-subtle" ]
              [ text "Boards from 7\xD7\&7 to 19\xD7\&19. Green squares show where the king escapes." ] ]
      , H.ul_ [ HP.class_ "club-gallery" ] (map card [minBound .. maxBound])
      ]
  ]
  where
    card v =
      let (name, _, sentence) = variantNotes v
      in H.li_
           [ HP.class_ "club-gallery-card" ]
           [ H.div_ [ HP.class_ "club-board-shell" ]
               [ viewClubBoard (openingBoard ("board-" <> ms (variantSlug v)) v) { cbHighlights = escapeSquares v } ]
           , H.h2_ [ HP.class_ "club-h3" ]
               [ H.a_ (HP.class_ "club-gallery-link" : goto (GotoBoard v)) [ text name ] ]
           , H.p_ [ HP.class_ "club-small club-muted" ] [ text sentence ]
           , H.dl_ [ HP.class_ "club-facts" ] (boardFacts v)
           , H.button_
               [ HP.class_ "club-link"
               , HP.aria_ "label" ("Play " <> name)
               , SVG.onClick (PlayVariant v)
               ]
               [ text "Play" ]
           ]

-- | What sets a board apart, read from the engine.
boardFacts :: BoardVariant -> [View Model Action]
boardFacts v = concat
  [ fact "Grid" (variantGrid v)
  , fact "Attackers" (countPieces v Attacker)
  , fact "Defenders" (countPieces v Defender <> " and the king")
  , fact "The king escapes at" escape
  , fact "In the open he falls to" (if attackerCountToCapture rules == 2 then "Two attackers" else "Four attackers")
  ]
  where
    rules = gsRules (initialState v)
    escape | edgeEscape rules = "Any edge square"
           | cornerBaseWidth rules > 1 = "A corner, four squares each"
           | otherwise = "A corner"
    fact k val = [ H.dt_ [] [ text k ], H.dd_ [] [ text val ] ]

viewBoard :: BoardVariant -> Model -> View Model Action
viewBoard v m = learnPage m
  [ H.section_
      [ HP.class_ "club-page", HP.aria_ "labelledby" "board-title" ]
      [ H.div_
          [ HP.class_ "club-study" ]
          [ H.figure_
              [ HP.class_ "club-study-figure" ]
              [ H.div_ [ HP.class_ "club-board-shell" ] [ viewClubBoard (openingBoard "board" v) ] ]
          , H.div_
              [ HP.class_ "club-study-text" ]
              [ H.h1_ [ HP.class_ "club-h2", HP.id_ "board-title" ] [ text name ]
              , H.p_ [ HP.class_ "club-subtle" ] [ text provenance ]
              , H.p_ [ HP.class_ "club-prose" ] [ text sentence ]
              , H.dl_ [ HP.class_ "club-facts" ] (boardFacts v)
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
    lessons = [ navLink (boardName (tlVariant l) <> " tutorial") (GotoLesson (ms (tlId l)))
              | l <- take 1 (tutorialLessons (tutorialFor v)) ]

-- | The full rules, with the diagrams drawn from "Tafl.Guide".
viewGuide :: BoardVariant -> [Section] -> View Model Action
viewGuide v sections =
  H.section_
    [ HP.class_ "club-page", HP.aria_ "labelledby" "rules-title" ]
    (  [ H.h2_ [ HP.class_ "club-h2", HP.id_ "rules-title" ]
           [ text (if v == Classic then "Rules of Copenhagen Hnefatafl" else "Rules of " <> boardName v) ] ]
    ++ zipWith section [1 :: Int ..] sections
    ++ [ H.div_ [ HP.class_ "club-more" ] [ navLink "How the Tablut rules were recovered" GotoHistory ] | v == Tablut ]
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
      (  [ pageHead "history-title" "The history of tafl"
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
      [ ( "The Viking age"
        , [ "Gaming pieces of whale bone became common in Scandinavia after about 550. At Skamby, in Sweden, mourners left 23 made of amber on a ninth-century boat grave."
          , "Gaming pieces of glass and amber were buried with a ship at Storhaug, in Norway. Norse travellers carried the game to Britain, Ireland, Iceland and Greenland."
          , "Boards came in many sizes. Part of one from Trondheim, made in the early twelfth century, has eleven squares along each side."
          , "A blue glass piece topped with white beads was found on Lindisfarne in 2019. Archaeologists think it was a king."
          ], [] )
      , ( "Tafl in Norse poetry"
        , [ "In the poem V\xF6\&lusp\xE1, the gods play a board game while the world is young. After Ragnar\xF6\&k, their golden game is found again in the grass. Many scholars date the verses to around the year 1000."
          , "R\xED\&gs\xFE\&ula tells of a nobleman\x2019s sons who learn swimming and tafl."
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
        , [ "In 1732 the young botanist Carl Linnaeus travelled through Lapland and came across a game called Tablut. He drew the board and described the play in Latin, with some gaps. No other early account is as complete."
          , "In his notes, two enemies capture the king in the open like any other piece. His examples of an escape all end at the edge of the board."
          ], [ navLink "Tablut rules" (GotoBoard Tablut) ] )
      , ( "A mistake in translation"
        , [ "James Edward Smith published the notes in English in 1811. His translation says a king caught between two enemies is safe, the opposite of what Linnaeus wrote."
          , "A king that hard to capture wins too often. Later designers tried to restore the balance, and many new versions followed."
          ], [] )
      , ( "The revival"
        , [ "Jaques of London based Imperial Contest on Tablut in 1855, with the Crimean War as its theme. During the twentieth century, H. J. R. Murray and other historians tried to reconstruct the older games."
          , "A Danish reconstruction from 1992 sent the king to a corner. A Swedish computer game later used the same goal on a 9\xD7\&9 board."
          ], [] )
      , ( "Back to the Latin"
        , [ "Between 2010 and 2013, John Ashton, Nicolas Cartier, Jonas L\xF6\&\xF6\&f and Olli Salmi worked from what Linnaeus first wrote. Aage Nielsen compared translations and tried the rules in test tournaments."
          , "Taflhouse plays Tablut by the rules they recovered. The king escapes at any edge square, and two attackers can capture him in the open."
          ], [] )
      , ( "The Copenhagen rules"
        , [ "Aage Nielsen, Adam Bartley and Tim Millar published these rules in 2012 for the 11\xD7\&11 board. The king escapes at a corner and falls to four attackers."
          ], [ navLink "Copenhagen rules" (GotoBoard Classic) ] )
      ] :: [(MisoString, [MisoString], [View Model Action])]
    sources =
      [ ("Games and entertainment, National Museum of Denmark", "https://en.natmus.dk/historical-knowledge/denmark/prehistoric-period-until-1050-ad/the-viking-age/the-people/games-and-entertainment/")
      , ("Whalebone gaming pieces, European Journal of Archaeology", "https://www.cambridge.org/core/product/515D14560842059062B73DFD0C9E83B5/core-reader")
      , ("The boat grave at Skamby, Antiquity", "https://www.cambridge.org/core/product/818743B5B3E4B1868E5F9848EC652A2E/core-reader")
      , ("The Storhaug ship grave, AmS-Skrifter", "https://journals.uis.no/index.php/AmS-Skrifter/article/view/749")
      , ("Boards from Trondheim and Wales, Neil Peterson", "https://darkcompany.ca/articles/tafl.php")
      , ("The glass king from Lindisfarne, DigVentures", "https://digventures.com/2020/02/stunning-1200-year-old-glass-king-gaming-piece-found-on-lindisfarne/")
      , ("V\xF6\&lusp\xE1 in Old Norse", "https://heimskringla.no/wiki/V%C3%B6lusp%C3%A1")
      , ("R\xED\&gs\xFE\&ula in Old Norse", "https://heimskringla.no/wiki/R%C3%ADgs%C3%BEula")
      , ("Early Eddic poetry, Mikael Males", "https://books.openedition.org/puc/42199")
      , ("The Ballinderry gaming board, National Museum of Ireland", "https://source.museum.ie/en-IE/Collections-Research/Irish-Antiquities-Division-Collections/Collections-List-(1)/Viking/The-Ballinderry-gaming-board")
      , ("Tablut in Linnaeus\x2019 original Latin, Damian Walker", "https://web.archive.org/web/20220129021435/http://tafl.cyningstan.com/page/642/tablut-in-linnaeus-original-latin")
      , ("Tablut: the first English translation, Damian Walker", "https://web.archive.org/web/20220129021435/http://tafl.cyningstan.com/page/91/tablut-the-first-english-translation")
      , ("Imperial Contest, Damian Walker", "http://tafl.cyningstan.com/page/1331/imperial-contest")
      , ("Tablut summary, Aage Nielsen", "https://aagenielsen.dk/tablut_summary.php")
      ]
