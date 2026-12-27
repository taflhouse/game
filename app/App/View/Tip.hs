{-# LANGUAGE OverloadedStrings #-}
-- | A tip's board and annotated line, used on the home page and on the tip's
-- own page. The tips themselves are data in Tafl.Tips.
module App.View.Tip
  ( viewTipStudy
  , tipSummary
  , tipTitleMs
  ) where

import Data.List (intersperse)
import Miso
import Miso.String (MisoString, ms)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP

import Tafl.Board (Coords(..), MoveAction(..), Side(..), boardSize)
import Tafl.Rules (BoardVariant(..))
import Tafl.Tips

import App.View.Club (variantGrid, variantNotes)
import App.View.ClubBoard

tipTitleMs :: Tip -> MisoString
tipTitleMs = ms . tipTitle

sideName :: Side -> MisoString
sideName AttackerSide = "Attackers"
sideName DefenderSide = "Defenders"

-- | "Brandubh, 7x7. Defenders to move and win in two."
tipSummary :: Tip -> MisoString
tipSummary t =
  name <> ", " <> variantGrid (tipVariant t) <> " \xB7 "
    <> sideName (tipSide t) <> " to move and " <> ms (tipTask t)
  where (name, _, _) = variantNotes (tipVariant t)

viewTipStudy :: Tip -> View model action
viewTipStudy t =
  H.div_
    [ HP.class_ "club-study" ]
    [ H.figure_
        [ HP.class_ "club-study-figure" ]
        [ H.div_ [ HP.class_ "club-board-shell club-board-shell-sm" ] [ viewClubBoard board ] ]
    , H.article_
        [ HP.class_ "club-study-text", HP.aria_ "labelledby" titleId ]
        [ H.h3_ [ HP.class_ "club-h3 club-italic", HP.id_ titleId ] [ text (tipTitleMs t) ]
        , H.p_ [ HP.class_ "club-prose club-dropcap" ] [ text (ms (tipIntro t)) ]
        , H.ol_ [ HP.class_ "club-moves" ] (zipWith move [0 :: Int ..] (tipLine t))
        , H.details_
            [ HP.class_ "club-details" ]
            [ H.summary_ [] [ text (ms (tipQuestion t)) ]
            , H.p_ [] [ text (ms (tipAnswer t)) ]
            ]
        ]
    ]
  where
    titleId = "tip-" <> ms (tipId t)
    n = boardSize (tipBoard t)
    moves = tipMoves t

    -- The side to move plays on even indices, its opponent on odd ones.
    move i (a, b, note) =
      let own = even i
          num = ms (show (i `div` 2 + 1)) <> (if own then "." else "\x2026")
      in H.li_ []
           [ H.span_ [ HP.class_ "club-move-n" ] [ text num ]
           , H.span_
               [ HP.class_ (if own then "club-mono club-move-san club-strong" else "club-mono club-move-san") ]
               [ text (ms a <> "\x2013" <> ms b) ]
           , H.span_ [ HP.class_ "club-move-note" ] [ text (ms note) ]
           ]

    board = ClubBoard
      { cbId          = titleId <> "-board"
      , cbSize        = n
      , cbCornerWidth = if tipVariant t == AleaEvangelii then 2 else 1
      , cbTitle       = tipSummary t
      , cbDesc        = "King on " <> ms (tipKing t) <> ". Defenders on " <> list (tipDefenders t)
                        <> ". Attackers on " <> list (tipAttackers t) <> "."
      , cbPieces      = boardFromState (tipBoard t)
      , cbHighlights  = []
      , cbArrow       = case moves of
          MoveAction a b : _ -> Just (a, b)
          []                 -> Nothing
      }
    list = mconcat . intersperse ", " . map ms
