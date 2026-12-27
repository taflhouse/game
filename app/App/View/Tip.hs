{-# LANGUAGE OverloadedStrings #-}
-- | A tip's board and annotated line, used on the home page and on the tip's
-- own page. The tips themselves are data in Tafl.Tips.
module App.View.Tip
  ( viewTipStudy
  , tipSummary
  , tipTitleMs
  ) where

import Data.List (intersperse)
import Miso hiding ((!!))
import Miso.CSS (style_)
import Miso.String (MisoString, ms)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP
import qualified Miso.Svg as SVG

import Tafl.Board (Coords(..), MoveAction(..), Piece(..), Side(..), boardSize, pieceAt)
import Tafl.Game (act)
import Tafl.Game.State (GameState(..))
import Tafl.Rules (BoardVariant(..))
import Tafl.Tips

import App.Action
import App.Model (Model, TipDemo(..))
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

-- | Where each piece stands after some moves of a line, by the square it
-- started on, and whether it is still on the board.
piecesAfter :: GameState -> [MoveAction] -> Coords -> (Coords, Bool)
piecesAfter gs0 moves start = snd (foldl step (gs0, (start, True)) moves)
  where
    step (gs, (sq, onBoard)) m@(MoveAction a b) =
      let gs' = act gs m
          sq' = if onBoard && sq == a then b else sq
      in (gs', (sq', onBoard && pieceAt (gsBoard gs') sq' /= Empty))

viewTipStudy :: TipDemo -> Tip -> View Model Action
viewTipStudy demo t =
  H.div_
    [ HP.class_ "club-study" ]
    [ H.figure_
        [ HP.class_ "club-study-figure" ]
        [ H.div_ [ HP.class_ "club-board-shell club-board-shell-sm" ] [ viewClubBoard board ]
        , H.div_
            [ HP.class_ "club-study-play" ]
            [ H.button_
                [ HP.class_ "club-btn club-btn-outline"
                , HP.type_ "button"
                , style_ [("touch-action", "manipulation")]
                , SVG.onClick (if step == 0 then PlayTip tid total else ShowTipStep tid 0)
                ]
                [ text (if step > 0 then "Back to the start"
                        else if total == 1 then "Watch the move" else "Watch the moves") ]
            ]
        ]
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
    tid = ms (tipId t)
    total = length moves
    step = if tdTip demo == tid then tdStep demo else 0
    squares (MoveAction a b) = (a, b)

    -- The side to move plays on even indices, its opponent on odd ones.
    move i (a, b, note) =
      let own = even i
          num = ms (show (i `div` 2 + 1)) <> (if own then "." else "\x2026")
          current = step == i + 1
      in H.li_ []
         [ H.button_
           (  [ HP.class_ (if current then "club-move club-move-current" else "club-move")
              , HP.type_ "button"
              , style_ [("touch-action", "manipulation")]
              , SVG.onClick (ShowTipStep tid (i + 1))
              ]
           ++ [ HP.aria_ "current" "step" | current ]
           )
           [ H.span_ [ HP.class_ "club-move-n" ] [ text num ]
           , H.span_
               [ HP.class_ (if own then "club-mono club-move-san club-strong" else "club-mono club-move-san") ]
               [ text (ms a <> "\x2013" <> ms b) ]
           , H.span_ [ HP.class_ "club-move-note" ] [ text (ms note) ]
           ]
         ]

    board = ClubBoard
      { cbId          = titleId <> "-board"
      , cbSize        = n
      , cbCornerWidth = if tipVariant t == AleaEvangelii then 2 else 1
      , cbTitle       = tipSummary t
      , cbDesc        = "King on " <> ms (tipKing t) <> ". Defenders on " <> list (tipDefenders t)
                        <> ". Attackers on " <> list (tipAttackers t) <> "."
      , cbPieces      = boardFromState (tipBoard t)
      , cbNow         = piecesAfter (tipState t) (take step moves)
      , cbLastMove    = if step == 0 then Nothing else Just (squares (moves !! (step - 1)))
      , cbHighlights  = []
      , cbArrow       = case drop step moves of
          next : _ -> Just (squares next)
          []       -> Nothing
      }
    list = mconcat . intersperse ", " . map ms
