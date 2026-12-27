{-# LANGUAGE OverloadedStrings #-}
module App.View.Ladder (viewLadder) where

import Miso
import Miso.String (ms)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP
import qualified Miso.Svg as SVG

import App.Action
import App.JSON (Profile(..))
import App.Model
import App.View.Club

-- | The top players by rating (/ladder).
viewLadder :: Model -> View Model Action
viewLadder m =
  H.section_
    [ HP.class_ "club-home club-page club-page-narrow", HP.aria_ "labelledby" "ladder-title" ]
    [ sectionHead "ladder-title" "The ladder"
        [ H.p_ [ HP.class_ "club-subtle" ] [ text "The top twenty players by rating." ] ]
    , body
    ]
  where
    me = fmap pUsername (mProfile m)
    body
      | mRankingsLoading m = H.p_ [ HP.class_ "club-subtle club-page-body" ] [ text "Loading the ladder\x2026" ]
      | null (mRankings m) = H.p_ [ HP.class_ "club-subtle club-page-body" ] [ text "No rated games have been played yet." ]
      | otherwise =
          H.table_
            [ HP.class_ "club-table club-ladder-table club-page-body" ]
            [ H.caption_ [ HP.class_ "sr-only" ] [ text "Top players by rating" ]
            , H.thead_ []
                [ H.tr_ []
                    [ H.th_ [ HP.scope_ "col" ] [ text "#" ]
                    , H.th_ [ HP.scope_ "col" ] [ text "Player" ]
                    , H.th_ [ HP.scope_ "col", HP.class_ "club-right" ] [ text "Rating" ]
                    ]
                ]
            , H.tbody_ [] (zipWith ladderRow [1 :: Int ..] (mRankings m))
            ]
    ladderRow rank p =
      H.tr_
        [ HP.class_ (if me == Just (pUsername p) then "club-clickable club-row-me" else "club-clickable")
        , SVG.onClick (GotoPlayer (pUsername p))
        ]
        [ H.td_ [ HP.class_ "club-tabular club-muted" ] [ text (ms (show rank)) ]
        , H.th_ [ HP.scope_ "row" ] [ text (pUsername p) ]
        , H.td_ [ HP.class_ "club-tabular club-right" ] [ text (ms (show (round (pRating p) :: Int))) ]
        ]

