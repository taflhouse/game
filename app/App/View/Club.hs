{-# LANGUAGE OverloadedStrings #-}
-- | Pieces shared by the club-styled pages: section headings, links, the
-- notes on each board, and the site footer.
module App.View.Club
  ( sectionHead
  , navLink
  , roman
  , variantNotes
  , variantGrid
  , viewFooter
  ) where

import Miso
import Miso.String (MisoString, ms)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP
import qualified Miso.Svg as SVG

import Tafl.Board (boardSize)
import Tafl.Game (initialState)
import Tafl.Game.State (GameState(..))
import Tafl.Rules (BoardVariant(..))

import App.Action
import App.Model

sectionHead :: MisoString -> MisoString -> [View model action] -> View model action
sectionHead hid title extra =
  H.div_ [] (H.h2_ [ HP.class_ "club-h2", HP.id_ hid ] [ text title ] : extra)

navLink :: MisoString -> action -> View model action
navLink label action = H.button_ [ HP.class_ "club-link", SVG.onClick action ] [ text label ]

-- | Display name, provenance and a one-line description for each board.
variantNotes :: BoardVariant -> (MisoString, MisoString, MisoString)
variantNotes v = case v of
  Brandubh      -> ("Brandubh", "Ireland", "Quick and sharp; a game over a cup of tea.")
  Tablut        -> ("Tablut", "S\xE1pmi, recorded by Linnaeus, 1732", "The S\xE1mi game that Linnaeus wrote down on his travels.")
  Classic       -> ("Copenhagen", "Modern tournament rules for Hnefatafl", "Shield walls, edge forts and the full 11\xD7\&11 board.")
  Line          -> ("Line", "Alternative opening array", "Same board, a different way of setting out the pieces.")
  Tawlbwrdd     -> ("Tawlbwrdd", "Wales", "The Welsh \x2018throw board\x2019, with a crowded centre.")
  Lewis         -> ("Lewis", "Isle of Lewis, Outer Hebrides", "An island variant with its own defensive shape.")
  Parlett       -> ("Parlett", "Modern design, David Parlett", "More room to manoeuvre; long plans reward patience.")
  DamienWalker  -> ("Damian Walker", "Modern design", "A broad field for those who find 11\xD7\&11 too tight.")
  AleaEvangelii -> ("Alea Evangelii", "Medieval manuscript, Corpus Christi College, Oxford", "The great board, with widened corners for the king.")

roman :: Int -> MisoString
roman i = case i of
  1 -> "I"; 2 -> "II"; 3 -> "III"; 4 -> "IV"; 5 -> "V"
  6 -> "VI"; 7 -> "VII"; 8 -> "VIII"; 9 -> "IX"; 10 -> "X"
  _ -> ms (show i)

-- | "11\xD7\&11" and so on.
variantGrid :: BoardVariant -> MisoString
variantGrid v = n <> "\xD7" <> n
  where n = ms (show (boardSize (gsBoard (initialState v))))

-- ---------------------------------------------------------------------------
-- Footer
-- ---------------------------------------------------------------------------

viewFooter :: Bool -> Bool -> Bool -> View Model Action
viewFooter showLadder hasGames signedIn =
  H.footer_
    [ HP.class_ "club-home club-footer" ]
    [ H.div_ [ HP.class_ "club-footer-about" ]
        [ H.span_ [ HP.class_ "club-footer-brand" ] [ text "Taflhouse" ]
        , H.p_ [] [ text "A home for Hnefatafl players." ]
        ]
    , column "Play"
        [ navLink "New game" GotoConfig
        , navLink "Join by code" GotoJoin
        , navLink "Live games" GotoHome
        ]
    , column "Learn"
        [ navLink "Lessons" GotoLearn
        , navLink "Tips" GotoTips
        , navLink "Boards" GotoBoards
        ]
    , column "Club"
        (  [ navLink "Tournaments" GotoTournaments ]
        ++ [ navLink "Ladder" GotoLadder | showLadder ]
        ++ if signedIn
             then [ navLink "Your games" GotoYourGames | hasGames ]
             else [ navLink "Sign in" GotoSignIn, navLink "Create an account" GotoSignUp ]
        )
    ]
  where
    column title links =
      H.nav_ [ HP.aria_ "label" title ] (H.h3_ [] [ text title ] : links)
