{-# LANGUAGE OverloadedStrings #-}
-- | Pieces shared by the club-styled pages: section headings, links, the
-- notes on each board, the logo mark, and the site footer.
module App.View.Club
  ( pageHead
  , sectionHead
  , linkTo
  , goto
  , navLink
  , playerButtons
  , variantNotes
  , variantGrid
  , countPieces
  , openingBoard
  , brandLogo
  , viewFooter
  ) where

import Miso
import Miso.String (MisoString, ms)
import Miso.CSS (style_)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP
import qualified Miso.Svg as SVG
import qualified Miso.Svg.Property as SP

import Tafl.Board (Piece(..), boardSize)
import Tafl.Game (initialState)
import Tafl.Game.State (GameState(..))
import Tafl.Rules (BoardVariant(..), RuleSet(..))

import App.Action
import App.Model
import App.Route
import App.View.ClubBoard

-- | The page's own heading. There is one per page.
pageHead :: MisoString -> MisoString -> [View model action] -> View model action
pageHead hid title extra =
  H.div_ [] (H.h1_ [ HP.class_ "club-h2", HP.id_ hid ] [ text title ] : extra)

sectionHead :: MisoString -> MisoString -> [View model action] -> View model action
sectionHead hid title extra =
  H.div_ [] (H.h2_ [ HP.class_ "club-h2", HP.id_ hid ] [ text title ] : extra)

-- | Attributes for an @a@ that opens a page of the app. A plain click runs the
-- action without a reload. Search engines, new tabs and a page whose app hasn't
-- loaded yet use the address (see the click listener in static/index.js).
linkTo :: URI -> action -> [Attribute action]
linkTo uri action =
  [ HP.href_ (prettyURI uri), HP.data_ "app-link" "", SVG.onClick action ]

-- | 'linkTo' for the actions that open a page.
goto :: Action -> [Attribute Action]
goto action = maybe [ SVG.onClick action ] (`linkTo` action) $ case action of
  GotoHome        -> Just homeURI
  GotoConfig      -> Just configURI
  GotoJoin        -> Just joinBareURI
  GotoLearn       -> Just learnURI
  GotoTips        -> Just tipsURI
  GotoLesson lid  -> Just (learnLessonURI lid)
  GotoTip tid     -> Just (tipURI tid)
  GotoBoards      -> Just boardsURI
  GotoBoard v     -> Just (boardURI v)
  GotoHistory     -> Just historyURI
  GotoTournaments -> Just tournamentsURI
  GotoLadder      -> Just ladderURI
  GotoYourGames   -> Just yourGamesURI
  GotoSignIn      -> Just signInURI
  GotoSignUp      -> Just signUpURI
  _               -> Nothing

navLink :: MisoString -> Action -> View Model Action
navLink label action = H.a_ (HP.class_ "club-link" : goto action) [ text label ]

-- | Play or pause, and restart, for a board that plays its own moves. The name
-- ("the game", "the moves") goes into the buttons' labels.
playerButtons :: MisoString -> Bool -> action -> action -> View model action
playerButtons what playing toggle restart =
  H.div_ [ HP.class_ "club-player" ]
    [ button (if playing then "Pause " <> what else "Play " <> what) toggle
        (if playing
           then [ SVG.path_ [ SP.d_ "M7 5h3v14H7zM14 5h3v14h-3z", SP.fill_ "currentColor", SP.stroke_ "none" ] ]
           else [ SVG.path_ [ SP.d_ "M7 4.5v15l12-7.5z", SP.fill_ "currentColor", SP.stroke_ "none" ] ])
    , button "Back to the start" restart
        [ SVG.path_ [ SP.d_ "M3 12a9 9 0 1 0 9-9 9.75 9.75 0 0 0-6.74 2.74L3 8" ]
        , SVG.path_ [ SP.d_ "M3 3v5h5" ] ]
    ]
  where
    button label action icon =
      H.button_
        [ HP.class_ "club-player-btn", HP.type_ "button"
        , HP.aria_ "label" label, HP.title_ label
        , style_ [("touch-action", "manipulation")]
        , SVG.onClick action
        ]
        [ SVG.svg_
            [ SP.viewBox_ "0 0 24 24", HP.aria_ "hidden" "true", SP.fill_ "none"
            , SP.stroke_ "currentColor", SP.strokeWidth_ "2", SP.strokeLinecap_ "round", SP.strokeLinejoin_ "round" ]
            icon ]

-- | Display name, provenance and a one-line description for each board.
variantNotes :: BoardVariant -> (MisoString, MisoString, MisoString)
variantNotes v = case v of
  Brandubh      -> ("Brandubh", "Ireland", "A quick, sharp game to play over a cup of tea.")
  Tablut        -> ("Tablut", "Recorded by Linnaeus, 1732", "The game that Linnaeus described on his travels in Lapland.")
  Classic       -> ("Copenhagen", "Modern tournament rules for Hnefatafl", "Shield walls, edge forts and the full 11\xD7\&11 board.")
  Line          -> ("Line", "Alternative opening array", "The Copenhagen board with a different opening layout.")
  Tawlbwrdd     -> ("Tawlbwrdd", "Wales", "The Welsh \x2018throw board\x2019, with a crowded centre.")
  Lewis         -> ("Lewis", "Isle of Lewis, Outer Hebrides", "An island variant with its own defensive shape.")
  Parlett       -> ("Parlett", "Modern design, David Parlett", "A wide board that rewards patient plans.")
  DamienWalker  -> ("Damian Walker", "Modern design", "A broad field for those who find 11\xD7\&11 too tight.")
  AleaEvangelii -> ("Alea Evangelii", "Medieval manuscript, Corpus Christi College, Oxford", "The great board, with widened corners for the king.")

-- | "11\xD7\&11" and so on.
variantGrid :: BoardVariant -> MisoString
variantGrid v = n <> "\xD7" <> n
  where n = ms (show (boardSize (gsBoard (initialState v))))

-- | Logo mark: a bordered board, the cross of the original logo as one
-- solid shape, and the king at its centre. Coloured by the
-- .brand-mark rules. The favicons in static/ are the same drawing.
brandLogo :: View Model Action
brandLogo =
  SVG.svg_
    [ HP.class_ "brand-mark"
    , SP.viewBox_ "0 0 32 32"
    , HP.aria_ "hidden" "true"
    ]
    (  [ SVG.rect_
           [ HP.class_ "brand-mark-board"
           , SP.x_ "1.33", SP.y_ "1.33", HP.width_ "29.34", HP.height_ "29.34", SP.rx_ "2.67"
           ]
       ]
    ++ [ SVG.rect_ [ HP.class_ "brand-mark-cross", SP.x_ x, SP.y_ y, HP.width_ w, HP.height_ h ]
       | (x, y, w, h) <- cross
       ]
    ++ [ SVG.circle_ [ HP.class_ "brand-mark-king", SP.cx_ "16", SP.cy_ "16", SP.r_ "3.25" ] ]
    )
  where
    cross :: [(MisoString, MisoString, MisoString, MisoString)]
    cross =
      [ ("14", "5", "4", "22")   -- upright
      , ("5", "14", "22", "4")   -- crossbar
      , ("11", "5", "10", "3")   -- the four ends
      , ("11", "24", "10", "3")
      , ("5", "11", "3", "10")
      , ("24", "11", "3", "10")
      ]

-- ---------------------------------------------------------------------------
-- Footer
-- ---------------------------------------------------------------------------

viewFooter :: Bool -> Bool -> Bool -> View Model Action
viewFooter showLadder hasGames signedIn =
  H.footer_
    [ HP.class_ "club-home club-footer" ]
    [ H.div_ [ HP.class_ "club-footer-about" ]
        [ H.span_ [ HP.class_ "club-footer-brand" ] [ brandLogo, text "Taflhouse" ]
        , H.p_ [] [ text "A home for tafl players." ]
        ]
    , column "Play"
        [ navLink "New game" GotoConfig
        , navLink "Join by code" GotoJoin
        , navLink "Live games" GotoHome
        ]
    , column "Learn"
        [ navLink "Tutorials" GotoLearn
        , navLink "Tips" GotoTips
        , navLink "Boards and rules" GotoBoards
        , navLink "History" GotoHistory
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

countPieces :: BoardVariant -> Piece -> MisoString
countPieces v p = ms (show (length (filter ((== p) . snd) (boardFromState (gsBoard (initialState v))))))

-- | A board at the start of a game. The id must be unique on the page.
openingBoard :: MisoString -> BoardVariant -> ClubBoard
openingBoard i v = ClubBoard
  { cbId          = i
  , cbSize        = boardSize (gsBoard start)
  , cbCornerWidth = cornerBaseWidth (gsRules start)
  , cbTitle       = name <> ", " <> variantGrid v <> ", opening position"
  , cbDesc        = countPieces v Attacker <> " attackers around the edges, " <> countPieces v Defender <> " defenders around the king in the centre."
  , cbPieces      = boardFromState (gsBoard start)
  , cbNow         = stillBoard
  , cbLastMove    = Nothing
  , cbHighlights  = []
  , cbArrows      = []
  , cbConfetti    = Nothing
  }
  where
    start = initialState v
    (name, _, _) = variantNotes v
