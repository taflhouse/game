{-# LANGUAGE OverloadedStrings #-}
module App.View.Lounge (viewLounge) where

import Data.List (nub)
import qualified Data.Map.Strict as Map
import Miso hiding ((!!))
import Miso.CSS (style_)
import Miso.String (MisoString, ms, fromMisoString)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP
import qualified Miso.Svg as SVG

import Supabase.Miso.Auth (Session(..), User(..))

import Tafl.Board (Piece(..), Board, Coords(..), MoveAction(..), boardSize, pieceAt)
import Tafl.Game (initialState, initialStateFor, act)
import Tafl.Game.State (GameState(..), GameResult(..))
import Tafl.Rules (BoardVariant(..), RuleSet(..), variantDefaultRules)
import Tafl.Showcase (Frame(..), showcaseFrames, showcaseVariant)
import Tafl.Tips (Tip, publishedTips)

import App.JSON (GameRow(..))
import App.Model
import App.Action
import App.Route (variantSlugMs, variantName, lookupVariant)
import App.View.Club
import App.View.ClubBoard
import App.View.Tip

-- ---------------------------------------------------------------------------
-- Home screen
--
-- Laid out after the C1 "club with a Norse undertone" design
-- (docs/designs/landing/c1-norse-club/index.html), cut down to a way into a
-- game, the games being played now, and the newest tip. Everything else has
-- its own page: see App.View.Learn, App.View.Ladder and App.View.Tournament.
-- ---------------------------------------------------------------------------

viewLounge :: Model -> View Model Action
viewLounge m =
  H.div_
    [ HP.class_ "club-home" ]
    (  [ viewHero m ]
    ++ [ viewTables m | not (mLoungeLoading m), not (null allGames) ]
    ++ concat [ [ viewPlaitDivider "plait-1", viewStudy (mTipDemo m) t ]
              | t : _ <- [publishedTips (fromMisoString (mToday m))] ]
    )
  where
    allGames = loungeOpenGames m ++ mLoungeLive m

-- | Open games, less the current user's own waiting games.
loungeOpenGames :: Model -> [GameRow]
loungeOpenGames m = filter (not . isOwnGame mUid) (mLoungeOpen m)
  where mUid = fmap (userId . sessionUser) (mSession m)

-- | Check if a game row belongs to the current user.
isOwnGame :: Maybe MisoString -> GameRow -> Bool
isOwnGame Nothing _ = False
isOwnGame (Just uid) gr =
  grwAttackerId gr == Just uid || grwDefenderId gr == Just uid

-- ---------------------------------------------------------------------------
-- Hero
-- ---------------------------------------------------------------------------

viewHero :: Model -> View Model Action
viewHero m =
  H.section_
    [ HP.class_ "club-hero", HP.aria_ "labelledby" "hero-title" ]
    [ H.div_
        [ HP.class_ "club-hero-copy" ]
        (  [ H.h1_
               [ HP.class_ "club-hero-title", HP.id_ "hero-title" ]
               [ text "Play tafl online" ]
           , H.p_
               [ HP.class_ "club-hero-lede" ]
               [ text "Play tafl, one of the oldest board games of northern Europe. Take on live opponents or a game engine, and watch matches as they happen." ]
           , H.div_
               [ HP.class_ "club-hero-actions" ]
               [ H.button_
                   [ HP.class_ "club-btn club-btn-primary club-btn-lg"
                   , style_ [("touch-action", "manipulation")]
                   , SVG.onClick GotoConfig
                   ]
                   [ text "New game" ]
               , H.div_ [ HP.class_ "club-or" ] [ H.span_ [] [ text "or join a table" ] ]
               , H.form_
                   [ HP.class_ "club-join", H.onSubmit SubmitHomeCode ]
                   [ H.label_ [ HP.for_ "home-invite-code", HP.class_ "club-label" ] [ text "Invite code" ]
                   , H.div_
                       [ HP.class_ "club-join-row" ]
                       [ H.input_
                           [ HP.id_ "home-invite-code"
                           , HP.class_ "club-input club-input-code"
                           , HP.type_ "text"
                           , HP.placeholder_ "3f9a1c7e"
                           , HP.autocomplete_ False
                           , HP.value_ (mHomeCodeInput m)
                           , H.onInput SetHomeCodeInput
                           ]
                       , H.button_
                           [ HP.class_ "club-btn club-btn-outline"
                           , HP.type_ "submit"
                           , style_ [("touch-action", "manipulation")]
                           ]
                           [ text "Join" ]
                       ]
                   ]
               ]
           ]
        ++ [ H.p_
               [ HP.class_ "club-hero-note" ]
               [ text "No account needed to play. Sign in for ratings and a game log." ]
           | mSession m == Nothing ]
        )
    , H.figure_
        [ HP.class_ "club-hero-figure" ]
        [ H.div_ [ HP.class_ "club-board-shell" ] [ viewClubBoard heroBoard ]
        , H.div_
            [ HP.class_ "club-study-play" ]
            [ playerButtons "the game" (hdPlaying demo) (PlayHero (not (hdPlaying demo))) RestartHero
            ]
        , H.figcaption_ [ HP.class_ "club-small club-muted club-rule-caption" ]
            [ text "Tablut: the king escapes at any edge square." ]
        ]
    ]
  where
    demo = mHeroDemo m
    start = gsBoard (initialState showcaseVariant)
    frame = showcaseFrames !! hdStep demo
    ended = finished (gsResult (frState frame))
    lastMove = fmap (\(MoveAction a b) -> (a, b)) (gsLastAction (frState frame))
    pieces = boardFromState start
    heroBoard = ClubBoard
      { cbId         = "hb"
      , cbSize       = boardSize start
      , cbCornerWidth = cornerBaseWidth (variantDefaultRules showcaseVariant)
      , cbTitle      = "A short game of Tablut, 9 by 9"
      , cbDesc       = "Sixteen ebony attackers stand in T-shaped groups on the middle of each edge. Eight bone defenders form a cross around the king on the central throne, e5. The attackers take two pieces and block the king's way to g9. He escapes to the edge at g1."
      , cbPieces     = pieces
      , cbNow        = \sq -> Map.findWithDefault (sq, True) sq (frPieces frame)
      , cbLastMove   = lastMove
      , cbHighlights = []
      , cbArrows     = frArrows frame
      , cbConfetti   = if ended then snd <$> lastMove else Nothing
      }

-- ---------------------------------------------------------------------------
-- The newest tip
-- ---------------------------------------------------------------------------

viewStudy :: TipDemo -> Tip -> View Model Action
viewStudy demo t =
  H.section_
    [ HP.class_ "club-section", HP.id_ "study", HP.aria_ "labelledby" "study-title" ]
    [ sectionHead "study-title" "A position to study"
        [ H.p_ [ HP.class_ "club-subtle" ] [ text (tipSummary t) ] ]
    , viewTipStudy H.h3_ demo t
    , H.div_
        [ HP.class_ "club-more" ]
        [ navLink "More tips" GotoTips
        , navLink "Start the tutorial" GotoLearn
        ]
    ]

-- ---------------------------------------------------------------------------
-- At the tables: the live lounge
-- ---------------------------------------------------------------------------

viewTables :: Model -> View Model Action
viewTables m =
  H.section_
    [ HP.class_ "club-section club-tables", HP.aria_ "label" "Games at the tables" ]
    (  [ viewFilterPills (mLoungeFilter m) allGames ]
    ++ [ viewGameSection True  "LIVE GAMES" filteredLive viewLiveCard | not (null filteredLive) ]
    ++ [ viewGameSection False "OPEN GAMES" filteredOpen (viewOpenCard m) | not (null filteredOpen) ]
    )
  where
    openGames = loungeOpenGames m
    liveGames = mLoungeLive m
    allGames  = openGames ++ liveGames
    -- Apply client-side variant filter
    variantMatch gr = case mLoungeFilter m of
      Nothing -> True
      Just v  -> grwVariant gr == v
    filteredOpen = filter variantMatch openGames
    filteredLive = filter variantMatch liveGames

-- ---------------------------------------------------------------------------
-- Filter pills
-- ---------------------------------------------------------------------------

viewFilterPills :: Maybe MisoString -> [GameRow] -> View Model Action
viewFilterPills activeFilter allGames =
  let presentVariants = nub [ v | gr <- allGames, Just v <- [lookupVariant (grwVariant gr)] ]
      pills = case presentVariants of
        []  -> []  -- no games at all, no pills
        [_] -> []  -- only one variant, filtering is pointless
        _   -> pill "All" Nothing : map variantPill presentVariants
  in H.div_
    [ HP.class_ "flex flex-wrap gap-2 justify-center mb-6" ]
    pills
  where
    pill label mSlug =
      let active = activeFilter == mSlug
      in H.button_
        [ HP.class_ (if active
            then "px-3 py-1 text-xs rounded-full bg-primary text-primary-foreground cursor-pointer border-0"
            else "px-3 py-1 text-xs rounded-full bg-muted text-muted-foreground hover:bg-muted/80 cursor-pointer border-0")
        , style_ [("touch-action", "manipulation")]
        , SVG.onClick (SetLoungeFilter mSlug)
        ]
        [ text label ]

    variantPill v = pill (variantName v) (Just (variantSlugMs v))

-- ---------------------------------------------------------------------------
-- Game sections
-- ---------------------------------------------------------------------------

viewGameSection :: Bool -> MisoString -> [GameRow] -> (GameRow -> View Model Action) -> View Model Action
viewGameSection isLive title games renderCard =
  H.div_
    [ HP.class_ "mb-6" ]
    [ H.div_
        [ HP.class_ "lounge-section-head" ]
        [ H.h2_
            []
            ( [ H.span_ [ HP.class_ "lounge-live-dot" ] [] | isLive ]
           ++ [ text (title <> " (" <> ms (show (length games)) <> ")") ]
            )
        ]
    , H.div_
        [ HP.class_ "flex flex-col gap-2" ]
        (map renderCard games)
    ]

-- ---------------------------------------------------------------------------
-- Game cards
-- ---------------------------------------------------------------------------

viewLiveCard :: GameRow -> View Model Action
viewLiveCard gr =
  H.div_
    [ HP.class_ "card lounge-game-card p-4 cursor-pointer"
    , style_ [("touch-action", "manipulation")]
    , SVG.onClick (GotoReplay (grwId gr))
    ]
    ( [ H.div_
          [ HP.class_ "flex justify-between items-center gap-2" ]
          [ H.span_
              [ HP.class_ "font-medium text-foreground text-sm" ]
              [ text (playerNames gr) ]
          , H.span_
              [ HP.class_ "lounge-chip" ]
              [ text (variantLabel gr) ]
          ]
      ]
   ++ [ viewMiniBoard board | Just board <- [gameBoard gr] ]
   ++ [ H.div_
          [ HP.class_ "text-xs text-muted-foreground mt-1" ]
          [ text (turnLabel gr <> " \xB7 " <> ms (show (grwTotalMoves gr)) <> " moves" <> timeLabel gr) ]
      ]
    )

-- | Replay a game's real move list through the actual engine to get its
-- current board — the same reconstruction the game screen itself uses
-- (see CLAUDE.md: "Game state is reconstructed from the move list").
gameBoard :: GameRow -> Maybe Board
gameBoard gr = do
  variant <- lookupVariant (grwVariant gr)
  pure (gsBoard (foldl act (initialStateFor (grwRulesVersion gr) variant) (grwMoves gr)))

-- | Small read-only board thumbnail for a live-game card.
viewMiniBoard :: Board -> View Model Action
viewMiniBoard board =
  H.div_
    [ HP.class_ "lounge-mini-board"
    , style_ [("grid-template-columns", "repeat(" <> ms (show n) <> ", 1fr)")]
    ]
    [ H.span_ [ HP.class_ (miniCellClass (pieceAt board (Coords r c))) ] []
    | r <- [0 .. n - 1]
    , c <- [0 .. n - 1]
    ]
  where
    n = boardSize board
    miniCellClass Empty    = "lounge-mini-cell"
    miniCellClass Attacker = "lounge-mini-cell lounge-mini-a"
    miniCellClass Defender = "lounge-mini-cell lounge-mini-d"
    miniCellClass King     = "lounge-mini-cell lounge-mini-k"

viewOpenCard :: Model -> GameRow -> View Model Action
viewOpenCard _m gr =
  H.div_
    [ HP.class_ "card lounge-game-card p-4 flex justify-between items-center" ]
    [ H.div_
        []
        [ H.div_
            [ HP.class_ "flex items-center gap-2" ]
            [ H.span_
                [ HP.class_ "font-medium text-foreground text-sm" ]
                [ text (creatorName gr) ]
            , H.span_
                [ HP.class_ "lounge-chip" ]
                [ text (variantLabel gr) ]
            ]
        , H.div_
            [ HP.class_ "text-xs text-muted-foreground mt-1" ]
            [ text ("Waiting" <> timeLabel gr) ]
        ]
    , case grwInviteCode gr of
        Just code ->
          H.button_
            [ HP.class_ "btn-sm-primary"
            , style_ [("touch-action", "manipulation")]
            , SVG.onClick (JoinFromLounge code)
            ]
            [ text "Join" ]
        Nothing -> text ""
    ]

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

variantLabel :: GameRow -> MisoString
variantLabel gr = case lookupVariantName (grwVariant gr) of
  Just name -> name
  Nothing   -> grwVariant gr

lookupVariantName :: MisoString -> Maybe MisoString
lookupVariantName slug = lookup slug
  [ (variantSlugMs v, variantName v) | v <- [minBound .. maxBound] ]

playerNames :: GameRow -> MisoString
playerNames gr =
  let aN = maybe "?" id (grwAttackerName gr)
      dN = maybe "?" id (grwDefenderName gr)
  in aN <> " vs " <> dN

creatorName :: GameRow -> MisoString
creatorName gr = case grwAttackerName gr of
  Just name -> name <> " (Attackers)"
  Nothing -> case grwDefenderName gr of
    Just name -> name <> " (Defenders)"
    Nothing   -> "Anonymous"

turnLabel :: GameRow -> MisoString
turnLabel gr = case grwCurrentTurn gr of
  "attacker" -> "Attacker's turn"
  "defender" -> "Defender's turn"
  _          -> "In progress"

timeLabel :: GameRow -> MisoString
timeLabel gr = case grwTimeControl gr of
  Just "blitz" -> case grwTimePerPlayerMs gr of
    Just ms' -> " \xB7 " <> formatTimeMs ms'
    Nothing  -> ""
  Just "daily" -> case grwTimePerMoveSec gr of
    Just s   -> " \xB7 " <> ms (show (s `div` 60)) <> " min/move"
    Nothing  -> ""
  _            -> ""

formatTimeMs :: Int -> MisoString
formatTimeMs totalMs =
  let mins = totalMs `div` 60000
  in ms (show mins) <> " min"
