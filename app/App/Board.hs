{-# LANGUAGE OverloadedStrings #-}
module App.Board
  ( -- * Constants
    sqSize
  , normalBoardWidthCss
    -- * Pure helpers
  , coordStr
  , formatClockMs
  , showScore
  , showPct
    -- * SVG primitives
  , viewPlayBoard
  , renderPiece
  , renderLastMove
  , renderSelected
  , renderMoveDot
  , renderClickSquare
    -- * Capture poofs
  , renderCapturePoofs
    -- * Winning
  , renderConfetti
    -- * Spectator arrows
  , renderSpectatorArrows
    -- * Composite views
  , viewBasicSVGBoard
  , viewBoardContainer
  , viewEvalBar
  , viewClocks
  ) where

import Miso.String (MisoString, ms)
import Miso hiding ((!!))
import Miso.CSS (style_)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP
import qualified Miso.Svg as SVG
import qualified Miso.Svg.Property as SP

import Tafl.Board
import Tafl.Rules (RuleSet(..))
import Tafl.Game.State

import App.FFI (js_formatDeadline)
import App.Model (TimeControl(..))
import App.View.ClubBoard (cellSize, boardMargin, boardExtent, boardDefs, boardBase, pieceShapes, arrowShape, squareOutline, confetti)

-- ---------------------------------------------------------------------------
-- Constants
-- ---------------------------------------------------------------------------

-- | Side of a square in SVG units. Everything drawn on a playable board is
-- positioned in these, from the field's top-left corner (see 'viewPlayBoard').
sqSize :: Int
sqSize = cellSize

-- | CSS width for the non-fullscreen board, and any companion panel (move
-- list, replay controls) that should visually line up with it. Scales with
-- the viewport instead of pinning to a fixed pixel size, so boards don't
-- stay small on a large monitor — see 'viewBoardContainer'. Phones get the
-- full width, because the frame takes some of it from the squares.
normalBoardWidthCss :: MisoString
normalBoardWidthCss = "clamp(300px, max(86vmin, min(100vw - 2rem, 26rem)), 50rem)"

-- | Zen mode drops the navbar, controls, move list and eval bar, so the board
-- can take far more of the viewport. Capped against viewport height as well as
-- vmin so the clocks above it still fit on a short screen.
zenBoardWidthCss :: MisoString
zenBoardWidthCss = "clamp(300px, min(85vmin, calc(100vh - 12rem)), 56rem)"

-- ---------------------------------------------------------------------------
-- Pure helpers
-- ---------------------------------------------------------------------------

-- | Convert board coordinates to algebraic notation (e.g., "a9").
coordStr :: Int -> Coords -> String
coordStr n (Coords r c) = [toEnum (fromEnum 'a' + c)] ++ show (n - r)

-- | Format milliseconds as MM:SS or M:SS.t (under 1 minute).
formatClockMs :: Int -> MisoString
formatClockMs millis
  | millis <= 0   = "0:00"
  | millis < 60000 =
      let totalSecs = millis `div` 1000
          tenths    = (millis `mod` 1000) `div` 100
      in ms (show totalSecs) <> "." <> ms (show tenths)
  | otherwise =
      let totalSecs = millis `div` 1000
          mins      = totalSecs `div` 60
          secs      = totalSecs `mod` 60
      in ms (show mins) <> ":" <> ms (if secs < 10 then "0" ++ show secs else show secs)

showScore :: Int -> String
showScore s =
  let (q, r) = abs s `divMod` 100
      sign = if s < 0 then "-" else ""
  in sign ++ show q ++ "." ++ (if r < 10 then "0" else "") ++ show r

showPct :: Double -> String
showPct d =
  let n = round d :: Int
  in show n

-- ---------------------------------------------------------------------------
-- SVG primitives
-- ---------------------------------------------------------------------------

-- | The prefix for the board's gradient ids. One playable board per page.
boardId :: MisoString
boardId = "play"

-- | The carved board (App.View.ClubBoard) with the given layers on its field,
-- which are positioned in 'sqSize' units.
viewPlayBoard :: GameState -> [View model action] -> View model action
viewPlayBoard gs layers =
  SVG.svg_
    [ SP.viewBox_ ("0 0 " <> extent <> " " <> extent)
    , HP.width_ "100%"
    , HP.class_ "block aspect-square"
    ]
    [ boardDefs boardId
    , SVG.g_ [] (boardBase boardId n (cornerBaseWidth (gsRules gs)))
    , SVG.g_ [ SP.transform_ ("translate(" <> ms boardMargin <> " " <> ms boardMargin <> ")") ] layers
    ]
  where
    n = boardSize (gsBoard gs)
    extent = ms (boardExtent n)

centreOf :: Coords -> (Double, Double)
centreOf (Coords r c) = (mid c, mid r)
  where mid i = fromIntegral (i * sqSize) + fromIntegral sqSize / 2

-- | Piece rendering.  When @animate@ is 'True', the element carries a CSS
-- transition on @transform@ so the stable-index trick causes a smooth slide.
renderPiece :: MisoString -> Bool -> Int -> Int -> Piece -> View model action
renderPiece k animate r c piece =
  let translateVal = "translate(" <> ms (c * sqSize) <> "px," <> ms (r * sqSize) <> "px)"
      styles = ("transform", translateVal)
             : [("transition", "transform 150ms ease-out") | animate]
  in SVG.g_
    [ key_ k
    , HP.id_ ("piece-" <> ms r <> "-" <> ms c)
    , style_ styles
    ]
    (pieceShapes boardId (centreOf (Coords 0 0)) piece)

-- | A whole square with a class from the "Playable board" styles.
squareRect :: MisoString -> Coords -> View model action
squareRect cls (Coords r c) =
  SVG.rect_
    [ HP.class_ cls
    , SP.x_ (ms (c * sqSize))
    , SP.y_ (ms (r * sqSize))
    , HP.width_ (ms sqSize)
    , HP.height_ (ms sqSize)
    ]

-- | The two squares of the last move. Goes under the pieces.
renderLastMove :: GameState -> [View model action]
renderLastMove gs =
  [ squareRect "board-last-move" sq
  | Just (MoveAction f t) <- [gsLastAction gs], sq <- [f, t] ]

-- | The square of the piece picked up. Goes under the pieces.
renderSelected :: Coords -> View model action
renderSelected = squareRect "board-selected"

-- | A square the piece picked up can move to.
renderMoveDot :: Coords -> View model action
renderMoveDot sq =
  let (x, y) = centreOf sq
  in SVG.circle_ [ HP.class_ "board-move-dot", SP.cx_ (ms x), SP.cy_ (ms y), SP.r_ "6.5" ]

-- | Invisible click target over a square. Goes on top of everything.
renderClickSquare :: MisoString -> action -> Coords -> View model action
renderClickSquare cursor action (Coords r c) =
  SVG.rect_
    [ SP.x_ (ms (c * sqSize))
    , SP.y_ (ms (r * sqSize))
    , HP.width_ (ms sqSize)
    , HP.height_ (ms sqSize)
    , SP.fill_ "transparent"
    , style_ [("cursor", cursor), ("touch-action", "manipulation")]
    , SVG.onClick action
    ]

-- ---------------------------------------------------------------------------
-- Capture poofs (Wind Waker style)
-- ---------------------------------------------------------------------------

-- | Render animated capture poof effects at the given coordinates.
-- Each poof is a cel-shaded smoke cloud with sparkle accents,
-- tinted to match the captured piece's color.
renderCapturePoofs :: [(Coords, Piece)] -> [View model action]
renderCapturePoofs = map renderPoof

renderPoof :: (Coords, Piece) -> View model action
renderPoof (Coords r c, piece) =
  let (x, y) = centreOf (Coords r c)
      -- Drawn around the origin at 54 units to the square, then scaled to fit.
      (cx, cy) = (0, 0)
      scale = fromIntegral sqSize / 54 :: Double
      tint = poofTint piece
  in SVG.g_ [ SP.transform_ ("translate(" <> ms x <> " " <> ms y <> ") scale(" <> ms scale <> ")")
            , style_ [("pointer-events", "none")] ]
    [ -- Center flash
      SVG.circle_
        [ SP.cx_ (ms cx), SP.cy_ (ms cy), SP.r_ "10"
        , SP.fill_ tint, SP.stroke_ "none"
        , style_ [ ("animation", "poof-flash 250ms ease-out both")
                 , ("transform-box", "fill-box"), ("transform-origin", "center") ]
        ]
    -- Cloud puffs (4 diagonal directions)
    , poofCloud cx cy 12 tint "poof-cloud-tl 400ms ease-out both"
    , poofCloud cx cy 14 tint "poof-cloud-tr 400ms ease-out 30ms both"
    , poofCloud cx cy 11 tint "poof-cloud-bl 400ms ease-out 60ms both"
    , poofCloud cx cy 13 tint "poof-cloud-br 400ms ease-out 40ms both"
    -- Star sparkles (4 cardinal directions)
    , poofSparkle cx cy 6 2 "poof-sparkle-t 300ms ease-out both"
    , poofSparkle cx cy 6 2 "poof-sparkle-r 300ms ease-out 50ms both"
    , poofSparkle cx cy 6 2 "poof-sparkle-b 300ms ease-out 80ms both"
    , poofSparkle cx cy 6 2 "poof-sparkle-l 300ms ease-out 30ms both"
    ]

poofCloud :: Int -> Int -> Int -> MisoString -> MisoString -> View model action
poofCloud cx cy radius fill anim =
  SVG.circle_
    [ SP.cx_ (ms cx), SP.cy_ (ms cy), SP.r_ (ms radius)
    , SP.fill_ fill
    , SP.stroke_ "var(--border)", SP.strokeWidth_ "2.5"
    , style_ [ ("animation", anim)
             , ("transform-box", "fill-box"), ("transform-origin", "center") ]
    ]

poofSparkle :: Int -> Int -> Int -> Int -> MisoString -> View model action
poofSparkle cx cy outer inner anim =
  SVG.path_
    [ SP.d_ (starPath cx cy outer inner)
    , SP.fill_ "white"
    , SP.stroke_ "var(--border)", SP.strokeWidth_ "1"
    , style_ [ ("animation", anim)
             , ("transform-box", "fill-box"), ("transform-origin", "center") ]
    ]

starPath :: Int -> Int -> Int -> Int -> MisoString
starPath cx cy outer inner =
  "M " <> ms cx <> " " <> ms (cy - outer) <>
  " L " <> ms (cx + inner) <> " " <> ms (cy - inner) <>
  " L " <> ms (cx + outer) <> " " <> ms cy <>
  " L " <> ms (cx + inner) <> " " <> ms (cy + inner) <>
  " L " <> ms cx <> " " <> ms (cy + outer) <>
  " L " <> ms (cx - inner) <> " " <> ms (cy + inner) <>
  " L " <> ms (cx - outer) <> " " <> ms cy <>
  " L " <> ms (cx - inner) <> " " <> ms (cy - inner) <>
  " Z"

poofTint :: Piece -> MisoString
poofTint Attacker = "color-mix(in oklch, var(--piece-attacker) 30%, white)"
poofTint Defender = "color-mix(in oklch, var(--piece-defender) 30%, white)"
poofTint King     = "color-mix(in oklch, var(--piece-king) 30%, white)"
poofTint _        = "white"

-- | Confetti from a square, on a board of n squares.
renderConfetti :: Int -> Coords -> View model action
renderConfetti n = confetti (middle, middle) . centreOf
  where middle = fromIntegral (n * sqSize) / 2

-- ---------------------------------------------------------------------------
-- Spectator arrows
-- ---------------------------------------------------------------------------

-- | Spectator arrows and the square a new one starts from, drawn as in the
-- tips. Goes under the pieces.
renderSpectatorArrows :: Board -> Maybe Coords -> [(Coords, Coords)] -> [View model action]
renderSpectatorArrows board mStart arrows =
  [ squareOutline (centreOf sq) | Just sq <- [mStart] ]
  ++ [ arrowShape boardId (pieceAt board to /= Empty) (centreOf from) (centreOf to)
     | (from, to) <- arrows ]

-- ---------------------------------------------------------------------------
-- Composite views
-- ---------------------------------------------------------------------------

-- | A board that only shows a position: last move and pieces.
viewBasicSVGBoard :: GameState -> View model action
viewBasicSVGBoard gs =
  let board = gsBoard gs
      n     = boardSize board
  in viewPlayBoard gs
    [ SVG.g_ [] (renderLastMove gs)
    , SVG.g_ []
        [ renderPiece ("p-" <> ms r <> "-" <> ms c) False r c p
        | r <- [0..n-1], c <- [0..n-1]
        , let p = pieceAt board (Coords r c), p /= Empty
        ]
    ]

-- | Board container with sizing (fullscreen-aware).
viewBoardContainer
  :: Bool          -- ^ fullscreen?
  -> Bool          -- ^ zen mode?
  -> Int           -- ^ board dimension (n)
  -> View model action  -- ^ board content (SVG)
  -> View model action
viewBoardContainer fs zen _n content =
  let -- Wrapped in max(normalBoardWidthCss, ...) so fullscreen can never
      -- render smaller than the normal view — on a typical laptop-height
      -- viewport, "calc(100vh - 29rem)" alone can clamp down below what
      -- normal mode already shows, which defeats the point of fullscreen.
      fsSize = "max(" <> normalBoardWidthCss <> ", " <> (if zen
        then "85vmin"
        else "clamp(50vmin, calc(100vh - 29rem), 85vmin)") <> ")"
  in H.div_
    [ HP.class_ "relative play-board"
    , style_ (if fs
        then [("width", fsSize), ("height", fsSize)]
        else [("width", if zen then zenBoardWidthCss else normalBoardWidthCss)])
    ]
    [ content ]

-- | Evaluation bar. Positive = attackers favored, negative = defenders.
viewEvalBar :: Int -> View model action
viewEvalBar score =
  let clamped = max (-1500) (min 1500 score)
      attackerPct = 50.0 + fromIntegral clamped / 1500.0 * 50.0 :: Double
      defenderPct = 100.0 - attackerPct :: Double
      displayScore = if score >= 0
        then "+" <> ms (showScore score)
        else ms (showScore score)
  in H.div_
    [ HP.class_ "flex flex-col rounded overflow-hidden border border-border"
    , style_ [ ("width", "20px"), ("flex-shrink", "0"), ("position", "relative") ]
    ]
    [ H.div_
        [ HP.class_ "w-full transition-all duration-300"
        , style_ [ ("height", ms (showPct attackerPct) <> "%")
                 , ("background", "var(--piece-attacker)") ]
        ] []
    , H.div_
        [ HP.class_ "w-full transition-all duration-300"
        , style_ [ ("height", ms (showPct defenderPct) <> "%")
                 , ("background", "var(--piece-defender)") ]
        ] []
    , H.div_
        [ HP.class_ "absolute text-center"
        , style_ [ ("font-size", "9px"), ("line-height", "1"), ("width", "20px")
                 , ("top", "50%"), ("transform", "translateY(-50%)")
                 , ("color", "var(--muted-foreground)"), ("pointer-events", "none")
                 , ("mix-blend-mode", "difference"), ("font-weight", "bold") ]
        ]
        [ text displayScore ]
    ]

-- | Render both clocks side by side in a single row above the board.
viewClocks :: Int
           -> Side -> MisoString -> Int -> Bool   -- left: side, name, timeMs, isActive
           -> Side -> MisoString -> Int -> Bool   -- right: side, name, timeMs, isActive
           -> TimeControl -> Maybe MisoString -> View model action
viewClocks n lSide lName lMs lActive rSide rName rMs rActive tc mDeadline =
  let sideLabel s = case s of
        AttackerSide -> "ATK"
        DefenderSide -> "DEF"
      cell side name timeMs isActive =
        let lowTime = timeMs < 30000 && timeMs > 0
            activeCls = if isActive then " font-bold" else " text-muted-foreground"
            lowCls = if lowTime && isActive then " text-destructive" else ""
            timeDisplay = case tc of
              BlitzControl _ -> formatClockMs timeMs
              DailyControl _ -> case mDeadline of
                Just d | isActive -> js_formatDeadline d
                _                 -> "--:--"
              NoTimeControl -> ""
        in H.div_
          [ HP.class_ ("flex justify-between items-center flex-1 text-sm font-mono" <> activeCls <> lowCls)
          -- min-width lets a long name shorten rather than push the time out.
          , style_ [("padding", "0.5em 0.75em"), ("min-width", "0"), ("gap", "0.75em")]
          ]
          [ H.span_ [ HP.class_ "flex items-center gap-1.5"
                     , style_ [("overflow", "hidden"), ("min-width", "0")]
                     ]
              [ H.span_
                  [ HP.class_ "text-xs tracking-wider text-muted-foreground"
                  , style_ [("font-size", "0.65rem"), ("flex-shrink", "0")]
                  ]
                  [ text (sideLabel side) ]
              , H.span_
                  [ style_ [("overflow", "hidden"), ("text-overflow", "ellipsis"), ("white-space", "nowrap")] ]
                  [ text name ]
              ]
          , H.span_ [ HP.class_ "tabular-nums" ] [ text timeDisplay ]
          ]
  in H.div_
    [ HP.class_ "flex w-full border border-border rounded"
    , style_ [ ("max-width", normalBoardWidthCss)
             , ("margin-top", "2em"), ("margin-bottom", "0") ]
    ]
    [ cell lSide lName lMs lActive
    , H.div_ [ style_ [("width", "1px"), ("background", "var(--border)")] ] []
    , cell rSide rName rMs rActive
    ]
