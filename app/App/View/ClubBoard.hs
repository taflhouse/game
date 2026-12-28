{-# LANGUAGE OverloadedStrings #-}
-- | The carved walnut board, shared by the static diagrams ('viewClubBoard')
-- and the playable boards (App.Board), and the plaited section divider used on
-- the home page. Ported from the C1 landing-page mockup's generator
-- (docs/designs/landing/c1-norse-club/source/build.py), so the geometry and
-- the wood/bone/ebony palette match it. The frame and coordinate colours come
-- from the theme (@--club-walnut@, @--club-brass@ in styles.css), so the frame
-- deepens in dark mode while the playing field stays wood.
module App.View.ClubBoard
  ( ClubBoard(..)
  , boardFromState
  , stillBoard
  , viewClubBoard
    -- * Parts, for boards that add their own layers
  , cellSize
  , boardMargin
  , boardExtent
  , boardDefs
  , boardBase
  , pieceShapes
  , arrowShape
  , squareOutline
  , confetti
    -- * Divider
  , viewPlaitDivider
  ) where

import Data.List (partition)
import Numeric (showFFloat)
import Miso hiding (files, (!!))
import Miso.CSS (style_)
import Miso.Property (textProp)
import Miso.String (MisoString, ms)
import qualified Miso.Html as H
import qualified Miso.Html.Property as HP
import qualified Miso.Svg as SVG
import qualified Miso.Svg.Property as SP

import Tafl.Board (Piece(..), Board, Coords(..), boardSize, pieceAt)

data ClubBoard = ClubBoard
  { cbId         :: MisoString        -- ^ prefix for gradient/pattern ids; unique per page
  , cbSize       :: Int
  , cbCornerWidth :: Int            -- ^ squares along each side of a corner; 2 on Alea Evangelii
  , cbTitle      :: MisoString
  , cbDesc       :: MisoString
  , cbPieces     :: [(Coords, Piece)]
  , cbNow        :: Coords -> (Coords, Bool)
    -- ^ where the piece listed on a square stands now, and whether it is
    -- still on the board; 'stillBoard' for a plain diagram
  , cbLastMove   :: Maybe (Coords, Coords)
  , cbHighlights :: [Coords]          -- ^ dashed green squares (e.g. open corners)
  , cbArrows     :: [(Coords, Coords)]
  , cbConfetti   :: Maybe Coords      -- ^ throws confetti from this square
  }

-- | Every occupied square of an engine board, for 'cbPieces'.
boardFromState :: Board -> [(Coords, Piece)]
boardFromState b =
  [ (Coords r c, p)
  | r <- [0 .. n - 1], c <- [0 .. n - 1]
  , let p = pieceAt b (Coords r c), p /= Empty
  ]
  where n = boardSize b

-- | Every piece stands where it is listed.
stillBoard :: Coords -> (Coords, Bool)
stillBoard sq = (sq, True)

-- | Side of a square, and the width of the frame around the field.
cellSize, boardMargin :: Int
cellSize = 40
boardMargin = 36

-- | Width and height of a whole board of n squares, frame included.
boardExtent :: Int -> Int
boardExtent n = 2 * boardMargin + cellSize * n

cell, margin :: Double
cell = fromIntegral cellSize
margin = fromIntegral boardMargin

fmt :: Double -> MisoString
fmt x = ms (showFFloat (Just 1) x "")

-- | Centre of a square. Row 0 is the top rank, matching the engine's 'Coords'.
centre :: Coords -> (Double, Double)
centre (Coords r c) =
  ( margin + cell * fromIntegral c + cell / 2
  , margin + cell * fromIntegral r + cell / 2 )

files :: String
files = "abcdefghijklmnopqrs"

viewClubBoard :: ClubBoard -> View model action
viewClubBoard cb =
  SVG.svg_
    [ SP.viewBox_ ("0 0 " <> fmt w <> " " <> fmt w)
    , HP.class_ "club-board"
    , HP.role_ "img"
    , HP.aria_ "labelledby" (pid "t" <> " " <> pid "d")
    ]
    (  [ SVG.title_ [ HP.id_ (pid "t") ] [ text (cbTitle cb) ]
       , SVG.desc_ [ HP.id_ (pid "d") ] [ text (cbDesc cb) ]
       , boardDefs (cbId cb)
       ]
    ++ boardBase (cbId cb) n (cbCornerWidth cb)
    ++ map (squareOutline . centre) (cbHighlights cb)
    ++ [ SVG.g_ [] [ lastSquare sq | Just (a, b) <- [cbLastMove cb], sq <- [a, b] ]
       , SVG.g_ [] [ arrowShape (cbId cb) False (centre a) (centre b) | (a, b) <- cbArrows cb ]
       , SVG.g_ [] (map piece (attackers ++ others))
       ]
    ++ [ confetti (w / 2, w / 2) (centre sq) | Just sq <- [cbConfetti cb] ]
    )
  where
    n = cbSize cb
    w = fromIntegral (boardExtent n) :: Double
    pid suffix = cbId cb <> "-" <> suffix
    (attackers, others) = partition ((== Attacker) . snd) (cbPieces cb)
    lastSquare sq =
      let (x, y) = centre sq
      in SVG.rect_ [ HP.class_ "board-last-move", SP.x_ (fmt (x - cell / 2)), SP.y_ (fmt (y - cell / 2))
                   , HP.width_ (fmt cell), HP.height_ (fmt cell) ]
    -- Keyed by its first square, so a piece that moves slides there.
    piece (start@(Coords r c), p) =
      let (now, onBoard) = cbNow cb start
          (x, y) = centre now
      in SVG.g_ [ key_ (pid ("p" <> ms r <> "-" <> ms c))
                , HP.class_ (if onBoard then "club-piece" else "club-piece club-piece-taken")
                , style_ [("transform", "translate(" <> fmt x <> "px," <> fmt y <> "px)")]
                ]
           (pieceShapes (cbId cb) (0, 0) p)

-- | A burst of confetti from a point, which then falls. Given the middle of the
-- board, it opens towards there from near an edge, and all round from close to
-- the middle. The motion is in styles.css (.club-confetti).
confetti :: (Double, Double) -> (Double, Double) -> View model action
confetti (mx, my) (x, y) =
  SVG.g_
    [ HP.class_ "club-confetti"
    , SP.transform_ ("translate(" <> fmt x <> " " <> fmt y <> ")")
    ]
    [ SVG.rect_
        [ SP.x_ (fmt (-3 * size)), SP.y_ (fmt (-2 * size))
        , HP.width_ (fmt (6 * size)), HP.height_ (fmt ((if even i then 4 else 7) * size)), SP.rx_ "0.8"
        , SP.fill_ (colours !! (i `mod` length colours))
        , style_ [ ("--dx", fmt dx <> "px"), ("--dy", fmt dy <> "px")
                 , ("--turn", ms (180 + 97 * i `mod` 540) <> "deg")
                 , ("animation-delay", ms (450 + 11 * (i `mod` 9)) <> "ms") ]
        ]
    | i <- [0 .. 47 :: Int]
    , let t = fromIntegral i / 47 - 0.5 :: Double
          angle = aim + spread * t
          reach = size * (110 + 190 * fromIntegral ((i * 37) `mod` 48) / 47)
          (dx, dy) = (reach * cos angle, reach * sin angle)
    ]
  where
    size = max 0.8 (mx / 200)   -- bigger boards are drawn smaller
    (toX, toY) = (mx - x, my - y)
    central = sqrt (toX * toX + toY * toY) < 2.5 * cell
    aim = if central then -pi / 2 else atan2 toY toX
    spread = if central then 2 * pi else pi / 2
    colours = ["#e9cf86", "#fffaf0", "#2f7a5c", "#b5482f", "#c49a3e"]

-- | Gradients, grain, shadow and arrowhead. The prefix must match the one
-- given to the other parts, and be unique on the page.
boardDefs :: MisoString -> View model action
boardDefs prefix = defs
  where
    pid suffix = prefix <> "-" <> suffix
    stop' off attrs = SVG.stop_ (textProp "offset" off : attrs)
    defs =
      SVG.defs_ []
        ( [ SVG.linearGradient_ [ HP.id_ (pid "frame"), SP.x1_ "0", SP.y1_ "0", SP.x2_ "1", SP.y2_ "1" ]
              [ stop' "0"   [ HP.class_ "club-frame-hi" ]
              , stop' ".55" [ HP.class_ "club-frame-mid" ]
              , stop' "1"   [ HP.class_ "club-frame-lo" ] ]
          , SVG.linearGradient_ [ HP.id_ (pid "field"), SP.x1_ "0", SP.y1_ "0", SP.x2_ "1", SP.y2_ "1" ]
              [ stop' "0" [ SP.stopColor_ "#e3c592" ], stop' ".5" [ SP.stopColor_ "#d4b07a" ], stop' "1" [ SP.stopColor_ "#c49c66" ] ]
          , grainPattern "grain" "120" "14" "M0 4 C30 2 60 6 120 3 M0 10 C40 12 80 8 120 11" "#8a5f34" ".13"
          , grainPattern "fgrain" "160" "9" "M0 3 C50 1 100 5 160 2 M0 7 C60 8 110 6 160 7" "#000" ".18"
          , SVG.linearGradient_ [ HP.id_ (pid "brass"), SP.x1_ "0", SP.y1_ "0", SP.x2_ "1", SP.y2_ "1" ]
              [ stop' "0" [ SP.stopColor_ "#e9cf86" ], stop' ".5" [ SP.stopColor_ "#c49a3e" ], stop' "1" [ SP.stopColor_ "#8f6a22" ] ]
          , radial "ebony" "#6a5442" "#2e221a" "#140e0a"
          , radial "bone" "#fffaf0" "#eee3c8" "#c9b88f"
          , SVG.filter_ [ HP.id_ (pid "shadow"), SP.x_ "-40%", SP.y_ "-40%", HP.width_ "180%", HP.height_ "180%" ]
              [ SVG.feGaussianBlur_ [ SP.stdDeviation_ "1.6" ] ]
          ]
       ++ [ SVG.marker_ [ HP.id_ (pid "head"), SP.viewBox_ "0 0 10 10", SP.refX_ "6", SP.refY_ "5"
                        , SP.markerWidth_ "5", SP.markerHeight_ "5", SP.orient_ "auto-start-reverse" ]
              [ SVG.path_ [ SP.d_ "M0 0 L10 5 L0 10 z", SP.fill_ "#1f5c45" ] ]
          ]
        )
    grainPattern name pw ph d colour opacity =
      SVG.pattern_ [ HP.id_ (pid name), HP.width_ pw, HP.height_ ph, SP.patternUnits_ "userSpaceOnUse" ]
        [ SVG.path_ [ SP.d_ d, SP.fill_ "none", SP.stroke_ colour, SP.strokeOpacity_ opacity, SP.strokeWidth_ "1" ] ]
    radial name c0 c1 c2 =
      SVG.radialGradient_ [ HP.id_ (pid name), SP.cx_ ".36", SP.cy_ ".32", SP.r_ ".75" ]
        [ stop' "0" [ SP.stopColor_ c0 ], stop' ".6" [ SP.stopColor_ c1 ], stop' "1" [ SP.stopColor_ c2 ] ]

-- | Everything under the pieces: frame, field, throne, corners, grid and
-- coordinates.
boardBase :: MisoString -> Int -> Int -> [View model action]
boardBase prefix n cornerWidth =
      [ rect0 [ SP.fill_ (url "frame") ]
      , rect0 [ SP.fill_ (url "fgrain") ]
      , SVG.rect_ [ SP.x_ "1.5", SP.y_ "1.5", HP.width_ (fmt (w - 3)), HP.height_ (fmt (w - 3))
                  , SP.rx_ "9", SP.fill_ "none", SP.stroke_ "#fff", SP.strokeOpacity_ ".12" ]
        -- bone stringing around the field, and looped-square knots in the frame corners
      , SVG.rect_ [ SP.x_ "28.5", SP.y_ "28.5", HP.width_ (fmt (w - 57)), HP.height_ (fmt (w - 57))
                  , SP.fill_ "none", SP.stroke_ "#efe2c2", SP.strokeOpacity_ ".38", SP.strokeWidth_ "1" ]
      ]
   ++ [ knot x y | (x, y) <- [(14, 14), (w - 14, 14), (14, w - 14), (w - 14, w - 14)] ]
   ++ [ SVG.rect_ [ SP.x_ (fmt (f0 - 3)), SP.y_ (fmt (f0 - 3)), HP.width_ (fmt (span' + 6)), HP.height_ (fmt (span' + 6))
                  , SP.fill_ "#1c110a", SP.fillOpacity_ ".55" ]
      , fieldRect (url "field")
      , fieldRect (url "grain")
      , SVG.path_ [ SP.d_ ("M" <> fmt f0 <> " " <> fmt f1 <> " V" <> fmt f0 <> " H" <> fmt f1)
                  , SP.fill_ "none", SP.stroke_ "#000", SP.strokeOpacity_ ".28", SP.strokeWidth_ "3" ]
      ]
   ++ concatMap specialSquare specials
   ++ concatMap gridLine [1 .. n - 1]
   ++ concatMap coordLabels [0 .. n - 1]
  where
    span' = cell * fromIntegral n
    w = fromIntegral (boardExtent n)
    f0 = margin
    f1 = margin + span'
    url suffix = "url(#" <> prefix <> "-" <> suffix <> ")"
    rect0 attrs = SVG.rect_ ([ HP.width_ (fmt w), HP.height_ (fmt w), SP.rx_ "10" ] ++ attrs)
    fieldRect fill = SVG.rect_ [ SP.x_ (fmt f0), SP.y_ (fmt f0), HP.width_ (fmt span'), HP.height_ (fmt span'), SP.fill_ fill ]

    throne = Coords (n `div` 2) (n `div` 2)
    ends = concat [ [i, n - 1 - i] | i <- [0 .. cornerWidth - 1] ]
    specials = throne : [ Coords r c | r <- ends, c <- ends ]

    -- Brass-inlaid corners (with a cross) and throne (with a ring).
    specialSquare sq =
      let (x, y) = centre sq
          (x0, y0) = (x - 17, y - 17)
      in [ SVG.rect_ [ SP.x_ (fmt x0), SP.y_ (fmt y0), HP.width_ "34", HP.height_ "34", SP.fill_ (url "brass"), SP.fillOpacity_ ".9" ]
         , SVG.rect_ [ SP.x_ (fmt x0), SP.y_ (fmt y0), HP.width_ "34", HP.height_ "34", SP.fill_ "none", SP.stroke_ "#5e4413", SP.strokeOpacity_ ".6" ]
         , if sq == throne
             then SVG.circle_ [ SP.cx_ (fmt x), SP.cy_ (fmt y), SP.r_ "10.4", SP.fill_ "none", SP.stroke_ "#5e4413", SP.strokeOpacity_ ".55", SP.strokeWidth_ "1.2" ]
             else SVG.path_ [ SP.d_ ("M" <> fmt (x0 + 6) <> " " <> fmt (y0 + 6) <> " L" <> fmt (x0 + 28) <> " " <> fmt (y0 + 28)
                                     <> " M" <> fmt (x0 + 28) <> " " <> fmt (y0 + 6) <> " L" <> fmt (x0 + 6) <> " " <> fmt (y0 + 28))
                            , SP.stroke_ "#5e4413", SP.strokeOpacity_ ".55", SP.strokeWidth_ "1.2" ]
         ]

    -- Each grid line is a dark groove with a light edge beside it.
    gridLine i =
      let p = f0 + cell * fromIntegral (i :: Int)
          groove o = "M" <> fmt (p + o) <> " " <> fmt f0 <> " V" <> fmt f1 <> " M" <> fmt f0 <> " " <> fmt (p + o) <> " H" <> fmt f1
      in [ SVG.path_ [ SP.d_ (groove (-0.6)), SP.stroke_ "#6b4423", SP.strokeOpacity_ ".55" ]
         , SVG.path_ [ SP.d_ (groove 0.7), SP.stroke_ "#fbe7c2", SP.strokeOpacity_ ".45" ] ]

    labelSize = if n <= 7 then "13" else "12"
    coordLabel x y label =
      SVG.text_ [ SP.x_ (fmt x), SP.y_ (fmt y), SP.textAnchor_ "middle", SP.fontSize_ labelSize
                , SP.fontWeight_ "500", HP.class_ "club-board-coord" ]
        [ text label ]
    coordLabels i =
      [ coordLabel (f0 + cell * fromIntegral i + cell / 2) (w - 12.5) (ms [files !! i])
      , coordLabel 18 (f0 + cell * fromIntegral (n - 1 - i) + cell / 2 + 4) (ms (show (i + 1)))
      ]

    -- Looped-square knot (the Scandinavian "ruler of the sights" mark), as a bone inlay.
    knot cx cy =
      let a = 3.2
          r = 2.6
          off = a + r * 0.62
      in SVG.g_ [ SP.fill_ "none", SP.stroke_ "#efe2c2", SP.strokeOpacity_ ".5", SP.strokeWidth_ "1.1" ]
           ( SVG.rect_ [ SP.x_ (fmt (cx - a)), SP.y_ (fmt (cy - a)), HP.width_ (fmt (2 * a)), HP.height_ (fmt (2 * a)) ]
           : [ SVG.circle_ [ SP.cx_ (fmt (cx + dx * off)), SP.cy_ (fmt (cy + dy * off)), SP.r_ (fmt r) ]
             | dx <- [-1, 1], dy <- [-1, 1] ] )

-- | A dashed green outline marking a square, given its centre.
squareOutline :: (Double, Double) -> View model action
squareOutline (x, y) =
  SVG.rect_ [ HP.class_ "board-marked", SP.x_ (fmt (x - 18)), SP.y_ (fmt (y - 18)), HP.width_ "36", HP.height_ "36"
            , SP.fill_ "#1f5c45", SP.fillOpacity_ ".16", SP.stroke_ "#1f5c45", SP.strokeOpacity_ ".55"
            , SP.strokeDasharray_ "3 3" ]

-- | A dotted arrow between two square centres. Draw it under the pieces: it
-- starts beneath the one on its first square. The flag says whether the target
-- square is occupied, in which case the head stops at the piece's edge.
arrowShape :: MisoString -> Bool -> (Double, Double) -> (Double, Double) -> View model action
arrowShape prefix occupied (x1, y1) (x2, y2) =
  SVG.line_ [ SP.x1_ (fmt x1), SP.y1_ (fmt y1), SP.x2_ (fmt (x2 - inset * ux)), SP.y2_ (fmt (y2 - inset * uy))
            , SP.stroke_ "#1f5c45", SP.strokeWidth_ "3.5", SP.strokeLinecap_ "round"
            , SP.strokeDasharray_ "1 7", SP.markerEnd_ ("url(#" <> prefix <> "-head)") ]
  where
    (dx, dy) = (x2 - x1, y2 - y1)
    len = max 1 (sqrt (dx * dx + dy * dy))
    (ux, uy) = (dx / len, dy / len)
    inset = if occupied then 23 else 12

-- | A turned piece and its shadow, given its centre.
pieceShapes :: MisoString -> (Double, Double) -> Piece -> [View model action]
pieceShapes _ _ Empty = []
pieceShapes prefix (x, y) p =
  let url suffix = "url(#" <> prefix <> "-" <> suffix <> ")"
      isKing' = p == King
      r = if isKing' then 15.84 else 14.4
      inner = r * 0.6
      (fill, ring, ringO, hlO) = case p of
        Attacker -> (url "ebony", "#000", ".55", ".14")
        _        -> (url "bone", "#7a6136", ".45", ".7")
      k = r * 0.42
      a = k * 0.52
  in [ SVG.ellipse_ [ SP.cx_ (fmt (x + 2.2)), SP.cy_ (fmt (y + 3)), SP.rx_ (fmt r), SP.ry_ (fmt (r * 0.95))
                    , SP.fill_ "#000", SP.fillOpacity_ ".42", SP.filter_ (url "shadow") ]
     , SVG.circle_ [ SP.cx_ (fmt x), SP.cy_ (fmt y), SP.r_ (fmt r), SP.fill_ fill ]
     , SVG.circle_ [ SP.cx_ (fmt x), SP.cy_ (fmt y), SP.r_ (fmt inner), SP.fill_ "none", SP.stroke_ ring
                   , SP.strokeOpacity_ ringO, SP.strokeWidth_ "1.2" ]
     , SVG.circle_ [ SP.cx_ (fmt (x + 0.6)), SP.cy_ (fmt (y + 0.8)), SP.r_ (fmt inner), SP.fill_ "none"
                   , SP.stroke_ "#fff", SP.strokeOpacity_ hlO, SP.strokeWidth_ "1" ]
     ]
  ++ (if isKing'
        then [ SVG.circle_ [ SP.cx_ (fmt x), SP.cy_ (fmt y), SP.r_ (fmt k), SP.fill_ (url "brass")
                           , SP.stroke_ "#6b4c16", SP.strokeOpacity_ ".7" ]
             , SVG.path_ [ SP.d_ ("M" <> fmt (x - a) <> " " <> fmt y <> " H" <> fmt (x + a)
                                  <> " M" <> fmt x <> " " <> fmt (y - a) <> " V" <> fmt (y + a))
                         , SP.stroke_ "#5e4413", SP.strokeWidth_ "1.3", SP.strokeLinecap_ "round" ] ]
        else [])

-- | A hairline two-strand plait either side of a single rune (ᛝ, Ingwaz),
-- used between sections. Decorative only.
viewPlaitDivider :: MisoString -> View model action
viewPlaitDivider pid =
  H.div_
    [ HP.class_ "club-divider", HP.aria_ "hidden" "true" ]
    [ plait (pid <> "-l")
    , H.span_ [ HP.class_ "club-rune" ] [ text "\x16DD" ]
    , plait (pid <> "-r")
    ]
  where
    -- Two strands crossing over and under: each "over" stroke is drawn on a
    -- wider underlay in the page background colour, so it cuts the strand below.
    under = ["M6 2 C10 2 14 12 18 12", "M18 2 C22 2 26 12 30 12", "M-6 2 C-2 2 2 12 6 12"]
    over  = ["M6 12 C10 12 14 2 18 2", "M18 12 C22 12 26 2 30 2", "M-6 12 C-2 12 2 2 6 2"]
    strand d = SVG.path_ [ SP.d_ d, SP.fill_ "none", HP.class_ "club-plait-strand", SP.strokeWidth_ "1" ]
    gap d = SVG.path_ [ SP.d_ d, SP.fill_ "none", HP.class_ "club-plait-gap", SP.strokeWidth_ "4" ]
    plait p =
      SVG.svg_ [ HP.class_ "club-plait" ]
        [ SVG.defs_ []
            [ SVG.pattern_ [ HP.id_ p, HP.width_ "24", HP.height_ "14", SP.patternUnits_ "userSpaceOnUse" ]
                (map strand under ++ concat [ [gap d, strand d] | d <- over ])
            ]
        , SVG.rect_ [ HP.width_ "100%", HP.height_ "14", SP.fill_ ("url(#" <> p <> ")") ]
        ]
