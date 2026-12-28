module Tafl.Game.Capture
  ( checkCaptures
  ) where

import Tafl.Board
import Tafl.Rules (RuleSet(..))
import Tafl.Game.State

-- | Four orthogonal directions as (row delta, col delta).
dir4 :: [(Int, Int)]
dir4 = [(-1, 0), (1, 0), (0, -1), (0, 1)]

-- | Whether a square can help the given side perform a capture.
-- A square helps capture if it contains a friendly piece (including
-- an armed king for defenders) or is an empty base (corner / empty throne).
canHelpCapture :: GameState -> Coords -> Side -> Bool
canHelpCapture gs coords side
  | not (insideBounds board coords) = False
  | isEmptyBase gs coords = True
  | otherwise = case (side, pieceAt board coords) of
      (AttackerSide, Attacker) -> True
      (DefenderSide, Defender) -> True
      (DefenderSide, King)     -> kingIsArmed (gsRules gs)
      _                        -> False
  where
    board = gsBoard gs

-- | Whether a piece at the given coordinates can be captured by the given side.
-- Kings are handled separately (need surrounding), so they're excluded here.
canBeCaptured :: GameState -> Coords -> Side -> Bool
canBeCaptured gs coords side =
  let board = gsBoard gs
      p     = pieceAt board coords
  in case (side, p) of
    (AttackerSide, Defender) -> True   -- attackers capture defenders (not king)
    (DefenderSide, Attacker) -> True   -- defenders capture attackers
    _                        -> False

-- | Whether a square is an empty base (corner or empty throne).
isEmptyBase :: GameState -> Coords -> Bool
isEmptyBase gs coords =
  isBase gs coords && isEmpty (gsBoard gs) coords

-- | After a piece moves to @landing@, check all captures.
-- Standard sandwich captures in 4 directions, plus shield walls if enabled.
checkCaptures :: GameState -> Coords -> [Coords]
checkCaptures gs landing =
  let side    = turnSide gs
      -- Standard sandwich captures
      sandwiches = concatMap (checkSandwich gs landing side) dir4
      -- King capture check
      kingCaps = checkKingCapture gs landing side
      -- Shield wall captures
      walls = if shieldWalls (gsRules gs)
              then checkShieldWalls gs landing
              else []
  in sandwiches ++ kingCaps ++ walls

-- | Check one direction from the landing square for a sandwich capture.
checkSandwich :: GameState -> Coords -> Side -> (Int, Int) -> [Coords]
checkSandwich gs landing side (dr, dc) =
  let board  = gsBoard gs
      mid    = Coords (row landing + dr) (col landing + dc)
      flank  = Coords (row landing + 2 * dr) (col landing + 2 * dc)
  in if insideBounds board mid
        && insideBounds board flank
        && canHelpCapture gs flank side
        && canBeCaptured gs mid side
     then [mid]
     else []

-- | Check if the king is captured. Looks at all 4 neighbors of the landing
-- square; if one is the king, check if the king is surrounded on enough sides.
--
-- Where two attackers are enough, he falls like a soldier: the piece that moved
-- closes a trap with an attacker or empty corner on his far side. On the throne
-- or next to it he has to be surrounded.
checkKingCapture :: GameState -> Coords -> Side -> [Coords]
checkKingCapture gs landing side
  | side /= AttackerSide = []  -- only attackers can capture the king
  | otherwise = concatMap checkNeighbor dir4
  where
    board  = gsBoard gs
    needed = attackerCountToCapture (gsRules gs)

    checkNeighbor (dr, dc)
      | not (insideBounds board kingPos && isKing board kingPos) = []
      | captured  = [kingPos]
      | otherwise = []
      where
        kingPos = Coords (row landing + dr) (col landing + dc)
        farSide = Coords (row kingPos + dr) (col kingPos + dc)
        helps c = canHelpCapture gs c AttackerSide
        captured
          | needed == 2 && not (nearThrone kingPos) = helps farSide
          | otherwise = all helps (neighbours kingPos)

    neighbours pos = [ Coords (row pos + dr) (col pos + dc) | (dr, dc) <- dir4 ]
    nearThrone pos = any (isCenter board) (pos : neighbours pos)

-- | Shield wall captures. A run of two or more enemy pieces along a board
-- edge can be captured together if each has a friendly piece behind it (one
-- row/column inward) and the run is terminated by a friendly piece or capture
-- helper on the edge at both ends. A piece landing on the edge to cap the run
-- completes it. Under 'shieldWallsFromFront' so does a piece landing in the
-- inward support square, to supply the last piece of backing the run needed.
-- The king is immune to shield wall capture.
--
-- The two-piece minimum matters. A lone edge piece bracketed on the edge is
-- an ordinary sandwich, and 'checkSandwich' already handles it -- but only
-- when the moving piece is one of the two brackets. Letting a run of one
-- through here would also fire on the support move, capturing a piece that
-- walked into a standing bracket (which is safe) because an unrelated piece
-- later stepped in behind it.
checkShieldWalls :: GameState -> Coords -> [Coords]
checkShieldWalls gs landing =
  let board = gsBoard gs
      n     = boardSize board
      side  = turnSide gs
      opp   = case side of AttackerSide -> DefenderSide; DefenderSide -> AttackerSide
      lr    = row landing
      lc    = col landing
      -- Landing caps a run along a horizontal (top/bottom) edge.
      hCaps = if lr == 0 || lr == n - 1
              then let rowBehind = if lr == n - 1 then n - 2 else 1
                   in scanEdge gs side opp lr lc (-1) rowBehind True
                   ++ scanEdge gs side opp lr lc 1    rowBehind True
              else []
      -- Landing caps a run along a vertical (left/right) edge.
      vCaps = if lc == 0 || lc == n - 1
              then let colBehind = if lc == n - 1 then n - 2 else 1
                   in scanEdge gs side opp lc lr (-1) colBehind False
                   ++ scanEdge gs side opp lc lr 1    colBehind False
              else []
      -- Landing supplies inward support for a run on the row just outside it.
      hSupport = concatMap (\edgeRow -> supportRun gs side opp edgeRow lr lc True)
                            (supportedEdges lr n)
      -- Landing supplies inward support for a run on the column just outside it.
      vSupport = concatMap (\edgeCol -> supportRun gs side opp edgeCol lc lr False)
                            (supportedEdges lc n)
  in hCaps ++ vCaps ++ (if shieldWallsFromFront (gsRules gs) then hSupport ++ vSupport else [])

-- | If @pos@ is one square inward from a board edge, the index of that edge.
supportedEdges :: Int -> Int -> [Int]
supportedEdges pos n
  | pos == 1     = [0]
  | pos == n - 2 = [n - 1]
  | otherwise    = []

-- | @landing@ sits at @behindIdx@, one square inward from @edgeIdx@, and just
-- supplied support for whatever piece is on the edge at @anchorPos@. If
-- that's a supported enemy piece, walk outward in both directions along the
-- edge to find the full contiguous run, and capture the whole run if both
-- ends are terminated by a friendly capture helper.
supportRun :: GameState -> Side -> Side -> Int -> Int -> Int -> Bool -> [Coords]
supportRun gs side opp edgeIdx behindIdx anchorPos isHorizontal
  | not (insideBounds board anchorCoords) = []
  | sideOfPiece (pieceAt board anchorCoords) /= Just opp = []
  | isKing board anchorCoords = []
  | otherwise =
      let (leftPieces,  leftEnd)  = walk (-1)
          (rightPieces, rightEnd) = walk 1
          wall = leftPieces ++ [anchorCoords] ++ rightPieces
          endOk p = insideBounds board (mkCoords p) && canHelpCapture gs (mkCoords p) side
      in if length wall >= 2 && endOk leftEnd && endOk rightEnd
         then wall
         else []
  where
    board = gsBoard gs
    mkCoords p = if isHorizontal then Coords edgeIdx p else Coords p edgeIdx
    mkBehind p = if isHorizontal then Coords behindIdx p else Coords p behindIdx
    anchorCoords = mkCoords anchorPos

    walk delta = collect (anchorPos + delta) []
      where
        collect p acc
          | not (insideBounds board (mkCoords p)) = (acc, p)
          | sideOfPiece (pieceAt board (mkCoords p)) /= Just opp = (acc, p)
          | not (insideBounds board (mkBehind p)) = (acc, p)
          | not (canHelpCapture gs (mkBehind p) side) = (acc, p)
          | isKing board (mkCoords p) = (acc, p)
          | otherwise = collect (p + delta) (mkCoords p : acc)

-- | Scan along an edge from the landing position in one direction,
-- collecting capturable enemy pieces. The scan continues while:
--   1. The next position on the edge is an opponent piece (not king)
--   2. The position behind it (one row/col inward) has a capture helper
-- If at least two pieces were collected and the scan terminates at a friendly
-- capture helper on the edge, all collected pieces are captured. Otherwise
-- nothing is captured -- a single bracketed piece is left to 'checkSandwich'.
--
-- @isHorizontal@: True = scanning columns along a row edge,
--                 False = scanning rows along a column edge
scanEdge :: GameState -> Side -> Side -> Int -> Int -> Int -> Int -> Bool -> [Coords]
scanEdge gs side opp edgeIdx startPos delta behindIdx isHorizontal =
  let board = gsBoard gs
      mkCoords pos = if isHorizontal
                     then Coords edgeIdx pos
                     else Coords pos edgeIdx
      mkBehind pos = if isHorizontal
                     then Coords behindIdx pos
                     else Coords pos behindIdx

      -- Walk along the edge collecting opponent pieces
      collect pos acc
        | not (insideBounds board (mkCoords pos)) = (acc, pos)
        | sideOfPiece (pieceAt board (mkCoords pos)) /= Just opp = (acc, pos)
        | not (insideBounds board (mkBehind pos)) = (acc, pos)
        | not (canHelpCapture gs (mkBehind pos) side) = (acc, pos)
        | isKing board (mkCoords pos) && not (shieldWallsPastKing (gsRules gs)) = (acc, pos)
        | otherwise = collect (pos + delta) (mkCoords pos : acc)

      (captured, endPos) = collect (startPos + delta) []

      -- Check if the run is terminated by a friendly capture helper
      endCoords = mkCoords endPos
  in if length captured >= 2
        && insideBounds board endCoords
        && canHelpCapture gs endCoords side
     then filter (not . isKing board) captured  -- the king is immune
     else []
