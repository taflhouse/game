-- | Games and positions with their results, as the engine sees them. They are
-- kept in e2e/games.txt, where the end-to-end tests put the same moves through
-- the database's copy of the rules.
module Games (gameLines, positionLines, savedLines) where

import Data.Bits (shiftR, xor)
import Data.List (foldl', intercalate, maximumBy, unfoldr)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Text as T
import qualified Data.Vector as V
import Data.Word (Word64)

import Tafl.Board
import Tafl.Game (GameResult(..), GameState(..), act, initialStateFor)
import Tafl.Game.Move (getPossibleActions)
import Tafl.Game.State (isBase, turnSide)
import Tafl.Rules (BoardVariant(..), currentRulesVersion, variantSlug)

-- | An endless supply of numbers, the same for the same seed.
type Dice = [Int]

dice :: Int -> Dice
dice seed = unfoldr (\s -> Just (out s, s + 0x9E3779B97F4A7C15)) (fromIntegral seed * 0xD1342543DE82EF95)
  where
    out s0 = fromIntegral ((s3 :: Word64) `shiftR` 2)
      where
        s1 = (s0 `xor` (s0 `shiftR` 30)) * 0xBF58476D1CE4E5B9
        s2 = (s1 `xor` (s1 `shiftR` 27)) * 0x94D049BB133111EB
        s3 = s2 `xor` (s2 `shiftR` 31)

pick :: Int -> [a] -> a
pick d xs = xs !! (d `mod` length xs)

kinds :: [(BoardVariant, Int)]
kinds = [ (variant, version) | variant <- [minBound .. maxBound], version <- [1 .. currentRulesVersion] ]

-- | A game for each seed, some of them aimless and others with captures, wins
-- and repeated positions sought out.
gameLines :: [Int] -> [String]
gameLines = map game
  where
    game seed = unwords
      [ "game", T.unpack (variantSlug variant), show version, concatMap showMove (gsActions end)
      , show (length (getPossibleActions end)), showBoard (gsBoard end), showResult end ]
      where
        (variant, version) = kinds !! (seed `mod` length kinds)
        d0 : d1 : d2 : rest = dice seed
        end = play (20 + d0 `mod` 180) (d1 `mod` 3) (pick d2 [0, 0, 10, 60]) rest (initialStateFor version variant)

    play :: Int -> Int -> Int -> Dice -> GameState -> GameState
    play turns keen shuffling ds gs
      | turns <= 0 || finished (gsResult gs) = gs
      | otherwise = play (turns - 1) keen shuffling later (act gs move)
      where
        (chance, later) = splitAt 8 ds
        moves = getPossibleActions gs
        back = case drop 1 (reverse (gsActions gs)) of
          MoveAction f t : _ | MoveAction t f `elem` moves -> [MoveAction t f]
          _ -> []
        sample = take (1 + 2 * keen) (map (`pick` moves) (drop 1 chance))
        worth m = let g = act gs m
                  in (if winner (gsResult g) == Just (turnSide gs) then 100 else length (gsCaptures g)) :: Int
        move = case back of
          m : _ | any ((< shuffling) . (`mod` 100)) (take 1 chance) -> m
          _ -> maximumBy (comparing worth) sample

-- | A made-up position for each seed, and what one move makes of it. Real games
-- seldom reach the forts, rings and shield walls that these are full of.
positionLines :: [Int] -> [String]
positionLines = concatMap position
  where
    position seed
      | null moves = []
      | otherwise = pure $ unwords
          [ "position", T.unpack (variantSlug variant), show version
          , if turnSide gs == AttackerSide then "attacker" else "defender"
          , showBoard (gsBoard gs), showMove move, show (length moves)
          , showBoard (gsBoard end), showResult end ]
      where
        (variant, version) = kinds !! (seed `mod` length kinds)
        d0 : d1 : d2 : d3 : d4 : d5 : rest = dice seed
        start = initialStateFor version variant
        n = boardSize (gsBoard start)
        free = [ Coords r c | r <- [0 .. n - 1], c <- [0 .. n - 1], not (isBase start (Coords r c)) ]
        edge = filter (\(Coords r c) -> r `elem` [0, n - 1] || c `elem` [0, n - 1]) free
        king = if d0 `mod` 3 == 0 then pick d1 free else pick d1 edge
        apart (Coords r c) (Coords r' c') = max (abs (r - r')) (abs (c - c'))
        size = 1 + d2 `mod` 3
        square coords d
          | coords == king = King
          | isBase start coords = Empty
          | otherwise = case d3 `mod` 4 of
              -- A wall around the king, with pieces missing here and there.
              0 | apart king coords == size -> often Defender
                | apart king coords < size  -> seldom Defender
                | otherwise                 -> seldom Attacker
              1 | apart king coords == size -> often Attacker
                | apart king coords < size  -> pick d [Empty, Empty, Defender]
                | otherwise                 -> seldom Attacker
              -- Rows along the edges, with the other side behind them.
              2 | coords `elem` edge        -> pick d ([Empty] ++ replicate 5 inRow ++ [behind])
                | any (\e -> apart e coords == 1) edge -> pick d [behind, behind, behind, Empty]
                | otherwise                 -> seldom inRow
              _ -> pick d (replicate (1 + d5 `mod` 6) Empty ++ [Attacker, Defender])
          where
            often p = if d `mod` 12 == 0 then Empty else p
            seldom p = if d `mod` 10 == 0 then p else Empty
        (inRow, behind) = if even d5 then (Attacker, Defender) else (Defender, Attacker)
        board = V.generate n (\r -> V.generate n (\c -> square (Coords r c) (rest !! (r * n + c))))
        gs = start { gsBoard = board, gsTurn = d4 `mod` 2, gsBoardHistory = Map.empty }
        moves = getPossibleActions gs
        decisive = filter (\m -> let g = act gs m in finished (gsResult g) || not (null (gsCaptures g))) moves
        move | even (d4 `div` 2) && not (null decisive) = pick (d4 `div` 4) decisive
             | otherwise = pick (d4 `div` 4) moves
        end = act gs move

-- | A selection small enough to keep, with some of every kind of ending.
savedLines :: [String]
savedLines = few 6 (gameLines [0 .. 269]) ++ few 14 (positionLines [0 .. 1799])
  where
    few most = concat . reverse . snd . foldl' step (Map.empty, [])
      where
        step (seen, kept) line
          | count < most = (Map.insert key (count + 1) seen, [line] : kept)
          | otherwise    = (seen, kept)
          where
            count = Map.findWithDefault (0 :: Int) key seen
            key = (words line !! 1, words line !! 2, last (words line))

showMove :: MoveAction -> String
showMove (MoveAction (Coords a b) (Coords c d)) = map (\i -> toEnum (fromEnum 'a' + i)) [a, b, c, d]

showBoard :: Board -> String
showBoard = intercalate "/" . V.toList . V.map (map piece . V.toList)
  where
    piece Empty = '.'
    piece Attacker = 'a'
    piece Defender = 'd'
    piece King = 'k'

showResult :: GameState -> String
showResult gs
  | not (finished result) = "playing"
  | otherwise = maybe "nobody" side (winner result) ++ ":" ++ map underscore (T.unpack (desc result))
  where
    result = gsResult gs
    side AttackerSide = "attacker"
    side DefenderSide = "defender"
    underscore ch = if ch == ' ' then '_' else ch
