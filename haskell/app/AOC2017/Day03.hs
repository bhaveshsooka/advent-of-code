module AOC2017.Day03
  ( part1,
    part2,
  )
where

import Data.Text qualified as T
import Util.GridUtils.Coord (Coord (Coord), manhattanDistance)

part1 :: T.Text -> Int
part1 input = normalize $ manhattanDistance (Coord 0 0) (sprialToCoord (read $ T.unpack input))
  where
    normalize n = if n < 0 then n + 1 else n - 1

part2 :: T.Text -> Int
part2 input = 0

sprialToCoord :: Int -> Coord
sprialToCoord n = case sector of
  0 -> Coord r o
  1 -> Coord (-o) r
  2 -> Coord (-r) (-o)
  3 -> Coord o (-r)
  _ -> Coord 0 0
  where
    r :: Int = floor ((sqrt ((fromIntegral $ n - 1) :: Double) + 1) / 2)
    n_r :: Int = n - (2 * r - 1) ^ (2 :: Int)
    o :: Int = n_r `mod` (2 * r) - r + 1
    sector :: Int = (n_r - 1) `div` (2 * r)
