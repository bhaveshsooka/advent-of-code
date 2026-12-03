module AOC2026.Day03 (
  part1,
  part2,
)
where

import Data.Text qualified as T
import Data.Vector qualified as V
import Util.GridUtils.Coord (Coord (Coord))
import Util.GridUtils.Grid qualified as G

part1 :: T.Text -> Int
part1 input = foldr (\(e, _) acc -> acc + countSquares gridInfo e) 0 topLefts
 where
  topLefts = V.filter (\(_, c') -> c' == '#') g
  gridInfo@(g, _, _) = G.parseGrid id input

-- part2 :: T.Text -> Int
part2 input = length possibleSquares
 where
  possibleSquares =
    [ (c1, c2)
    | c1@(Coord x1 y1, _) <- trees
    , c2@(Coord x2 y2, _) <- trees
    , c1 /= c2
    ]
  trees = V.toList $ V.filter (\(_, c') -> c' == '#') g
  gridInfo@(g, _, _) = G.parseGrid id input

countSquares :: G.GridInfo Char -> Coord -> Int
countSquares gi@(grid, _, _) (Coord x y) = foldr (\p acc -> if isSquare p then acc + 1 else acc) 0 rightPoints
 where
  rightPoints = V.filter (\(Coord x' y', c') -> x == x' && y' > y && c' == '#') grid
  isSquare (Coord _ ry, _) =
    (G.inBounds gi bottomLeft && G.inBounds gi bottomRight) && (G.findValByCoord gi (Coord (x + ry - y) y) == '#' && G.findValByCoord gi (Coord (x + ry - y) ry) == '#')
   where
    bottomLeft = Coord (x + ry - y) y
    bottomRight = Coord (x + ry - y) ry
