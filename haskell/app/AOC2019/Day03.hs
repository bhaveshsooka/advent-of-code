module AOC2019.Day03 (
  part1,
  part2,
)
where

import Data.List ((\\))
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Text.Parsec qualified as P
import Util.GridUtils.Coord (Coord (..), manhattanDistance)
import Util.ParseUtils (parseAoCInput)

part1 :: T.Text -> Int
part1 input = minimum distances
 where
  (wire1, wire2) = parseWirePaths input
  centralPort = Coord 1 1
  wire1Lines = dirPathToLines wire1 centralPort
  wire2Lines = dirPathToLines wire2 centralPort
  lineCombinations = [(l1, l2) | l1 <- wire1Lines, l2 <- wire2Lines]
  intersections = mapMaybe (uncurry getIntersection) lineCombinations \\ [centralPort]
  distances = manhattanDistance centralPort <$> intersections

part2 :: T.Text -> Int
part2 input = 0

data WireDir
  = R Int
  | L Int
  | U Int
  | D Int
  deriving (Show)

type WirePath = [WireDir]

type WirePaths = (WirePath, WirePath)

type GridLine = (Coord, Coord)

dirPathToLines :: WirePath -> Coord -> [GridLine]
dirPathToLines arr centralPort = dirPathToLinesInner arr centralPort []
 where
  dirPathToLinesInner [] _ gridLines = gridLines
  dirPathToLinesInner (d : ds) cur@(Coord cx cy) gridLines = dirPathToLinesInner ds next $ (cur, next) : gridLines
   where
    next =
      case d of
        R n -> Coord (cx + n) cy
        L n -> Coord (cx - n) cy
        U n -> Coord cx (cy + n)
        D n -> Coord cx (cy - n)

getIntersection :: GridLine -> GridLine -> Maybe Coord
getIntersection (Coord x1 y1, Coord x2 y2) (Coord x3 y3, Coord x4 y4)
  | denom == 0 = Nothing
  | 0 <= t && t <= d && 0 <= u && u <= d =
      Just $ Coord (x1 + (t * (x2 - x1)) `quot` d) (y1 + (t * (y2 - y1)) `quot` d)
  | otherwise = Nothing
 where
  denom = (x1 - x2) * (y3 - y4) - (y1 - y2) * (x3 - x4)
  s = signum denom
  d = denom * s
  t = ((x1 - x3) * (y3 - y4) - (y1 - y3) * (x3 - x4)) * s
  u = (-1) * ((x1 - x2) * (y1 - y3) - (y1 - y2) * (x1 - x3)) * s

parseWirePaths :: T.Text -> WirePaths
parseWirePaths input = parseAoCInput input wiresPathParser "wiresPathParser"
 where
  numParser = read <$> P.many1 P.digit
  rParser = R <$> (P.char 'R' *> numParser)
  lParser = L <$> (P.char 'L' *> numParser)
  uParser = U <$> (P.char 'U' *> numParser)
  dParser = D <$> (P.char 'D' *> numParser)
  dirParser = P.choice $ P.try <$> [rParser, lParser, uParser, dParser]
  wirePathParser = dirParser `P.sepBy1` P.char ','
  wiresPathParser = (,) <$> wirePathParser <* P.newline <*> wirePathParser

-- <!- Wire 1: R8,U5,L5,D3 -->
-- (1,1), (9,1), (9,6), (4,6), (4,3)
--
-- <!-- Wire 2: U7,R6,D4,L4 -->
-- (1,1), (1,8), (7,8), (7,4), (3,4)
--
-- <!-- Intersections -->
-- (7,6)
-- (4,4)
--
--
-- ...........
-- .+-----+...
-- .|.....|...
-- .|..+--X-+.
-- .|..|..|.|.
-- .|.-X--+.|.
-- .|..|....|.
-- .|.......|.
-- .o-------+.
-- ...........
--
--
--
-- line 9 6, 4 6
-- line 7 8, 7 4
