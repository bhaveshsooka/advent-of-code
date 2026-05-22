module AOC2025.Day01
  ( part1,
    part2,
  )
where

import Data.Text qualified as T
import Text.Parsec qualified as P
import Util.ParseUtils (parseAoCInput)

part1 :: T.Text -> Int
part1 input = fst $ foldl addIfZero (0, 50) (parseRotations input)
  where
    addIfZero (c, cv) rv
      | (cv + rv) `mod` 100 == 0 = (c + 1, (cv + rv) `mod` 100)
      | otherwise = (c, (cv + rv) `mod` 100)

part2 :: T.Text -> Int
part2 input = fst $ foldl addIfClick (0, 50) (parseRotations input)
  where
    addIfClick (c, cv) rv
      | (cv + rv) < 100 && (cv + rv) > 0 = (c, cv + rv)
      | (cv + rv) == 0 || (cv + rv) == 100 = (c + 1, 0)
      | (cv + rv) > 100 = (c + (cv + rv) `div` 100, (cv + rv) `mod` 100)
      | cv == 0 = (c + abs rv `div` 100, (cv + rv) `mod` 100)
      | otherwise = (c + 1 + abs ((cv + rv) `quot` 100), (cv + rv) `mod` 100)

parseRotations :: T.Text -> [Int]
parseRotations input = parseAoCInput input rotationsParser "parseRotations"
  where
    numParser = read <$> P.many1 P.digit
    leftParser = negate <$> (P.char 'L' *> numParser)
    rightParser = P.char 'R' *> numParser
    rotationParser = P.choice $ P.try <$> [leftParser, rightParser]
    rotationsParser = P.many1 $ rotationParser <* P.optional P.newline
