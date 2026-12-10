module AOC2026.Day07 (
  part1,
  part2,
)
where

import Data.Map qualified as M
import Data.Text qualified as T
import Text.Parsec qualified as P
import Util.ParseUtils (parseAoCInput)

part1 :: T.Text -> String
part1 input = (show . fst $ shovel) <> "," <> (show . snd $ shovel)
 where
  shovel = positions M.! "SHOVEL"
  positions = findPositions . parseInstructions $ input

part2 :: T.Text -> String
part2 input = ""
 where
  positions = findPositions . parseInstructions $ input

data Instruction
  = DIRECT (Int, Int)
  | DELTA (Int, Int) String
  | BETWEEN (String, String)
  deriving (Show)

type Instructions = M.Map String Instruction

type Cache = M.Map String (Int, Int)

findPositions :: Instructions -> Cache
findPositions instructions = positions
 where
  positions = M.map eval instructions
  eval (DIRECT p) = p
  eval (DELTA d k) = shiftBy (positions M.! k) d
  eval (BETWEEN (k1, k2)) = shiftMiddle (positions M.! k1) (positions M.! k2)
  shiftBy (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
  shiftMiddle (x1, y1) (x2, y2) = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

-- solveOne :: M.Map String (Int, Int) -> (String, Instruction) -> Maybe (String, (Int, Int))
-- solveOne cache

parseInstructions :: T.Text -> Instructions
parseInstructions input = M.fromList instructions
 where
  instructions = parseAoCInput input instructionsParser "parseInstructions:hs:2026:07"
  numParser =
    P.choice
      [ read <$> P.many1 P.digit
      , read <$> (P.char '+' *> P.many1 P.digit)
      , negate . read <$> (P.char '-' *> P.many1 P.digit)
      ]
  directParser =
    (,)
      <$> (P.many1 P.letter <* P.string " is at ")
      <*> ( DIRECT
              <$> ((,) <$> numParser <* P.char ',' <*> numParser)
          )
  deltaParser =
    (,)
      <$> (P.many1 P.letter <* P.string " is ")
      <*> ( DELTA
              <$> ((,) <$> numParser <* P.char ',' <*> numParser)
              <*> (P.string " from " *> P.many1 P.letter)
          )
  betweenParser =
    (,)
      <$> (P.many1 P.letter <* P.string " is between ")
      <*> ( BETWEEN
              <$> ((,) <$> (P.many1 P.letter <* P.string " and ") <*> P.many1 P.letter)
          )
  instructionParser = P.choice $ P.try <$> [directParser, deltaParser, betweenParser]
  instructionsParser = P.many1 $ instructionParser <* P.optional P.newline
