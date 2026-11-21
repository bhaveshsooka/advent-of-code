module AOC2023.Day05
  ( part1,
    part2,
  )
where

import Control.Applicative (liftA3)
import Control.Parallel.Strategies (parListChunk, rdeepseq, using)
import Data.Text qualified as T
import Text.Parsec qualified as P
import Util.ListUtils (chunksOf)
import Util.ParseUtils (parseAoCInput)

part1 :: T.Text -> Int
part1 input = minimum $ getlocation <$> seeds almanac
  where
    almanac = parseAlmanac input
    getsoil = findInMap (seed2soil almanac)
    getfertilizer x = findInMap (soil2fertilizer almanac) (getsoil x)
    getwater x = findInMap (fertilizer2water almanac) (getfertilizer x)
    getlight x = findInMap (water2light almanac) (getwater x)
    gettemp x = findInMap (light2temp almanac) (getlight x)
    gethumidity x = findInMap (temp2humidity almanac) (gettemp x)
    getlocation x = findInMap (humidity2location almanac) (gethumidity x)

part2 :: T.Text -> Int
part2 input = minimum $ concat locRanges
  where
    almanac = parseAlmanac input
    getsoil = findInMap (seed2soil almanac)
    getfertilizer x = findInMap (soil2fertilizer almanac) (getsoil x)
    getwater x = findInMap (fertilizer2water almanac) (getfertilizer x)
    getlight x = findInMap (water2light almanac) (getwater x)
    gettemp x = findInMap (light2temp almanac) (getlight x)
    gethumidity x = findInMap (temp2humidity almanac) (gettemp x)
    getlocation x = findInMap (humidity2location almanac) (gethumidity x)

    seedRanges = foldr toRange [] $ chunksOf 2 (seeds almanac)
    locRanges = (getLocForRange <$> seedRanges) `using` parListChunk 8 rdeepseq
    toRange [s, l] acc = (s, s + l - 1) : acc
    toRange _ acc = acc

    getLocForRange (s, e) =
      (getlocation <$> [s .. e]) `using` parListChunk 2048 rdeepseq

findInMap :: [Range] -> Int -> Int
findInMap [] v = v
findInMap (Range d s l : rs) v =
  if v >= s && v < s + l
    then d + (v - s)
    else findInMap rs v

type SourceStart = Int

type TargetStart = Int

type Length = Int

data Range = Range TargetStart SourceStart Length
  deriving (Show)

data Almanac = Almanac
  { seeds :: [Int],
    seed2soil :: [Range],
    soil2fertilizer :: [Range],
    fertilizer2water :: [Range],
    water2light :: [Range],
    light2temp :: [Range],
    temp2humidity :: [Range],
    humidity2location :: [Range]
  }
  deriving (Show)

parseAlmanac :: T.Text -> Almanac
parseAlmanac input = parseAoCInput input almanacParser "almanacParser"
  where
    numParser = read <$> P.many1 P.digit
    seedsParser = P.string "seeds: " *> P.sepBy numParser (P.char ' ') <* P.newline
    rangeParser =
      liftA3
        Range
        (numParser <* P.space)
        (numParser <* P.space)
        (numParser <* P.optional P.newline)
    headingParser s = P.string s *> P.optional P.newline
    seed2soilParser = headingParser "seed-to-soil map:" *> P.many1 rangeParser
    soil2fertilizerParser = headingParser "soil-to-fertilizer map:" *> P.many1 rangeParser
    fertilizer2waterParser = headingParser "fertilizer-to-water map:" *> P.many1 rangeParser
    water2lightParser = headingParser "water-to-light map:" *> P.many1 rangeParser
    light2tempParser = headingParser "light-to-temperature map:" *> P.many1 rangeParser
    temp2humidityParser = headingParser "temperature-to-humidity map:" *> P.many1 rangeParser
    humidity2locationParser = headingParser "humidity-to-location map:" *> P.many1 rangeParser
    almanacParser =
      Almanac
        <$> (seedsParser <* P.newline)
        <*> (seed2soilParser <* P.newline)
        <*> (soil2fertilizerParser <* P.newline)
        <*> (fertilizer2waterParser <* P.newline)
        <*> (water2lightParser <* P.newline)
        <*> (light2tempParser <* P.newline)
        <*> (temp2humidityParser <* P.newline)
        <*> (humidity2locationParser <* P.optional P.newline)