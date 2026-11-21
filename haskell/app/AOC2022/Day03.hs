module AOC2022.Day03
  ( part1,
    part2,
  )
where

import Data.List (elemIndex, intersect, nub)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Util.ListUtils (chunksOf)

part1 :: T.Text -> Int
part1 input = foldr (\c acc -> acc + getPriority c) 0 commonItems
  where
    getPriority c = fromMaybe 0 (elemIndex c itemTypes)
    itemTypes = "0abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
    commonItems = foldr commonItemCounter [] rucksacks
    commonItemCounter r acc = acc ++ nub (c1 `intersect` c2)
      where
        (c1, c2) = splitAt (length r `div` 2) r
    rucksacks = T.unpack <$> T.lines input

part2 :: T.Text -> Int
part2 input = sum $ (getPriority . safeHead) . foldr1 intersect <$> groupsOfThree
  where
    getPriority c = fromMaybe 0 (elemIndex c itemTypes)
    itemTypes = "0abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
    groupsOfThree = chunksOf 3 rucksacks
    rucksacks = T.unpack <$> T.lines input
    safeHead xs = case xs of [] -> '0'; (x : _) -> x
