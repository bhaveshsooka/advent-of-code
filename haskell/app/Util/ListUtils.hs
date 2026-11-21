module Util.ListUtils
  ( combinations,
    chunksOf,
    slidingWindow,
  )
where

-- implementation of N choose K combinations
-- combinations 2 [1,2,3] -> [[1,2],[1,3],[2,3]]
combinations :: Int -> [a] -> [[a]]
combinations 0 _ = [[]]
combinations _ [] = []
combinations n (x : xs) = map (x :) (combinations (n - 1) xs) ++ combinations n xs

-- chunksOf 3 [1,2,3,4,5,6,7] -> [[1,2,3],[4,5,6],[7]]
chunksOf :: Int -> [a] -> [[a]]
chunksOf n xs = chunksOf' xs []
  where
    chunksOf' [] acc = acc
    chunksOf' xs' acc = chunksOf' (drop n xs') (acc ++ [take n xs'])

-- slidingWindow 3 1 [1,2,3,4,5] -> [[1,2,3],[2,3,4],[3,4,5]]
slidingWindow :: Int -> Int -> [a] -> [[a]]
slidingWindow size step xs
  | length window < size = []
  | otherwise = window : slidingWindow size step (drop step xs)
  where
    window = take size xs
