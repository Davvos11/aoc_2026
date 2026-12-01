module Day01 (part1, part2) where

import Data.List
import Data.Ord

part1 :: String -> Int
part1 xs = a * b * c
  where
    [(_, a), (_, b), (_, c)] = take 3 $ sortOn Down $ countItems xs

part2 :: String -> Int
part2 xs = a * b * c
  where
    [(_, a), (_, b), (_, c)] = take 3 $ sort $ countItems xs

countItems :: String -> [(Int, Int)]
countItems = map (\xs -> (length xs, head xs)) . group . sort . map read . lines
