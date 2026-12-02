module Day02 (part1, part2) where

import Data.List
import Data.Char

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

waypoints :: String
waypoints = "roygbv"

getDistance :: Char -> Int -> Int
getDistance c i = getDistance' c 0 $ (drop (i `mod` length waypoints) waypoints) ++ waypoints

getDistance' :: Char -> Int -> String -> Int
getDistance' _ _ [] = error "not found"
getDistance' c i (x : xs) = if c == x then value else getDistance' c (i + 1) xs
  where value = if i == 0 then 6 else i

part1 :: String -> Int
part1 x = part1' (trim x) 0

part1' :: String -> Int -> Int
part1' [] _ = 0
part1' (char : chars) i = dist + part1' chars (i + dist)
  where
    dist = getDistance char i

part2 :: String -> Int
part2 = const 0
