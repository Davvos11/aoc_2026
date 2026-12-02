module Day02 (part1, part2) where

import Data.Char
import Data.List

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

waypoints :: String
waypoints = "roygbv"

getWaypoint :: Int -> Char
getWaypoint i = waypoints !! (i `mod` length waypoints)

getDistance :: Char -> Int -> Int
getDistance c i = getDistance' c 0 $ (drop (i `mod` length waypoints) waypoints) ++ waypoints

getDistance' :: Char -> Int -> String -> Int
getDistance' _ _ [] = error "not found"
getDistance' c i (x : xs) = if c == x then value else getDistance' c (i + 1) xs
  where
    value = if i == 0 then 6 else i

part1 :: String -> Int
part1 = part1' 0 . trim

part1' :: Int -> String -> Int
part1' _ [] = 0
part1' i (char : chars) = dist + part1' (i + dist) chars
  where
    dist = getDistance char i

part2 :: String -> Int
part2 = part2' 0 . trim

getMaxDistance :: Int -> Int -> String -> (Int, Char)
getMaxDistance i m program = if waypoint `elem` program then (m, waypoint) else getMaxDistance i (m - 1) program
  where
    waypoint = getWaypoint $ i + m

part2' :: Int -> String -> Int
part2' _ [] = 0
part2' i program = dist + part2' (i + dist) program'
  where
    (dist, char) = getMaxDistance i 6 program
    program' = delete char program
