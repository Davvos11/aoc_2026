module Day03 (part1, part2) where

import Data.List

part1 :: String -> Int
part1 = sum . map (\(y, x, grid) -> isSquare y x grid) . withCoords . lines

withCoords :: [[a]] -> [(Int, Int, [[a]])]
withCoords grid = [(y, x, grid) | (y, row) <- zip [0 ..] grid, (x, _) <- zip [0 ..] row]

isSquare :: Int -> Int -> [[Char]] -> Int
isSquare y x grid = if row !! x == '#' then squares else 0
  where
    row = grid !! y
    col = transpose grid !! x
    nextXs = getSquares 1 $ drop (x + 1) row
    nextYs = getSquares 1 $ drop (y + 1) col
    candidates = intersect nextXs nextYs
    cells = map (\i -> grid !! (y + i) !! (x + i)) candidates
    squares = length $ filter (== '#') cells

getSquares :: Int -> [Char] -> [Int]
getSquares _ [] = []
getSquares start ('#' : xs) = start : getSquares (start + 1) xs
getSquares start (_ : xs) = getSquares (start + 1) xs

part2 :: String -> Int
part2 = const 0
