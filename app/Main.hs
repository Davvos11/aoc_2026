module Main (main) where

import Runner (runDay)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hSetEncoding, stdout, utf8)
import Text.Read (readMaybe)

-- Usage: aoc DAY [INPUT_FILE]   (default input: input/dayNN.txt)
main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    [d] | Just day <- readMaybe d -> runDay day Nothing
    [d, f] | Just day <- readMaybe d -> runDay day (Just f)
    _ -> die "usage: aoc DAY [INPUT_FILE]"
