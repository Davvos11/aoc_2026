module Main (main) where

import Control.Monad (unless)
import Runner (checkExamplesFor)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.IO (hSetEncoding, stdout, utf8)
import Text.Read (readMaybe)

-- Usage: cabal test                        (all days)
--        cabal test --test-options="2 3"   (only days 2 and 3)
main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- getArgs
  days <- maybe (die "usage: examples [DAY ...]") pure (mapM readMaybe args)
  ok <- checkExamplesFor days
  unless ok exitFailure
