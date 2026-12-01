module Main (main) where

import Control.Monad (unless)
import Runner (checkAllExamples)
import System.Exit (exitFailure)
import System.IO (hSetEncoding, stdout, utf8)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  ok <- checkAllExamples
  unless ok exitFailure
