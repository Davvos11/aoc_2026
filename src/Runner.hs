-- | Runs a day's solution against its example files and the real input.
module Runner (runDay, checkExamplesFor) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM, when)
import Data.Char (isSpace)
import Data.List (dropWhileEnd, intercalate, isPrefixOf, sort, stripPrefix)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Word (Word64)
import Day01 qualified
import Day02 qualified
import Day03 qualified
import Day04 qualified
import Day05 qualified
import Day06 qualified
import Day07 qualified
import Day08 qualified
import Day09 qualified
import Day10 qualified
import Day11 qualified
import Day12 qualified
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.Exit (die)
import GHC.Clock (getMonotonicTimeNSec)
import System.FilePath (takeBaseName, (</>))
import Text.Printf (printf)

type Solution = (String -> String, String -> String)

days :: [Solution]
days =
  [ solution Day01.part1 Day01.part2
  , solution Day02.part1 Day02.part2
  , solution Day03.part1 Day03.part2
  , solution Day04.part1 Day04.part2
  , solution Day05.part1 Day05.part2
  , solution Day06.part1 Day06.part2
  , solution Day07.part1 Day07.part2
  , solution Day08.part1 Day08.part2
  , solution Day09.part1 Day09.part2
  , solution Day10.part1 Day10.part2
  , solution Day11.part1 Day11.part2
  , solution Day12.part1 Day12.part2
  ]

solution :: (Show a, Show b) => (String -> a) -> (String -> b) -> Solution
solution p1 p2 = (display . p1, display . p2)

-- | Like 'show', but without the quotes around answers that are strings.
display :: Show a => a -> String
display x = case reads s :: [(String, String)] of
  [(str, "")] | "\"" `isPrefixOf` s -> str
  _ -> s
  where
    s = show x

lookupDay :: Int -> Maybe Solution
lookupDay day
  | day >= 1, (sol : _) <- drop (day - 1) days = Just sol
  | otherwise = Nothing

-- | Check the examples for a day, then solve the real input.
runDay :: Int -> Maybe FilePath -> IO ()
runDay day inputFile = do
  sol@(p1, p2) <- maybe (die ("no solution for day " <> show day)) pure (lookupDay day)
  _ <- checkExamples day sol
  let file = fromMaybe (printf "input/day%02d.txt" day) inputFile
  exists <- doesFileExist file
  if not exists
    then putStrLn ("No input file at " <> file)
    else do
      input <- readFile file
      _ <- evaluate (length input) -- read the whole file now, so it isn't part of the timing
      timePart 1 p1 input
      timePart 2 p2 input

-- | Solve one part and print the answer with how long it took.
timePart :: Int -> (String -> String) -> String -> IO ()
timePart n f input = do
  start <- getMonotonicTimeNSec
  answer <- evaluate (forceString (f input))
  end <- getMonotonicTimeNSec
  printf "Part %d: %s (%s)\n" n answer (formatDuration (end - start))

formatDuration :: Word64 -> String
formatDuration ns
  | ns < 1000 = printf "%d ns" ns
  | ns < 1000000 = printf "%d μs" (ns `div` 1000)
  | ns < 1000000000 = printf "%d ms" (ns `div` 1000000)
  | otherwise = printf "%.2f s" (fromIntegral ns / 1e9 :: Double)

forceString :: String -> String
forceString s = length s `seq` s

-- | Check the examples of the given days (all days when empty). True when all of them pass.
checkExamplesFor :: [Int] -> IO Bool
checkExamplesFor only = do
  results <- forM (zip [1 ..] days) $ \(day, sol) ->
    if null only || day `elem` only then checkExamples day sol else pure True
  pure (and results)

-- | An example file: expected answers, a line with @---@, then the input.
data Example = Example
  { exName :: String
  , exExpected :: [(Int, String)]
  , exInput :: String
  }

checkExamples :: Int -> Solution -> IO Bool
checkExamples day (p1, p2) = do
  files <- exampleFiles day
  results <- forM files $ \file -> do
    contents <- readFile file
    case parseExample file contents of
      Left err -> putStrLn ("✗ " <> err) >> pure False
      Right ex -> do
        parts <- forM (exExpected ex) $ \(n, want) ->
          checkPart n (if n == 1 then p1 else p2) want (exInput ex)
        printf "%-12s %s\n" (exName ex) (intercalate "   " (map fst parts))
        pure (all snd parts)
  when (not (null files)) (putStrLn "")
  pure (and results)

checkPart :: Int -> (String -> String) -> String -> String -> IO (String, Bool)
checkPart n f want input = do
  result <- try (evaluate (forceString (f input)))
  pure $ case result of
    Left err -> (printf "part %d ✗ %s" n (firstLine (show (err :: SomeException))), False)
    Right got
      | got == want -> (printf "part %d ✓ %s" n got, True)
      | otherwise -> (printf "part %d ✗ %s (expected %s)" n got want, False)
  where
    firstLine = takeWhile (/= '\n')

-- | Files in examples/ named dayNN.txt, dayNN-a.txt, dayNN-part2.txt, ...
exampleFiles :: Int -> IO [FilePath]
exampleFiles day = do
  exists <- doesDirectoryExist "examples"
  if not exists
    then pure []
    else do
      files <- listDirectory "examples"
      pure ["examples" </> f | f <- sort files, Just (c : _) <- [stripPrefix prefix f], c `elem` "-_."]
  where
    prefix = printf "day%02d" day

parseExample :: FilePath -> String -> Either String Example
parseExample path contents =
  case break ((== "---") . trim) (lines contents) of
    (header, _ : body) ->
      Right
        Example
          { exName = takeBaseName path
          , exExpected = catMaybes [(1,) <$> field "part1" header, (2,) <$> field "part2" header]
          , exInput = unlines body
          }
    _ -> Left (path <> ": no '---' line between the answers and the input")
  where
    field key header =
      case [trim v | l <- header, (k, ':' : v) <- [break (== ':') l], trim k == key] of
        (v : _) | not (null v) -> Just v
        _ -> Nothing

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
