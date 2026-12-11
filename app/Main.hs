module Main (main) where

import System.Environment (getArgs)
import System.Exit (die)
import Text.Printf (printf)
import Text.Read (readMaybe)
import qualified Year2026.Day01 as Day01
import qualified Year2026.Day02 as Day02
import qualified Year2026.Day03 as Day03
import qualified Year2026.Day04 as Day04
import qualified Year2026.Day05 as Day05
import qualified Year2026.Day06 as Day06
import qualified Year2026.Day07 as Day07

main :: IO ()
main = do
  args <- getArgs
  case args of
    [yearText, dayText] -> runDay yearText dayText Nothing
    [yearText, dayText, path] -> runDay yearText dayText (Just path)
    _ -> die usage

runDay :: String -> String -> Maybe FilePath -> IO ()
runDay yearText dayText inputPath =
  case (readMaybe yearText, readMaybe dayText) of
    (Just year, Just day)
      | day >= 1 && day <= 25 ->
          case solution year day of
            Nothing -> die (printf "No solution registered for %d day %02d" year day)
            Just solve -> do
              let path = maybe (printf "inputs/%d/day%02d.txt" year day) id inputPath
              input <- readFile path
              case solve input of
                Left message -> die message
                Right (answer1, answer2) -> do
                  putStrLn ("Part 1: " ++ answer1)
                  putStrLn ("Part 2: " ++ answer2)
    _ -> die usage

type Solution = String -> Either String (String, String)

solution :: Int -> Int -> Maybe Solution
solution 2026 1 = Just Day01.solve
solution 2026 2 = Just Day02.solve
solution 2026 3 = Just Day03.solve
solution 2026 4 = Just Day04.solve
solution 2026 5 = Just Day05.solve
solution 2026 6 = Just Day06.solve
solution 2026 7 = Just Day07.solve
solution _ _ = Nothing

usage :: String
usage = "Usage: aoc YEAR DAY [INPUT_FILE]"
