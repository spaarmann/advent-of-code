module Main (main) where

import Day1 (day1)
import Day2 (day2)
import Day3 (day3)
-- MARK:IMPORTS

import Lib (runExamples, runInput)
import System.Environment (getArgs)
import System.Exit (exitFailure)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["day1"] -> runInput day1
    ["day1", "e"] -> runExamples day1
    ["day2"] -> runInput day2
    ["day2", "e"] -> runExamples day2
    ["day3"] -> runInput day3
    ["day3", "e"] -> runExamples day3
    -- MARK:DAYS
    _ -> exitFailure
