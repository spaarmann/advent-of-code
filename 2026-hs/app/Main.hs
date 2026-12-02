module Main (main) where

import Day1 (day1)
import Day2 (day2)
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
    -- MARK:DAYS
    _ -> exitFailure
