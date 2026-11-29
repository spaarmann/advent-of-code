module Main (main) where

import Day1 (day1)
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
    -- MARK:DAYS
    _ -> exitFailure
