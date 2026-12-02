{-# LANGUAGE AllowAmbiguousTypes #-}

module Lib
    ( Day(..)
    , runExamples
    , runInput
    , withParsec
    , findIndex'
    ) where

import Data.Kind
import Text.Parsec (Parsec, parse)
import Data.List (findIndex, dropWhileEnd)
import Data.Maybe (fromJust)
import GHC.Stack (HasCallStack)

class Day d where
  dayNum :: d -> Int
  examples :: d -> [(String, Int, Int)]
  examples = const []
  type Input d :: Type
  parseInput :: d -> String -> Input d
  part1 :: d -> Input d -> Int
  part2 :: d -> Input d -> Int
  examples1 :: d -> [(String, Int)]
  examples1 = map (\(i, o1, _) -> (i, o1)) . examples
  examples2 :: d -> [(String, Int)]
  examples2 = map (\(i, _, o2) -> (i, o2)) . examples

runExamples :: (Day d) => d -> IO ()
runExamples d = do
  putStrLn $ "Day " ++ show (dayNum d) ++ " Examples"
  putStrLn $ "  Part 1"
  mapM_ (runExample d part1) (examples1 d)
  putStrLn $ "  Part 2"
  mapM_ (runExample d part2) (examples2 d)

runExample :: (Day d) => d -> (d -> Input d -> Int) -> (String, Int) -> IO ()
runExample d f (input, expected) = do
  putStr "    Example: "
  let inp = parseInput d input
      res = f d inp
  putStrLn $ "result = " ++ show res ++ ", expected " ++ show expected

runInput :: (Day d) => d -> IO ()
runInput d = do
  putStrLn $ "Day " ++ show (dayNum d)
  let path = "input/day" ++ show (dayNum d)
  inputText <- readFile path
  let trimmedText = dropWhileEnd (== '\n') inputText
      input = parseInput d trimmedText
      p1 = part1 d input
      p2 = part2 d input
  putStrLn $ "    part1 = " ++ show p1
  putStrLn $ "    part2 = " ++ show p2


-- Various wrappers and utilities that are partial to avoid dealing with
-- unwrapping optional results all the time.

withParsec :: Parsec String () a -> String -> a
withParsec p input = 
  case parse p "" input of
    Left e -> error (show e)
    Right o -> o

findIndex' :: HasCallStack => (a -> Bool) -> [a] -> Int
findIndex' = (fromJust .) . findIndex
