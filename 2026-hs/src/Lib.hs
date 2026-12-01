{-# LANGUAGE AllowAmbiguousTypes #-}

module Lib
    ( Day(..)
    , runExamples
    , runInput
    , withParsec
    ) where

import Data.Kind
import Text.Parsec (Parsec, parse)

type Example = (String, Int, Int)

class Day d where
  dayNum :: d -> Int
  examples :: d -> [Example]
  type Input d :: Type
  parseInput :: d -> String -> Input d
  part1 :: d -> Input d -> Int
  part2 :: d -> Input d -> Int

runExamples :: (Day d) => d -> IO ()
runExamples d = do
  putStrLn $ "Day " ++ show (dayNum d) ++ " Examples"
  mapM_ (runExample d) (examples d)

runExample :: (Day d) => d -> Example -> IO ()
runExample d (input, exp1, exp2) = do
  putStrLn "  Example"
  let inp = parseInput d input
      p1 = part1 d inp
      p2 = part2 d inp
  putStrLn $ "    part1 = " ++ show p1 ++ ", expected " ++ show exp1
  putStrLn $ "    part2 = " ++ show p2 ++ ", expected " ++ show exp2

runInput :: (Day d) => d -> IO ()
runInput d = do
  putStrLn $ "Day " ++ show (dayNum d)
  let path = "input/day" ++ show (dayNum d)
  inputText <- readFile path
  let input = parseInput d inputText
      p1 = part1 d input
      p2 = part2 d input
  putStrLn $ "    part1 = " ++ show p1
  putStrLn $ "    part2 = " ++ show p2


withParsec :: Parsec String () a -> String -> a
withParsec p input = 
  case parse p "" input of
    Left e -> error (show e)
    Right o -> o
