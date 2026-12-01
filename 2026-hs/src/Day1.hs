module Day1
    ( Day1, day1
    ) where

import Lib (Day (..), withParsec)

import Text.Parsec
import Data.List (sortOn)

newtype Day1 = Day1 ()
day1 = Day1 ()

instance Day Day1 where
  dayNum = const 1
  examples = const [example]
  type Input Day1 = [Int]
  parseInput = const $ withParsec ((read <$> many1 digit) `endBy` (char '\n'))
  part1 = const $
    foldl' (*) 1 . take 3 . map fst . reverse . sortOn snd . countOccurrences
  part2 = const $
    foldl' (*) 1 . take 3 . map fst . sortOn snd . countOccurrences

-- This is horribly inefficient, but oh well
countOccurrences :: (Eq a) => [a] -> [(a, Int)]
countOccurrences [] = []
countOccurrences (x:xs) = 
  let occ = countOccurrences xs
   in case lookup x occ of
        Just n -> (x, n+1) : (filter ((/=) x . fst) occ)
        Nothing -> (x, 1):occ

example = (
  "57\n\
  \57\n\
  \55\n\
  \57\n\
  \76\n\
  \78\n\
  \57\n\
  \45\n\
  \43\n\
  \78\n\
  \43\n\
  \76\n\
  \43\n\
  \78\n\
  \57\n\
  \45\n\
  \57\n\
  \76\n\
  \43\n\
  \43\n\
  \76\n",
  186276,
  193050)
