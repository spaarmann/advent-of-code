module Grid 
  ( Grid
  , parseGrid
  , rows
  , columns
  , width
  , height
  , dimensions
  , at
  , at'
  , enumerate
  , inBounds
  , enumerateRows
  ) where

import Text.Parsec.String (Parser)
import Text.Parsec (sepBy, char, satisfy, many1)
import Data.List (transpose)
import GHC.Stack (HasCallStack)

data Grid a = Grid [[a]]
  deriving Show

parseGrid :: (Char -> a) -> Parser (Grid a)
parseGrid f = Grid <$> (parseLine f) `sepBy` (char '\n')

parseLine :: (Char -> a) -> Parser [a]
parseLine f = many1 $ f <$> satisfy ((/=) '\n')

rows :: Grid a -> [[a]]
rows (Grid g) = g

columns :: Grid a -> [[a]]
columns (Grid g) = transpose g

-- Indexing is column-major, from the top left.
-- The grid below has width 3 and height 5.
-- X is at (0,0), Y is at (1,0), and Z is at (0,1).
--   XY.
--   Z..
--   ...
--   ...
--   ...

width :: Grid a -> Int
width (Grid g) = length $ g !! 0

height :: Grid a -> Int
height (Grid g) = length g

dimensions :: Grid a -> (Int, Int)
dimensions (Grid g) = (length $ g !! 0, length g)

inBounds :: Grid a -> (Int, Int) -> Bool
inBounds g (i, j) = 0 <= i && i < width g && 0 <= j && j < height g

at :: HasCallStack => Grid a -> (Int, Int) -> a
(Grid g) `at` (i, j) = (g !! j) !! i

at' :: HasCallStack => Grid a -> Int -> Int -> a
at' (Grid g) i j = (g !! j) !! i

enumerate :: Grid a -> [((Int, Int), a)]
enumerate (Grid g) = 
  concatMap (\(j, r) -> map (\(i, x) -> ((i, j), x)) $ zip [0..] r) $ zip [0..] g

enumerateRows :: Grid a -> [[(Int, a)]]
enumerateRows (Grid g) = map (zip [0..]) g
