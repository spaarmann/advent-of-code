module Day2
    ( Day2, day2
    ) where

import Lib (Day (..), findIndex')
import Control.Monad (ap)
import Data.List (sortOn)

newtype Day2 = Day2 ()
day2 = Day2 ()

instance Day Day2 where
  dayNum = const 2
  type Input Day2 = String
  parseInput = const id
  examples1 = const 
    [ ("obbvb", 16)
    , ("roygbv", 11)
    , ("vbgyor", 30)
    , ("vvvvvv", 35)
    ]
  examples2 = const
    [ ("rybryb", 32)
    , ("vrvbvg", 33)
    , ("groovyyoyo", 55)
    , ("roygbvroygbvroygbv", 103)
    ]

  part1 = const $ runProgram
  part2 _ input =
    let reduced = filter (`elem` input) pattern
        flipped = (head reduced) : (reverse $ tail reduced)
        order x = findIndex' ((==) x) flipped
     in runProgram (sortOn order input)

pattern = "roygbv"

distance a b = 
  let start = findIndex' ((==) a) pattern
      end = findIndex' ((==) b) $ drop (start + 1) $ pattern ++ pattern
   in end + 1

runProgram = foldl' (+) 0 . map (uncurry distance) . (zip `ap` (drop 1)) . ('r':)
