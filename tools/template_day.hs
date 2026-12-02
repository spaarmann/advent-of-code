module Day%DAY%
    ( Day%DAY%, day%DAY%
    ) where

import Lib (Day (..))

newtype Day%DAY% = Day%DAY% ()
day%DAY% = Day%DAY% ()

instance Day Day%DAY% where
  dayNum = const %DAY%
  examples = const [example]
  type Input Day%DAY% = String
  parseInput = const id
  part1 = const Day%DAY%.part1
  part2 = const Day%DAY%.part2

example = ("", 0, 0)
part1 input = 0
part2 input = 0
