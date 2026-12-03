module Day3
    ( Day3, day3
    ) where

import Lib (Day (..), withParsec)
import qualified Grid as G
import Grid (at)

newtype Day3 = Day3 ()
day3 = Day3 ()

instance Day Day3 where
  dayNum = const 3
  examples = const $ 
    [ 
      (
        "#...#\n\
        \.....\n\
        \.....\n\
        \.....\n\
        \#...#",
        1,
        1
      ),
      (
        "#.###\n\
        \.##.#\n\
        \##.##\n\
        \.#.#.\n\
        \.##.#",
        1,
        5
      ),
      (
        "#.#.#\n\
        \.....\n\
        \#.#.#\n\
        \.....\n\
        \#.#.#",
        5,
        6
      ),
      (
        "..#....\n\
        \....#..\n\
        \.#....#\n\
        \...#...\n\
        \#....#.\n\
        \..#....\n\
        \....#..",
        0,
        6
      )
    ]

  type Input Day3 = G.Grid Bool
  parseInput = const $ withParsec $ G.parseGrid ((==) '#')

  part1 = const Day3.part1
  part2 = const Day3.part2

part1 g = length $
  filter formSquare $
    [(tl, tr) | tl <- cornerCandidates, tr <- rightOf tl]
    where
      width = G.width g
      cornerCandidates = (map fst . filter snd . G.enumerate) g
      rightOf (i, j) = filter (g `at`) [(i', j) | i' <- [i + 1 .. width - 1]]
      formSquare (tl, tr) =
        let d = (fst tr) - (fst tl)
            bl = (fst tl, snd tr + d)
            br = (fst tr, snd tr + d)
         in G.inBounds g bl && G.inBounds g br && g `at` bl && g `at` br

part2 g = length $
  filter formSquare $
    [(tl, tr) | tr <- cornerCandidates, tl <- topLeftOf tr]
    where
      cornerCandidates = (map fst . filter snd . G.enumerate) g
      topLeftOf (i, j) = filter (g `at`) 
        [(i', j') | i' <- [0 .. i - 1], j' <- [0 .. j]]
      formSquare (tl, tr) =
        let dX = (fst tr) - (fst tl)
            dY = (snd tr) - (snd tl)
            bl = (fst tl - dY, snd tl + dX)
            br = (fst tr - dY, snd tr + dX)
         in G.inBounds g bl && G.inBounds g br && g `at` bl && g `at` br
