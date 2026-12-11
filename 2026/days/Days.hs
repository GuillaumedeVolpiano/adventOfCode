-- |
-- Module      : Days
-- Description : The days of 2026, shared by the program, the tests and the
--               benchmarks.
module Days
  ( days
  ) where

import           Data.IntMap (IntMap, fromList)
import qualified Day1
import qualified Day10
import qualified Day11
import qualified Day12
import qualified Day2
import qualified Day3
import qualified Day4
import qualified Day5
import qualified Day6
import qualified Day7
import qualified Day8
import qualified Day9
import           Helpers.Day (Day (Day))

days :: IntMap Day
days =
  fromList
    [ (1, Day Day1.solve1 (Just 186276) Day1.solve2 (Just 193050))
    , (2, Day Day2.solve1 (Just 16) Day2.solve2 (Just 32))
    , (3, Day Day3.solve1 (Just 30) Day3.solve2 (Just 5))
    , (4, Day Day4.solve1 (Just 16) Day4.solve2 (Just 16))
    , (5, Day Day5.solve1 (Just 4268) Day5.solve2 (Just 35332647))
    , (6, Day Day6.solve1 (Just 6) Day6.solve2 (Just (12,22)))
    , (7, Day Day7.solve1 (Just (10185,13797)) Day7.solve2 Nothing)
    , (8, Day Day8.solve1 (Just "dceacbed") Day8.solve2 (Just "edebcaac"))
    , (9, Day Day9.solve1 (Just 290521) Day9.solve2 (Just 662985))
    , (10, Day Day10.solve1 (Just 48384) Day10.solve2 (Just (34 * 16 * 21)))
    , (11, Day Day11.solve1 (Just 3545) Day11.solve2 (Just 40))
    , (12, Day Day12.solve1 Nothing Day12.solve2 Nothing)
    ]
