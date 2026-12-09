module Main where

import           Control.DeepSeq              (force)
import           Control.Exception            (evaluate)
import qualified Data.ByteString              as BS (readFile)
import qualified Data.IntMap                  as IM (toList)
import           Data.Maybe                   (catMaybes)
import           Days                         (days)
import           Helpers.Day                  (Day (Day))
import           Helpers.Input                (fromByteString)
import           Helpers.Repository           (inputFile)
import           System.Directory             (doesFileExist)
import           Test.Tasty.Bench             (Benchmark, bench, bgroup,
                                               defaultMain, nfAppIO, nfIO)

--   cabal bench full-year2026 --benchmark-options='--stdev 2'
--
-- Times both parts of every day of the table whose input has been
-- downloaded. Reading the file is left out of the timing; parsing the
-- input is included. Days without an input file are skipped.

year :: Int
year = 2026

benchDay :: Int -> Day -> IO [Benchmark]
benchDay n (Day solve1 _ solve2 _) = do
  file <- inputFile year n
  exists <- doesFileExist file
  if exists
    then do
      input <- fromByteString <$> BS.readFile file
      pure
        [ bgroup
            ("Day " ++ show n)
            [ bench "part 1" $ nfAppIO (solve1 False) input
            , bench "part 2" $ nfAppIO (solve2 False) input
            ]
        ]
    else pure []

-- Both parts of a day, one after the other, as one action to be timed. The
-- answers are forced inside, as the runner does. Nothing when the input has
-- not been downloaded.
dayAction :: Int -> Day -> IO (Maybe (IO ()))
dayAction n (Day solve1 _ solve2 _) = do
  file <- inputFile year n
  exists <- doesFileExist file
  if exists
    then do
      input <- fromByteString <$> BS.readFile file
      pure . Just $ do
        _ <- solve1 False input >>= evaluate . force
        _ <- solve2 False input >>= evaluate . force
        pure ()
    else pure Nothing

main :: IO ()
main = do
  benchmarks <- concat <$> mapM (uncurry benchDay) (IM.toList days)
  actions <- catMaybes <$> mapM (uncurry dayAction) (IM.toList days)
  -- The total of the year, which the per day figures above do not give.
  let total = bench "Total" $ nfIO (sequence_ actions)
  defaultMain (benchmarks ++ [total])
