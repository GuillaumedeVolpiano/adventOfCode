{-# LANGUAGE OverloadedStrings #-}
module Day1
  ( solve1
  , solve2
  ) where

import           Helpers.Input (Input, chunks)
import FlatParse.Basic (anyAsciiDecimalInt, Parser, byteString)
import qualified Streamly.Data.Stream as S (fold)
import qualified Streamly.Data.Fold as F (foldr')
import Streamly.External.FlatParse (parseMany, ParseError)
import Data.IntMultiSet (IntMultiSet, insert, toOccurList)
import Data.List (sortBy)

-- The Bool is True when running on the example input (--test). The input
-- is the whole file: Helpers.Input turns it into a stream of bytes
-- (bytes), a stream of arrays for streamly-flatparse (chunks) or a
-- ByteString (byteString). Change the result types at will: they only need
-- Eq, Show and NFData. Register the day, with the answers to the example,
-- in the year's Days module.

parseInt :: Parser () Int
parseInt = anyAsciiDecimalInt <* byteString "\n"

getIds :: Monad m => Input -> m IntMultiSet
getIds = S.fold (F.foldr' countIds mempty) . parseMany 100 parseInt . chunks

countIds :: Either (ParseError ()) Int -> IntMultiSet -> IntMultiSet
countIds p s = case p of
                 Left _ -> error "Parsing error"
                 Right i -> insert i s

threeLargest :: IntMultiSet -> Int
threeLargest = product . map fst . take 3 . sortBy (\(_, a)(_, b) -> compare b a) . toOccurList

threeSmallest :: IntMultiSet -> Int
threeSmallest = product . map fst . take 3 . sortBy (\(_, a)(_, b) -> compare a b) . toOccurList

solve1 :: Bool -> Input -> IO Int
solve1 _ i = getIds i >>= \is -> pure . threeLargest $ is

solve2 :: Bool -> Input -> IO Int
solve2 _ i = getIds i >>= \is -> pure . threeSmallest $ is
