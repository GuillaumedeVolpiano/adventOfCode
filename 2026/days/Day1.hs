{-# LANGUAGE OverloadedStrings #-}
module Day1
  ( solve1
  , solve2
  ) where

import           Helpers.Input (Input, chunks)
import FlatParse.Basic (anyAsciiDecimalInt, Parser, byteString)
import qualified Streamly.Data.Stream as S (fold)
import qualified Streamly.Data.Fold as F (foldl')
import Streamly.External.FlatParse (parseMany)
import Data.IntMultiSet (IntMultiSet, insert, toOccurList)
import Data.List (sortOn)
import Data.Ord (Down (..))

parseInt :: Parser () Int
parseInt = anyAsciiDecimalInt <* byteString "\n"

getIds :: Monad m => Input -> m IntMultiSet
getIds = S.fold (F.foldl' (flip countIds) mempty) . parseMany 100 parseInt . chunks
  where
    countIds = either (const $ error "Parsing error") insert 

productOf3 :: Ord b => ((Int, Int) -> b) -> IntMultiSet -> Int
productOf3 key = product . map fst . take 3 . sortOn key . toOccurList

solve1 :: Bool -> Input -> IO Int
solve1 _ i = productOf3 (Down . snd) <$> getIds i

solve2 :: Bool -> Input -> IO Int
solve2 _ i = productOf3 snd <$> getIds i
