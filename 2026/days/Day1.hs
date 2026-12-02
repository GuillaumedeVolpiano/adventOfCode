{-# LANGUAGE OverloadedStrings #-}
module Day1
  ( solve1
  , solve2
  ) where

import           Data.Vector.Primitive.Mutable (IOVector)
import qualified Data.Vector.Primitive.Mutable as MV (ifoldr, replicate,
                                                      unsafeModify)
import           Data.Word                     (Word8)
import qualified Data.Word8                    as W (isDigit)
import           Helpers.Input                 (Input, bytes)
import qualified Streamly.Data.Fold            as F (foldlM')
import qualified Streamly.Data.Stream          as S (fold)

type ID = Int
type Count = Int
data IDCount = IC !ID !Count
data BestThree = BT !IDCount !IDCount !IDCount

readID :: IOVector Int -> Int -> Word8 -> IO Int
readID ids cur w
  | w == 10 = MV.unsafeModify ids (+ 1) cur >> pure 0
  | W.isDigit w = pure $ cur * 10 + fromIntegral w - 48
  | otherwise = error $ show w ++ "is not a digit"

getBest :: (Int -> Int -> Bool) -> Int -> Input -> IO Int
getBest comp b i = do
  ids <- MV.replicate 1000 0
  _ <- S.fold (F.foldlM' (readID ids) (pure 0)) $ bytes i
  let crawlBest p c bt@(BT h@(IC _ ch) m@(IC _ cm) (IC _ cl))
        | c == 0 = bt
        | comp c cl = bt
        | comp c cm = BT h m (IC p c)
        | comp c ch = BT h (IC p c) m
        | otherwise = BT (IC p c) h m
  (BT (IC h _) (IC m _) (IC l _)) <- MV.ifoldr crawlBest (BT (IC 0 b) (IC 0 b) (IC 0 b)) ids
  pure (h * m * l)

solve1 :: Bool -> Input -> IO Int
solve1 _ = getBest (<) 0

solve2 :: Bool -> Input -> IO Int
solve2 _ = getBest (>) maxBound
