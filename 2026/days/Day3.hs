{-# LANGUAGE BangPatterns #-}
module Day3
  ( solve1
  , solve2
  ) where

import           Control.Monad                 (foldM)
import           Data.Bits                     (shiftL, shiftR, (.&.))
import           Data.List                     (partition)
import           Data.Vector.Primitive.Mutable (IOVector)
import qualified Data.Vector.Primitive.Mutable as MV (replicate, unsafeRead,
                                                      unsafeWrite)
import           Data.Word                     (Word8)
import           Helpers.Input                 (Input, bytes)
import qualified Streamly.Data.Fold            as F (foldlM')
import qualified Streamly.Data.Stream          as S (fold)

data GridReader = GR !X !Y !Grid
type X = Int
type Y = Int
type Grid = [Int]

readGrid :: IOVector Int -> GridReader -> Word8 -> IO GridReader
readGrid vec (GR x y l) w
  | w == 10 = pure $ GR 0 (y + 1) l
  | w == 35 = MV.unsafeWrite vec coords 1 >> pure (GR (x + 1) y (coords:l))
  | w == 46 = pure $ GR (x + 1) y l
  | otherwise = error $ "unrecognised character: " ++ show w
  where
    coords = ( x `shiftL` 8) + y

findSquares :: IOVector Int -> Grid -> IO Int
findSquares vec = countSquares 0
  where
    countSquares :: Int -> [Int] -> IO Int
    countSquares !c []     = pure c
    countSquares !c (p:ps) = countSquaresLine p (p .&. 255) c ps ps
    countSquaresLine :: Int -> Int -> Int -> [Int] -> [Int] -> IO Int
    countSquaresLine !p !y !c ps (q:qs)
      | q .&. 255 == y = do
          let dx = ( p - q ) `shiftR` 8
          if dx > y
             then countSquaresLine p y c ps qs
             else do
               v1 <- MV.unsafeRead vec (p - dx)
               v2 <- MV.unsafeRead vec (q - dx)
               if v1 == 1 && v2 == 1
                  then countSquaresLine p y (c + 1) ps qs
                  else countSquaresLine p y c ps qs
    countSquaresLine _ _ c ps _ = countSquares c ps

count :: (IOVector Int -> Grid -> IO Int) -> Input -> IO Int
count func i = do
  vec <- MV.replicate (1 `shiftL` 16) 0
  (GR _ _ ps)<- S.fold (F.foldlM' (readGrid vec) (pure $ GR 0 0 [])) $ bytes i
  func vec ps

findMoreSquares :: IOVector Int -> Grid -> IO Int
findMoreSquares vec (p:ps) = do
  let x0 = p `shiftR` 8
      y0 = p .&. 255
      countMoreSquares !c !p' = do
        let x1 = p' `shiftR` 8
            y1 = p' .&. 255
            dx = x0 - x1
            dy = y0 - y1
            diff = (dy - dx) `div` 2
        if x1 >= x0
           then pure c
           else do
              let x2 = x1 - diff
                  y2 = y0 - diff
                  x3 = x0 + diff
                  y3 = y1 + diff
                  p2 = (x2 `shiftL` 8) + y2
                  p3 = (x3 `shiftL` 8) + y3
              if x2 < 0
                 then pure c
                 else do
                  v2 <- MV.unsafeRead vec p2
                  if v2 == 0
                     then pure c
                     else do
                       v3 <- MV.unsafeRead vec p3
                       if v3 == 1
                          then pure $! c + 1
                          else pure c
  (+) <$> foldM countMoreSquares 0 ps <*> findMoreSquares vec ps
findMoreSquares _ _ = pure 0

paritySquares :: IOVector Int -> Grid -> IO Int
paritySquares vec grid = (+) <$> findMoreSquares vec evens <*> findMoreSquares vec odds
  where
    (evens, odds) = partition (\p -> even $ (p `shiftR` 8) - p .&. 255) grid

solve1 :: Bool -> Input -> IO Int
solve1 _ = count findSquares

solve2 :: Bool -> Input -> IO Int
solve2 _ = count paritySquares
