module Day3
  ( solve1
  , solve2
  ) where

import           Helpers.Input (Input, bytes)
import Data.Word (Word8)
import Data.Bits (shiftL, (.&.), shiftR)
import Data.Vector.Primitive.Mutable (IOVector)
import qualified Data.Vector.Primitive.Mutable as MV (unsafeWrite, unsafeRead, replicate)
import Data.Foldable (foldrM)
import qualified Streamly.Data.Stream as S (fold)
import qualified Streamly.Data.Fold as F (foldlM')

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
findSquares _ [_, _, _] = pure 0
findSquares vec (p:ps) = do
  let y0 = p .&. 255
      x0 = p - y0
      countSquares p' c = do
        let y1 = p' .&. 255
            x1 = p' - y1
            dx = (x0 - x1) `shiftR` 8
            dy = y0 - y1
        if x1 < x0 && dx == dy
          then do
            v1 <- MV.unsafeRead vec (x0 + y1)
            v2 <- MV.unsafeRead vec (x1 + y0)
            if v1 == 1 && v2 == 1
              then pure (c + 1)
              else pure c
          else pure c
  (+) <$> findSquares vec ps <*> foldrM countSquares 0 ps
findSquares _ _ = pure 0

countAllSquares :: Input -> IO Int
countAllSquares i = do
  vec <- MV.replicate (1 `shiftL` 16) 0
  (GR _ _ ps) <- S.fold (F.foldlM' (readGrid vec) (pure $ GR 0 0 [])) $ bytes i
  findSquares vec ps

solve1 :: Bool -> Input -> IO Int
solve1 _ = countAllSquares

solve2 :: Bool -> Input -> IO Int
solve2 _ _ = error "Day 3, part 2: not written yet"
