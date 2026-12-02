module Day2
  ( solve1
  , solve2
  ) where

import           Helpers.Input (Input, bytes)
import Data.Word8 (Word8)
import qualified Streamly.Data.Stream as S (fold)
import qualified Streamly.Data.Fold as F (foldl', foldlM')
import Data.Vector.Primitive.Mutable (IOVector)
import qualified Data.Vector.Primitive.Mutable as MV (unsafeModify, replicate, unsafeRead, unsafeWrite)

type Pos = Int
type Length = Int
data Robot = R !Pos !Length

moveBot :: Robot -> Word8 -> Robot
moveBot (R p l) w
  | w == 10 = R p l
  | otherwise = R  p' (l + dp)
  where
    p' = case w of
           114 -> 0 -- r
           111 -> 1 -- o
           121 -> 2 -- y
           103 -> 3 -- g
           98 -> 4 -- b
           118 -> 5 -- v
           _ -> error ("unrecognised character " ++ show w)
    rdp = (p' - p) `mod` 6
    dp = if rdp == 0 then 6 else rdp

getTotalLength :: Input -> IO Int
getTotalLength i = do
  let s = bytes i
  (R _ l) <- S.fold (F.foldl' moveBot (R 0 0)) s
  pure l

getInstructions :: IOVector Int -> Word8 -> IO (IOVector Int)
getInstructions insts w
  | w == 10 = pure insts
  | otherwise = do
    let p' = case w of
                114 -> 0 -- r
                111 -> 1 -- o
                121 -> 2 -- y
                103 -> 3 -- g
                98 -> 4 -- b
                118 -> 5 -- v
                _ -> error ("unrecognised character " ++ show w)
    MV.unsafeModify insts (+ 1) p'
    pure insts
  
moveFar :: Input -> IO Int
moveFar i = do
  let s = bytes i
  insts <- MV.replicate 6 0
  _ <- S.fold (F.foldlM' getInstructions (pure insts)) s
  let move d p n = do
         potSteps <- MV.unsafeRead insts n
         case potSteps of
           0 -> if n == p + 1 then pure d
                              else move d p ((n - 1) `mod` 6)
           steps -> do
             if n == p then MV.unsafeWrite insts n 0 >> move (d + 6 * steps) p ((n - 1) `mod` 6)
                       else MV.unsafeWrite insts n (steps - 1) >> move (d + ((n - p) `mod` 6)) n n
  move 0 0 0

solve1 :: Bool -> Input -> IO Int
solve1 _ = getTotalLength

solve2 :: Bool -> Input -> IO Int
solve2 _ = moveFar
