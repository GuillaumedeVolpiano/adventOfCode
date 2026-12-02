{-# LANGUAGE MagicHash #-}
module Day2
  ( solve1
  , solve2
  ) where

import           Data.Word8           (Word8)
import           Helpers.Input        (Input, bytes)
import qualified Streamly.Data.Fold   as F (foldl')
import qualified Streamly.Data.Stream as S (fold)
import GHC.Exts (Int (I#), (<=#))

-- In part 1, current position ; in part 2, lowest non r position seen
type Pos = Int
-- In part 1, length traveled. In part 2, length of the input
type Length = Int
data Robot = R !Pos !Length

leq :: Int -> Int -> Int
leq (I# a) (I# b) = I# (a <=# b)
{-# INLINE leq #-}

colour :: Word8 -> Int
colour w = case w of
            114 -> 0 -- r
            111 -> 1 -- o
            121 -> 2 -- y
            103 -> 3 -- g
            98  -> 4 -- b
            118 -> 5 -- v
            _   -> error ("unrecognised character " ++ show w)
{-# INLINE colour #-}

moveBot :: Robot -> Word8 -> Robot
moveBot (R p l) w
  | w == 10 = R p l
  | otherwise = R  p' (l + dp)
  where
    p' = colour w
    dp = p' - p + 6 * leq p' p

getTotalLength :: Input -> IO Int
getTotalLength i = do
  let s = bytes i
  (R _ l) <- S.fold (F.foldl' moveBot (R 0 0)) s
  pure l

moveFar :: Robot -> Word8 -> Robot
moveFar (R p l) w
  | w == 10 = R p l
  | p' == 0 = R p (l + 1)
  | p == 0 || p' < p = R p' (l + 1)
  | otherwise = R p (l + 1)
  where
    p' = colour w

goFar :: Input -> IO Int
goFar i = S.fold (F.foldl' moveFar (R 0 0)) (bytes i) >>= \(R p l) ->
  if p == 0 then pure (6 * l)
            else pure (6 * (l - 1) + p)

solve1 :: Bool -> Input -> IO Int
solve1 _ = getTotalLength

solve2 :: Bool -> Input -> IO Int
solve2 _ = goFar
