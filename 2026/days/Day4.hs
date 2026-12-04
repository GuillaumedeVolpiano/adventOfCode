module Day4
  ( solve1
  , solve2
  ) where

import           Helpers.Input (Input, byteString)
import Data.Word (Word8)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B (length, split, null, filter)
import Data.ByteString.Unsafe (unsafeIndex)

findShortest :: ByteString -> Int
findShortest bc = testPos bc n 1 0
  where
    n = B.length bc

testPos :: ByteString -> Int -> Int -> Int -> Int
testPos bc n v p
  | p >= v = v
  | otherwise = goNext bc n v p p 63 

goNext :: ByteString -> Int -> Int -> Int -> Int -> Word8 -> Int
goNext bc n v p i c
  | i >= n = testPos bc n v (p + 1)
  | w == 63 = goNext bc n v p (i + v) c
  | c == 63 || c == w = goNext bc n v p (i + v) w
  | otherwise = testPos bc n (v + 1) 0
  where
    w = unsafeIndex bc i

solve1 :: Bool -> Input -> IO Int
solve1 _ = pure . sum . map findShortest . filter (not . B.null) . B.split 10 . byteString

solve2 :: Bool -> Input -> IO Int
solve2 _ = pure . findShortest . B.filter (/= 10) . byteString
