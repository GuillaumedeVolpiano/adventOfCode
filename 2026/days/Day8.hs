{-# LANGUAGE TemplateHaskell #-}
module Day8
  ( solve1
  , solve2
  ) where

import           Data.Char       (chr, ord)
import           Data.Word       (Word8)
import           FlatParse.Basic (Parser, Result (OK), anyAsciiDecimalInt, char,
                                  many, runParser, satisfyAscii, string)
import           Helpers.Input   (Input, byteString)

magicNumber :: Int
magicNumber = 100000000000000

getSeed ::  Parser () ([Word8],Int,Int)
getSeed = do
  $(string "Seed: ")
  seed <- fmap (map (fromIntegral . ord)) . many . satisfyAscii $ (/='\n')
  $(string "\nPassword start: ")
  start <- anyAsciiDecimalInt
  $(string "\nPassword length: ")
  len <- anyAsciiDecimalInt
  $(char '\n')
  pure ( seed, start, len )

calcRound :: Int -> Int -> Int
calcRound l n = floor x + 1
  where
    c :: Double
    c = fromIntegral $ n - l
    x = ((-1) + sqrt (8 * c + 1)) / 2

recurseFind :: Int -> Int -> Int -> Bool -> [Int]
recurseFind l start end reversed
  | start < l && end < l = doReverse [start .. end]
  | start < l && reversed =  recurseFind l l end reversed ++ doReverse [start .. (l - 1)]
  | start <l = doReverse [start .. (l - 1)] ++ recurseFind l l end reversed
  | ns == ne = recurseFind l newStart newEnd (not reversed)
  | reversed = recurseFind l oe end reversed ++ recurseFind l start (oe - 1) reversed
  | otherwise = recurseFind l start (oe - 1) reversed ++ recurseFind l oe end reversed
  where
    doReverse
      | reversed = reverse
      | otherwise = id
    ns = calcRound l start
    ne = calcRound l end
    os = l + ns * (ns - 1) `div` 2
    oe = l + ne * (ne - 1) `div` 2
    js = start - os
    je = end - oe
    newStart = 2 * ns - 2 - je
    newEnd = ne - 1 - js + ns - 1



findHardPass :: Int -> Input -> String
findHardPass offset i = map (chr . fromIntegral . (seed !!)) charMap
  where
    result = runParser getSeed . byteString $ i
    (seed, start, len) = case result of
                           OK (s, st, le) _ -> (s, st + offset, le)
                           _                -> error "Parse failed"
    l = length seed
    charMap = recurseFind l (start - 1) (start + len - 2 ) False

solve1 :: Bool -> Input -> IO String
solve1 _ = pure . findHardPass 0

solve2 :: Bool -> Input -> IO String
solve2 _ = pure . findHardPass magicNumber
