{-# LANGUAGE TemplateHaskell #-}
module Day11
  ( solve1
  , solve2
  ) where

import           Helpers.Input (Input, chunks)
import Streamly.External.FlatParse (parseMany)
import FlatParse.Basic (Parser, string, withOption, switch, anyAsciiDecimalInt, char)
import qualified Streamly.Data.Stream as S (fold, mapM)
import qualified Streamly.Data.Fold as F (foldl', foldr')
import Data.Ord (comparing)
import Data.List (sortBy)

type Op = Int -> Int

data Op' = Simple Op | Lt Int Op | Ht Int Op

parseLine :: Parser () Op
parseLine = do
  $(string "acc = ")
  preOp <-  $(switch [| case _ of
            "acc + " -> (+) <$> readNumber
            _ -> readNumber >>= \n -> $(string " - acc") >> pure ( n - )
                  |])
  op <- withOption ($(string " if acc ")) (parseCondition preOp) (pure preOp)
  $(char '\n')
  pure op

parseLine' :: Parser () Op'
parseLine' = do
  $(string "acc = ")
  preOp <-  $(switch [| case _ of
            "acc + " -> readNumber >>= \n -> (pure $ \i -> i - n)
            _ -> readNumber >>= \n -> $(string " - acc") >> pure (n -)
                  |])
  op <- withOption ($(string " if acc ")) parseCondition' (pure Simple)
  $(char '\n')
  pure $ op preOp

readNumber :: Parser () Int
readNumber = $(switch [| case _ of
                "-" -> negate <$> anyAsciiDecimalInt
                _ -> anyAsciiDecimalInt
              |])

parseCondition :: Op -> () -> Parser () Op
parseCondition op _ = do
  comp <- $(switch [| case _ of
             "< " -> pure (<)
             "> " -> pure (>)
            |])
  oper <- readNumber
  pure $ \i -> if comp i oper then op i else i

parseCondition' :: () -> Parser () (Op -> Op')
parseCondition' _ = do
  comp <- $(switch [| case _ of
             "< " -> pure Lt 
             "> " -> pure Ht
            |])
  comp <$> readNumber

merge :: [(Int, Int)] -> [(Int, Int)]
merge = merge' . sortBy (comparing fst)
  where
    merge' [] = []
    merge' [i] = [i]
    merge' ((lo1, hi1) : (lo2, hi2) : is)
      | hi1 + 1 >= lo2 = merge' $ (lo1, max hi1 hi2) : is
      | otherwise = (lo1, hi1) : merge' ((lo2, hi2) : is)

intervals :: Op' -> [(Int, Int)] -> [(Int, Int)]
intervals (Simple op) = merge . map apply
  where
    apply (l, h) = let l' = min (op l) (op h)
                       h' = max (op l) (op h)
                   in (l', h')
intervals (Lt t op) = merge . transformLT
  where
    transformLT [] = []
    transformLT ( (l, h) : is) = m2
      where
        l' = min (op l) (op h)
        h' = max (op l) (op h)
        m1
          | l' < t = (l', min h' (t - 1)) : transformLT is
          | otherwise = transformLT is
        m2
          | h >= max l t = (max l t, h) : m1
          | otherwise = m1
intervals (Ht t op) = merge . transformHT
  where
    transformHT [] = []
    transformHT ( (l, h) :is) = m2
      where
        l' = min (op l) (op h)
        h' = max (op l) (op h)
        m1
          | h' >= t + 1 = (max l' (t + 1), h') : transformHT is
          | otherwise = transformHT is
        m2
          | l <= min h t = (l, min h t) : m1
          | otherwise = m1

findPi :: Input -> IO Int
findPi = S.fold (F.foldl' (\i op -> op i) 2026) 
  . S.mapM (either (error "Parsing failed") pure)
  . parseMany 100 parseLine . chunks

findPi' :: Input -> IO Int
findPi' i = do 
 sq <- S.fold (F.foldr' intervals [(2026, 2026)]) 
  . S.mapM (either (error "Parsing failed") pure)
  . parseMany 100 parseLine' . chunks $ i
 pure . foldr (\(l, h) acc -> h - l + 1 + acc) 0 $ sq 

solve1 :: Bool -> Input -> IO Int
solve1 _ = findPi

solve2 :: Bool -> Input -> IO Int
solve2 _ = findPi'
