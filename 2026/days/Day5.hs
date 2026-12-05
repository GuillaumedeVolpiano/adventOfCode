{-# LANGUAGE BangPatterns    #-}
{-# LANGUAGE TemplateHaskell #-}
module Day5
  ( solve1
  , solve2
  ) where

import           Control.Monad                 (foldM)
import           Data.Bits                     (shiftR, (.&.))
import qualified Data.IntSet                   as St (foldr, fromList)
import qualified Data.Vector.Primitive.Mutable as MV (replicate, unsafeRead,
                                                      unsafeWrite)
import           Data.Word                     (Word8)
import           FlatParse.Basic               (Parser, anyAsciiDecimalInt,
                                                char, string, switch,
                                                withOption, (<|>))
import           Helpers.Input                 (Input, chunks)
import qualified Streamly.Data.Stream          as S (toList)
import           Streamly.External.FlatParse   (parseMany)


data Button = App !Int | Mult !Int | Div !Int | Sub !Int !Int | Oct | BKSP
  deriving Show

limit :: Int
limit = 10000

applications :: [Int]
applications = [1..3]

apply :: Button -> Int -> Int
apply (App x) y = 10 * y + x
apply (Mult x) y = x * y
apply (Div x) y = y `quot` x
apply (Sub x y) z = substitute z
  where
    sub c = if c == x then y else c
    substitute c
      | c < 10 = sub c
      | c < 100 = sub d0 + 10 * sub q0
      | c < 1000 = sub d0 + 10 * sub d1 + 100 * sub q1
      | c < 10000 = sub d0 + 10 * sub d1 + 100 * sub d2 + 1000 * sub q2
      | otherwise = error $ show c ++ ">= 10 000"
      where
        (q0, d0) = c `quotRem` 10
        (q1, d1) = q0 `quotRem` 10
        (q2, d2) = q1 `quotRem` 10
apply Oct x = d 0 + 10 * d 1 + 100 * d 2 + 1000 * d 3 + 10000 * d 4
  where
    d k = (x `shiftR` (3 * k)) .&. 7
apply BKSP x = x `quot` 10

parseButton :: Parser () Button
parseButton = do
  _ <- $(char '[')
  button <- $(switch [| case _ of
                          "*" -> Mult <$> anyAsciiDecimalInt
                          "/" -> Div <$> anyAsciiDecimalInt
                          "oct" -> pure Oct
                          "bksp" -> pure BKSP
                          _ -> anyAsciiDecimalInt >>= \i -> withOption ($(string "->") >> anyAsciiDecimalInt)
                                  (pure . Sub i) (pure (App i))
                          |])
  _ <- $(char ']') >> ($(char ' ') <|> $(char '\n'))
  pure button

allThrees :: [Button] -> [Int]
allThrees bs = foldr (\_ ns -> apply <$> bs <*> ns) [0] applications

allNumbers :: [Button] -> IO Int
allNumbers bs = do
  seen <- MV.replicate limit (0 :: Word8)
  toSee <- MV.replicate limit (0 :: Int)
  MV.unsafeWrite seen 0 1
  let findAll 0 tot = pure tot
      findAll pos !tot = do
        let pos' = pos - 1
        x <- MV.unsafeRead toSee pos'
        next <- foldM (visit x) pos' bs
        findAll next ( tot + x)
      visit x pos b
        | y >= limit = pure pos
        | otherwise = do
            s <- MV.unsafeRead seen y
            if s == 1 then pure pos
                      else MV.unsafeWrite seen y 1 >> MV.unsafeWrite toSee pos y >> pure (pos + 1)
        where y = apply b x

  findAll 1 0

getButtons :: Input -> IO [Button]
getButtons = fmap (map (either (error . show) id)) . S.toList . parseMany 100 parseButton . chunks


solve1 :: Bool -> Input -> IO Int
solve1 _ i = St.foldr (+) 0 . St.fromList . allThrees <$> getButtons i

solve2 :: Bool -> Input -> IO Int
solve2 _ i = getButtons i >>= allNumbers
