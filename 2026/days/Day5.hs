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


type Button = (Int -> Int)

limit :: Int
limit = 10000

substitute :: Int -> Int -> Button
substitute x y c 
  | c < 10 = sub c
  | c < 100 = sub d0 + 10 * sub q0
  | c < 1000 = sub d0 + 10 * sub d1 + 100 * sub q1
  | c < 10000 = sub d0 + 10 * sub d1 + 100 * sub d2 + 1000 * sub q2
  | otherwise = error $ show c ++ ">= 10 000"
  where
    (q0, d0) = c `quotRem` 10
    (q1, d1) = q0 `quotRem` 10
    (q2, d2) = q1 `quotRem` 10
    sub z = if z == x then y else z

octalise :: Button
octalise x = d 0 + 10 * d 1 + 100 * d 2 + 1000 * d 3 + 10000 * d 4
  where
    d k = (x `shiftR` (3 * k)) .&. 7

parseButton :: Parser () Button
parseButton = do
  _ <- $(char '[')
  button <- $(switch [| case _ of
                          "*" -> anyAsciiDecimalInt >>= \v -> pure (v  *)
                          "/" -> anyAsciiDecimalInt >>= \v -> pure (`quot` v)
                          "oct" -> pure octalise
                          "bksp" -> pure (`quot` 10)
                          _ -> anyAsciiDecimalInt >>= \i -> withOption ($(string "->") >> anyAsciiDecimalInt)
                                  (pure . substitute i) (pure ((+ i) . (10 *)))
                          |])
  _ <- $(char ']') >> ($(char ' ') <|> $(char '\n'))
  pure button

allThrees :: [Button] -> [Int]
allThrees bs = bs <*> (bs <*> (bs <*> [0]))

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
        where y = b x

  findAll 1 0

getButtons :: Input -> IO [Button]
getButtons = fmap (map (either (error . show) id)) . S.toList . parseMany 100 parseButton . chunks


solve1 :: Bool -> Input -> IO Int
solve1 _ i = St.foldr (+) 0 . St.fromList . allThrees <$> getButtons i

solve2 :: Bool -> Input -> IO Int
solve2 _ i = getButtons i >>= allNumbers
