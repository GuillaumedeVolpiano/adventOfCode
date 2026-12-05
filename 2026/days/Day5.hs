{-# LANGUAGE TemplateHaskell #-}
module Day5
  ( solve1
  , solve2
  ) where

import           Helpers.Input (Input, chunks)
import FlatParse.Basic
    ( Parser, char, anyAsciiDecimalInt, (<|>), string )
import qualified Streamly.Data.Stream as S (toList)
import Streamly.External.FlatParse (parseMany, ParseError)
import qualified Data.IntSet as St (fromList, foldr, union, map, singleton)
import Data.IntSet (IntSet)
import Data.Bits ((.&.), shiftR)

data Button = App Int | Mult Int | Div Int | Sub Int Int | Oct | BKSP
  deriving Show

safeApply :: Either (ParseError ()) Button -> Int -> Int
safeApply b x
  | y >= 10000 = x
  | otherwise = y
  where y = apply b x

apply :: Either (ParseError ()) Button -> Int -> Int
apply (Left e) _ = error $ show e
apply (Right (App x)) y = 10 * y + x
apply (Right (Mult x)) y = x * y
apply (Right (Div x)) y = y `quot` x
apply (Right (Sub x y)) z = substitute x y z
  where
    sub a b c = if c == a then b else c
    substitute a b c
      | c < 10 = sub a b c
      | otherwise = sub a b (c `mod` 10) + 10 * substitute a b (c `quot` 10)
apply (Right Oct) x = octalise x
  where
    octalise a
      | a < 8 = a
      | otherwise = (a .&. 7) + 10 * octalise (a `shiftR` 3)
apply (Right BKSP) x = x `quot` 10

parseButton :: Parser () Button
parseButton = do
  _ <- $(char '[')
  let ender b = $(char ']') >> pure b
  button <- (anyAsciiDecimalInt >>= \i -> ender (App i))
    <|> ($(char '*') >> anyAsciiDecimalInt >>= \i -> ender (Mult i))
    <|> ($(char '/') >> anyAsciiDecimalInt >>= \i -> ender (Div i))
    <|> (anyAsciiDecimalInt >>= \i -> $(char '-') >> $(char '>')
      >> anyAsciiDecimalInt >>= \ j -> ender (Sub i j))
    <|> ($(string "oct") >> ender Oct)
    <|> ($(string "bksp") >> ender BKSP)
  _ <- $(char ' ') <|> $(char '\n')
  pure button

allThrees :: [Either (ParseError ()) Button] -> [Int]
allThrees bs = apply <$> bs <*> ((apply <$> bs) <*> (flip apply 0 <$> bs))

allNumbers :: IntSet -> [Either (ParseError ()) Button] -> Int
allNumbers ns bs
  | ns' == ns = St.foldr (+) 0 ns
  | otherwise = allNumbers ns' bs
  where
    ns' = unite bs ns
    unite [] s = s
    unite (b:bb) s = unite bb (St.map (safeApply b) s `St.union` s)

getButtons :: Input -> IO [Either (ParseError ()) Button]
getButtons = S.toList . parseMany 100 parseButton . chunks


solve1 :: Bool -> Input -> IO Int
solve1 _ i = St.foldr (+) 0 . St.fromList . allThrees <$> getButtons i

solve2 :: Bool -> Input -> IO Int
solve2 _ i = allNumbers (St.singleton 0) <$> getButtons i
