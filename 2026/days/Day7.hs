{-# LANGUAGE TemplateHaskell #-}
module Day7
  ( solve1
  , solve2
  ) where

import           Data.Bifunctor              (bimap)
import           Data.Bits                   (shiftL)
import           Data.Char                   (ord)
import           Data.IntMap.Strict          (IntMap)
import qualified Data.IntMap.Strict          as IM (filter, fromListWith,
                                                    insert, lookup, lookupMin,
                                                    map, singleton, unionWith)
import           Data.Ratio                  (denominator)
import           FlatParse.Basic             (Parser, anyAsciiChar,
                                              anyAsciiDecimalInt, char,
                                              satisfyAscii, some, string,
                                              switch, (<|>))
import           Helpers.Input               (Input, chunks)
import qualified Streamly.Data.Fold          as F (foldl')
import qualified Streamly.Data.Stream        as S (fold)
import           Streamly.External.FlatParse (ParseError, parseMany)

data Row = Row (IntMap Rational) (Rational, Rational)
  deriving Show

intify :: String -> Int
intify = foldr (\c i -> (i `shiftL` 8) + ord c) 0

parseLine :: Parser () Row
parseLine = do
    point <- parsePoint
    $(string "is ")
    $(switch [| case _ of
                          "at " -> do
                            x <- anyAsciiDecimalInt
                            $(char ',')
                            y <- anyAsciiDecimalInt
                            $(char '\n')
                            pure $ Row (IM.singleton point 1) (fromIntegral x, fromIntegral y)
                          "between " -> do
                            p1 <- parsePoint
                            $(string "and ")
                            p2 <- parsePoint
                            pure $ Row (IM.fromListWith (+) [(point, 2), (p1, -1), (p2, -1)]) (0, 0)
                          _ -> do
                            x <- parsePosNeg
                            $(char ',')
                            y <- parsePosNeg
                            $(string " from ")
                            from <-parsePoint
                            pure $ Row (IM.fromListWith (+) [(point, 1), (from, -1)]) (fromIntegral x, fromIntegral y)
                         |])

parsePosNeg :: Parser () Int
parsePosNeg = do
  op <- anyAsciiChar
  let func = case op of
               '+' -> id
               '-' -> negate
               _   -> error "unrecognised sign"
  func <$> anyAsciiDecimalInt

parsePoint :: Parser () Int
parsePoint = do
  i <- some (satisfyAscii (`notElem` " \n"))
  $(char ' ') <|> $(char '\n')
  pure $ intify i

reduce :: IntMap Row -> Either (ParseError ()) Row -> IntMap Row
reduce _ (Left e) = error $ "Parsing error " ++ show e
reduce system (Right (Row coefs rhs)) = case IM.lookupMin coefs of
                      Nothing -> if rhs == (0,0) then system else error $ "non null rhs: " ++ show rhs
                      Just (pos, coef) ->
                        case IM.lookup pos system of
                          Nothing -> IM.insert pos (Row (IM.map (/ coef) coefs) (bimap (/ coef) (/ coef) rhs)) system
                          Just (Row coefs' rhs') -> reduce system . Right $
                            Row (IM.filter (/= 0) $ diffRow coef coefs coefs') (diffRhs coef rhs rhs')

solveFor :: IntMap Row -> Int -> Maybe (Rational, Rational)
solveFor system pos = reduce' (Row (IM.singleton pos 1) (0, 0))
  where
    reduce' (Row coefs rhs) = case IM.lookupMin coefs of
                                  Nothing -> Just $ bimap negate negate rhs
                                  Just (p, coef) ->
                                      case IM.lookup p system of
                                        Nothing -> Nothing
                                        Just (Row coefs' rhs') -> reduce' $
                                          Row (IM.filter (/= 0) $ diffRow coef coefs coefs') (diffRhs coef rhs rhs')

diffRow :: Rational -> IntMap Rational -> IntMap Rational -> IntMap Rational
diffRow coef row = IM.unionWith (+) row . IM.map (negate coef *)

diffRhs :: Rational -> (Rational, Rational) -> (Rational, Rational) -> (Rational, Rational)
diffRhs coef (x, y) (px, py) = (x - coef * px, y - coef * py)

solve :: String -> Input -> IO (Int, Int)
solve dest i = do
  let goal = intify dest
  system <- S.fold (F.foldl' reduce mempty) . parseMany 100 parseLine $ chunks i
  let result = solveFor system goal
  case result of
    Nothing -> error $ "couldn't solve system for: " ++ dest
    Just (x, y) -> if denominator x == 1 && denominator y == 1
                      then pure (round x, round y)
                      else error $ "non integral solution: " ++ show (x, y)

solve1 :: Bool -> Input -> IO (Int, Int)
solve1 _ = solve "SHOVEL"

solve2 :: Bool -> Input -> IO (Int, Int)
solve2 _ = solve "X"
