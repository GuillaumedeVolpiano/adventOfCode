
module Day6
  ( solve1
  , solve2
  ) where

import           Control.Monad        (filterM, unless)
import           Data.IntSet          (IntSet, insert, size, toList)
import qualified Data.IntSet          as St (union)
import           Data.List            (intersect)
import           Data.Vector.Mutable  (IOVector)
import qualified Data.Vector.Mutable  as MV (replicate, unsafeModify,
                                             unsafeRead, unsafeWrite)
import           Data.Word            (Word8)
import           Helpers.Input        (Input, bytes)
import qualified Streamly.Data.Fold   as F (foldlM')
import qualified Streamly.Data.Stream as S (fold)

data GridState = GS !Int !Int !Int !Bool

gridReader :: IOVector IntSet -> GridState -> Word8 -> IO GridState
gridReader grid (GS from to area toFrom) w
  | w == 10 = writeGrid $ GS 0 0 area' True
  | w == 44 = writeGrid $ GS from 0 area' toFrom
  | w == 45 = pure $ GS from 0 area False
  | w >= 48 && w <= 57 =
      if toFrom
          then pure $ GS (10 * from + fromIntegral w - 48) 0 area True
          else pure $ GS from (10 * to + fromIntegral w - 48) area False
  | otherwise = error $ "character: " ++ show w ++ " not recognised"
  where
    writeGrid n = MV.unsafeModify grid (insert to) from
      >> MV.unsafeModify grid (insert from) to >> pure n
    area' = max area $ max from to

findCorner :: Int -> IOVector IntSet -> IO [(Int, [Int])]
findCorner area grid = crawlCorner [1..area] []
    where
      crawlCorner [] _ = error "no corner found"
      crawlCorner (p:ps) cs
        | length cs == 4 = pure cs
        | otherwise = do
            s <- MV.unsafeRead grid p
            if size s == 2 then crawlCorner ps ((p, toList s):cs) else crawlCorner ps cs

findMiddle :: Int -> IOVector IntSet -> IO Int
findMiddle area grid = do
  corners <- findCorner area grid
  fromFirst <- MV.replicate (area + 1) mempty :: IO (IOVector [Int])
  seenFirst <- MV.replicate (area + 1) 0 :: IO (IOVector Int)
  fromSecond <- MV.replicate (area + 1) mempty :: IO (IOVector [Int])
  seenSecond <- MV.replicate (area + 1) 0 :: IO (IOVector Int)
  case corners of
    [(ca, na), (cb, nb), (cc, nc), _] -> do
      MV.unsafeWrite seenFirst ca 1
      mapM_ (\p -> MV.unsafeWrite seenFirst p 1) na
      MV.unsafeWrite fromFirst 0 [ca]
      MV.unsafeWrite fromFirst 1 na
      let firstPass pos = do
            toSee <- MV.unsafeRead fromFirst pos
            if cb `elem` toSee
               then pure (toSee, pos, cb, nb)
               else if cc `elem` toSee
                        then pure (toSee, pos, cc, nc)
                        else do
                          pn <- toList . foldl1 St.union <$> mapM (MV.unsafeRead grid) toSee
                          nexts <- filterM (fmap (== 0) . MV.unsafeRead seenFirst) pn
                          mapM_ (\n -> MV.unsafeWrite seenFirst n 1) nexts
                          MV.unsafeWrite fromFirst (pos + 1) nexts
                          firstPass (pos + 1)
          secondPass pos goal = do
            toSee <- MV.unsafeRead fromSecond pos
            if pos == goal
               then pure toSee
               else do
                  pn <- toList . foldl1 St.union <$> mapM (MV.unsafeRead grid) toSee
                  nexts <- filterM (fmap (== 0) . MV.unsafeRead seenSecond) pn
                  mapM_ (\n -> MV.unsafeWrite seenSecond n 1) nexts
                  MV.unsafeWrite fromSecond (pos + 1) nexts
                  secondPass (pos + 1) goal
      (firstDiag, pos, c, n) <- firstPass 1
      MV.unsafeWrite fromSecond 0 [c]
      MV.unsafeWrite seenSecond c 1
      mapM_ (\p -> MV.unsafeWrite seenSecond p 1) n
      MV.unsafeWrite fromSecond 1 n
      secondDiag <- secondPass 1 pos
      case firstDiag `intersect` secondDiag of
        [a] -> pure a
        l   -> error $ show l ++ " doesn't have exactly one member"
    _ -> error "We don't have exactly four corners"

getMiddle :: Input -> IO Int
getMiddle i = do
  grid <- MV.replicate 2027 mempty
  (GS _ _ area _) <- S.fold (F.foldlM' (gridReader grid) (pure $ GS 0 0 0 True)) $ bytes i
  findMiddle area grid

buildDoubleGrid :: Int -> IOVector IntSet -> IOVector Int -> IOVector Int -> IO ()
buildDoubleGrid area grid toFirst toSecond = do
  corners <- findCorner area grid
  fromFirst <- MV.replicate (area + 1) []
  seenFirst <- MV.replicate (area + 1) (0 :: Int)
  fromSecond <- MV.replicate (area + 1) []
  seenSecond <- MV.replicate (area + 1) (0 :: Int)
  case corners of
    [(ca, na), (cb, nb), (cc, nc), _] -> do
      MV.unsafeWrite seenFirst ca 1
      mapM_ (\p -> MV.unsafeWrite seenFirst p 1
            >> MV.unsafeWrite toFirst p 1) na
      MV.unsafeWrite fromFirst 0 [ca]
      MV.unsafeWrite fromFirst 1 na
      MV.unsafeWrite toFirst ca 0
      let pass from to seen pos = do
            toSee <- MV.unsafeRead from pos
            if null toSee
                then pure ()
                else do
                  pn <- toList .foldl1 St.union <$> mapM (MV.unsafeRead grid) toSee
                  nexts <- filterM (fmap (== 0) . MV.unsafeRead seen) pn
                  mapM_ (\n -> MV.unsafeWrite seen n 1
                    >> MV.unsafeWrite to n (pos + 1)) nexts
                  MV.unsafeWrite from  (pos + 1) nexts
                  pass from to seen (pos + 1)
      pass fromFirst toFirst seenFirst 1
      pb <- MV.unsafeRead toFirst cb
      pc <- MV.unsafeRead toFirst cc
      let (c,n) = if pb <= pc then (cb, nb) else (cc, nc)
      MV.unsafeWrite seenSecond c 1
      mapM_ (\p -> MV.unsafeWrite seenSecond p 1
            >> MV.unsafeWrite toSecond p 1) n
      MV.unsafeWrite fromSecond 0 [c]
      MV.unsafeWrite fromSecond 1 n
      MV.unsafeWrite toSecond c 0
      pass fromSecond toSecond seenSecond 1
    _ -> error "We don't have exactly four corners"

findCoords :: Bool -> Int -> IOVector IntSet -> IO (Int, Int)
findCoords isTest area grid = do
  toFirst <- MV.replicate (area + 1) 0
  toSecond <- MV.replicate (area + 1) 0
  buildDoubleGrid area grid toFirst toSecond
  [pa1, pa2] <- mapM (MV.unsafeRead toFirst) [1, 2]
  [pb1, pb2] <- mapM (MV.unsafeRead toSecond) [1, 2]
  let x1
        | isTest = 11
        | otherwise = 47
      y1
        | isTest = 20
        | otherwise = 30
      x2
        | isTest = 10
        | otherwise = 29
      y2
        | isTest = 22
        | otherwise = 59
      ss = [(1, 1), (1, -1), (-1, 1), (-1, -1)] :: [(Int, Int)]
      (sax, say) = case filter (\(sx, sy) -> sx * (x2 - x1) + sy * (y2 - y1) == pa2 - pa1) ss of
                     [s] -> s
                     _   -> error "signs not found"
      (sbx, sby) = case filter (\(sx, sy) -> sx * (x2 - x1) + sy * (y2 - y1) == pb2 -pb1) ss of
                     [s] -> s
                     _   -> error "signs not found"
      da = sax * x1 + say * y1 - pa1
      db = sbx * x1 + sby * y1 - pb1
      goal
        | isTest = 7
        | otherwise = 2026
  unless ((sbx == negate sax && sby == say) || (sbx == sax && sby == negate say)) $ error "the pairs don't match"

  dag <- MV.unsafeRead toFirst goal
  dbg <- MV.unsafeRead toSecond goal
  let (x, y) = if sax == sbx then (sax * (da + db + dag + dbg) `div` 2, say * (dag - dbg + da - db) `div` 2)
                             else (sax * (dag - dbg + da - db) `div` 2, say * (da + db + dag + dbg) `div` 2)
  pure (x, y)

getCoords :: Bool -> Input -> IO (Int, Int)
getCoords isTest i = do
  grid <- MV.replicate 2027 mempty
  (GS _ _ area _) <- S.fold (F.foldlM' (gridReader grid) (pure $ GS 0 0 0 True)) $ bytes i
  findCoords isTest area grid

solve1 :: Bool -> Input -> IO Int
solve1 _ = getMiddle

solve2 :: Bool -> Input -> IO (Int, Int)
solve2 = getCoords
