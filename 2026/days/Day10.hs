{-# LANGUAGE BangPatterns #-}
module Day10
  ( solve1
  , solve2
  ) where

import           Helpers.Input (Input, bytes)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IS (insert, member, notMember, singleton, toList)
import Data.Word (Word8, Word64)
import Data.Sequence (Seq (..), ViewL (..))
import qualified Data.Sequence as Sq (viewl, singleton)
import qualified Streamly.Data.Stream as S (fold, mapM, foldMany)
import qualified Streamly.Data.Fold as F (foldl', takeEndBySeq_)
import qualified Streamly.Data.Array as A (fromList)
import Data.Vector.Primitive.Mutable (IOVector)
import qualified Data.Vector.Primitive.Mutable as MV (unsafeWrite, unsafeTake, unsafeNew, unsafeRead, unsafeModify, unsafeNew, replicate)
import Data.Vector.Primitive (Vector)
import qualified Data.Vector.Primitive as V (freeze, generate, length, (!), unsafeIndex)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM (insert, lookup, (!?))
import Data.Maybe (fromMaybe, mapMaybe)
import Control.Monad (foldM)
import Data.Bits ((.|.), shiftL, shiftR, (.&.), finiteBitSize, countLeadingZeros, testBit, setBit)
import Data.IORef (IORef, readIORef, modifyIORef', newIORef)

data State = S  { spos :: Int
                , sbots :: [Int] 
                , sobstacles :: IntSet
                , sshelters :: IntSet 
                , sl :: Int }

data Region = R { start :: Int 
                , place :: Int
                , rnext :: Vector Int
                , d :: Vector Int}

data Grid = G [Region] Int Int

data Closed = Closed { isClosed :: Int -> IO Bool, close :: Int -> IO () }

isClosedSet :: IORef IntSet -> Int -> IO Bool
isClosedSet ref !i = readIORef ref >>= \is -> pure (i `IS.member` is)

closeSet :: IORef IntSet -> Int -> IO ()
closeSet ref !i = modifyIORef' ref (IS.insert i) 

isClosedVector :: IOVector Word64 -> Int -> IO Bool
isClosedVector vec key = do
  let p = key `shiftR` 6
  flip testBit (key .&. 63) <$> MV.unsafeRead vec p

closeVector :: IOVector Word64 -> Int -> IO ()
closeVector vec key = do
  let p = key `shiftR` 6
  MV.unsafeModify vec (flip setBit (key .&. 63)) p

newState :: State
newState = S 0 [] mempty mempty 0

gridReader :: State -> Word8 -> State
gridReader s 10 
  | sl s == 0 = s { sl = spos s }
  | otherwise = s
gridReader s 35 = s { spos = spos s + 1, sobstacles = IS.insert (spos s) (sobstacles s)}
gridReader s 46 = s { spos = spos s + 1 }
gridReader s 64 = s { spos = spos s + 1, sbots = spos s : sbots s }
gridReader s 83 = s { spos = spos s + 1, sshelters = IS.insert (spos s) (sshelters s) }
gridReader _ w = error $ "word " ++ show w ++ " is unexpected"

quickAndDirtyBFS :: Int -> Seq (Int, Int) -> IntSet -> IntSet -> IntSet -> Int
quickAndDirtyBFS l toSee obstacles shelters seen = 
  case Sq.viewl toSee of
    (pos, dist) :< rest -> process pos dist rest
    EmptyL -> error "Goal not found"
  where
    process pos dist rest 
      | pos `IS.member` shelters = dist
      | pos `IS.member` obstacles = quickAndDirtyBFS l rest obstacles shelters seen
      | otherwise = quickAndDirtyBFS l toSee' obstacles shelters seen'
      where
        (toSee', seen') = foldr (\p (sq, st) -> (sq :|> (p, dist + 1), IS.insert p st)) (rest, seen) . filter (`IS.notMember` seen) . map (pos +) $ [1, -1, l, negate l]

crawlSubRegion :: IOVector Int -> IOVector Int -> Int -> Int -> Seq (Int, Int) -> IntSet -> IntSet -> IntMap Int -> IO (Vector Int, Vector Int, IntMap Int)
crawlSubRegion dists l2g l local toSee obstacles seen converter = 
  case Sq.viewl toSee of
    EmptyL -> V.freeze (MV.unsafeTake local dists) >>= \v -> V.freeze (MV.unsafeTake local l2g) >>= \v' -> pure (v, v', converter)
    (pos, dist) :< rest ->
      if pos `IS.member` obstacles then crawlSubRegion dists l2g l local rest obstacles seen converter
        else do
          MV.unsafeWrite dists local dist
          MV.unsafeWrite l2g local pos
          let (toSee', seen') = foldr (\p (sq, st) -> (sq :|> (p, dist + 1), IS.insert p st)) (rest, seen) . filter (`IS.notMember` seen) . map (pos +) $ [1, -1, l, negate l]
              converter' = IM.insert pos local converter
          crawlSubRegion dists l2g l (local + 1) toSee' obstacles seen' converter'
      
next :: Int -> Vector Int -> IntMap Int -> Vector Int
next l l2g converter = V.generate (4 * V.length l2g) $ \i ->
  let (loc, dir) = i `divMod` 4
      g' = l2g V.! loc + case dir of
                           0 -> 1
                           1 -> -1
                           2 -> l
                           3 -> -l
                           _ -> error $ "unexpected dir"
  in fromMaybe loc (IM.lookup g' converter)

encode :: [Int] -> [Int] -> Int
encode locals places = sum $ zipWith (*) locals places

buildGrid :: State -> IO Grid
buildGrid (S pos bots obstacles shelters l) = do 
  let makeRegion (p, rs) shelter = do
        dists <- MV.unsafeNew pos :: IO (IOVector Int)
        ls <- MV.unsafeNew pos :: IO (IOVector Int)
        (dist, l2g, converter) <- crawlSubRegion dists ls l 0 (Sq.singleton (shelter, 0)) obstacles (IS.singleton shelter) mempty
        let st = case mapMaybe (converter IM.!?) bots of
              [] -> error "no bot found in region"
              [b] -> b
              _ -> error "more than one bot in region"
            place' = p * V.length dist
        pure (place', R st p (next l l2g converter) dist : rs)
  (n, regions) <- foldM makeRegion (1, []) . IS.toList $ shelters
  let key = encode (map start regions) (map place regions)
  pure $ G (reverse regions) key n

step :: [Region] -> Int -> Int -> (Int, Int)
step regions dir key = (key', h)
  where
    (_, key', h) = foldl' (walk dir) (key, 0, 0) regions

walk :: Int -> (Int, Int, Int) -> Region -> (Int, Int, Int)
walk dir (!rest, !acc, !h) r = (rest', acc', h')
  where
    (rest', loc) = rest `quotRem` V.length (d r)
    new = V.unsafeIndex (rnext r) (4 * loc + dir)
    acc' = acc + new * place r
    h' = max h (V.unsafeIndex (d r) new)

pack :: Int-> Int -> Int -> Int
pack bits g key = g `shiftL` bits .|. key

unpack :: Int -> Int -> (Int, Int)
unpack bits entry = (entry `shiftR` bits, entry .&. ((1 `shiftL` bits) - 1))

aStar :: Int -> [Region] -> Int -> [Int] -> [Int] -> [Int] -> Closed -> IO Int
aStar _ _ _ [] [] [] _ = error "Goal not found"
aStar bits regions f [] b1 b2 closed = aStar bits regions (f + 1) b1 b2 [] closed
aStar bits regions f (e : es) b1 b2 closed = do
  let (g, key) = unpack bits e
  kc <- isClosed closed key
  if kc 
     then aStar bits regions f es b1 b2 closed
     else do
        if f - g == 0 
           then pure g
           else do 
              close closed key
              let h = f - g
                  treat (!c, !a, !b) (!k', !h') = do
                    kc' <- isClosed closed k'
                    let !e' = pack bits (g + 1) k'
                    if kc' then pure (c, a, b)
                           else case h' - h + 1 of
                                  0 -> pure (e' : c, a, b)
                                  1 -> pure (c, e' : a, b)
                                  2 -> pure (c, a, e' : b)
                                  _ -> error $ show (h' - h + 1) ++ " is not an expected value"
              (es', b1', b2') <- foldM (\bs dir -> treat bs $ step regions dir key) (es, b1, b2) [0 .. 3] 
              aStar bits regions f es' b1' b2' closed
    

countInstructions :: Input -> IO Int
countInstructions i = do
    let doBots (S _ bots obstacles shelters l) = pure . sum . map (\p -> quickAndDirtyBFS l (Sq.singleton (p, 0)) obstacles shelters (IS.singleton p)) $ bots
    S.fold (F.foldl' (*) 1) . S.mapM doBots . S.foldMany (F.takeEndBySeq_ (A.fromList [10, 10]) (F.foldl' gridReader newState)) $ bytes i

countMultipleInstructions :: Input -> IO Int
countMultipleInstructions i = do
  let doBots s = do
        (G rs key n) <- buildGrid s 
        let f = maximum . map (\r -> V.unsafeIndex (d r) (start r)) $ rs
            bits = finiteBitSize n - countLeadingZeros n
        closed <- if bits <= 26
                     then MV.replicate ((n `shiftR` 6) + 1) 0 >>= \vec -> pure $ Closed (isClosedVector vec) (closeVector vec)
                     else newIORef mempty >>= \ref -> pure $ Closed (isClosedSet ref) (closeSet ref)
        aStar bits rs f [pack bits 0 key] [] [] closed 
  S.fold (F.foldl' (*) 1) . S.mapM doBots . S.foldMany (F.takeEndBySeq_ (A.fromList [10, 10]) (F.foldl' gridReader newState)) $ bytes i

solve1 :: Bool -> Input -> IO Int
solve1 _ = countInstructions

solve2 :: Bool -> Input -> IO Int
solve2 _ = countMultipleInstructions
