{-# LANGUAGE BangPatterns #-}
module Day10
  ( solve1
  , solve2
  ) where

import           Helpers.Input (Input, bytes)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IS (insert, member, notMember, singleton, toList)
import Data.Set (Set)
import qualified Data.Set as St (insert, notMember, singleton, null, member, deleteFindMin)
import Data.Word (Word8)
import Data.Sequence (Seq (..), ViewL (..))
import qualified Data.Sequence as Sq (viewl, singleton)
import qualified Streamly.Data.Stream as S (fold, mapM, foldMany)
import qualified Streamly.Data.Fold as F (foldl', takeEndBySeq_)
import qualified Streamly.Data.Array as A (fromList)
import Data.Vector.Primitive.Mutable (IOVector)
import qualified Data.Vector.Primitive.Mutable as MV (unsafeWrite, take, unsafeTake, unsafeNew)
import Data.Vector.Primitive (Vector)
import qualified Data.Vector.Primitive as V (freeze, generate, length, (!), unsafeIndex)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM (insert, lookup, (!?))
import Data.Maybe (fromMaybe)
import Data.Maybe (mapMaybe)
import Control.Monad (foldM)
import qualified Data.Map.Lazy as S

data State = S  { spos :: Int
                , sbots :: [Int] 
                , sobstacles :: IntSet
                , sshelters :: IntSet 
                , sl :: Int }

data Region = R { start :: Int 
                , place :: Int
                , rnext :: Vector Int
                , d :: Vector Int}

data Grid = G [Region] Int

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

quickAndDirtyMultipleBFS :: Int -> Seq ([Int], Int) -> IntSet -> IntSet -> Set [Int] -> Int
quickAndDirtyMultipleBFS l toSee obstacles shelters seen =
  case Sq.viewl toSee of
    (ps, dist) :< rest -> process ps dist rest
    EmptyL -> error "Goal not found"
  where
    process ps dist rest
      | all (`IS.member` shelters) ps = dist
      | otherwise = quickAndDirtyMultipleBFS l toSee' obstacles shelters seen'
      where
        neighbours = map (\v -> map (\p -> if (p + v) `IS.member` obstacles then p else p + v) ps) [1, -1, l, negate l]
        (toSee', seen') = foldr (\p (sq, st) -> (sq :|> (p, dist + 1), St.insert p st)) (rest, seen) . filter (`St.notMember` seen) $ neighbours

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
  in fromMaybe loc (IM.lookup g' converter)

encode :: [Int] -> [Int] -> Int
encode locals places = sum $ zipWith (*) locals places

decode :: Int -> [Int] -> [Int]
decode _ [] = []
decode key (size : sizes) = r : decode q sizes
  where
    (q, r) = key `quotRem` size

buildGrid :: State -> IO Grid
buildGrid (S pos bots obstacles shelters l) = do 
  let makeRegion (place, rs) shelter = do
        dists <- MV.unsafeNew pos :: IO (IOVector Int)
        ls <- MV.unsafeNew pos :: IO (IOVector Int)
        (d, l2g, converter) <- crawlSubRegion dists ls l 0 (Sq.singleton (shelter, 0)) obstacles (IS.singleton shelter) mempty
        let start = case mapMaybe (converter IM.!?) bots of
              [] -> error "no bot found in region"
              [b] -> b
              _ -> error "more than one bot in region"
            place' = place * V.length d
        pure $ (place', (R start place (next l l2g converter) d) : rs)
  (_, regions) <- foldM makeRegion (1, []) . IS.toList $ shelters
  let key = encode (map start regions) (map place regions)
  pure $ G (reverse regions) key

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

aStar :: [Region] -> Set (Int, Int, Int) -> IntSet -> Int
aStar regions frontier closed
  | St.null frontier = error "Goal not found"
  | key `IS.member` closed = aStar regions rest closed
  | f - g == 0 = g
  | otherwise = aStar regions frontier' closed'
  where
    ((f, g, key), rest) = St.deleteFindMin frontier
    closed' = IS.insert key closed
    frontier' = foldr (\dir r -> (\(k', h') -> if k' `IS.member` closed then r else St.insert (g + 1 + h', g + 1, k') r) . step regions dir $ key) rest [0 .. 3]


countInstructions :: Input -> IO Int
countInstructions i = do
    let doBots (S _ bots obstacles shelters l) = pure . sum . map (\p -> quickAndDirtyBFS l (Sq.singleton (p, 0)) obstacles shelters (IS.singleton p)) $ bots
    S.fold (F.foldl' (*) 1) . S.mapM doBots . S.foldMany (F.takeEndBySeq_ (A.fromList [10, 10]) (F.foldl' gridReader newState)) $ bytes i

countMultipleInstructions :: Input -> IO Int
countMultipleInstructions i = do
  let doBots s = do
        (G rs key) <- buildGrid s 
        let f = maximum . map (\r -> V.unsafeIndex (d r) (start r)) $ rs
        pure $ aStar rs (St.singleton (f, 0, key)) mempty
  S.fold (F.foldl' (*) 1) . S.mapM doBots . S.foldMany (F.takeEndBySeq_ (A.fromList [10, 10]) (F.foldl' gridReader newState)) $ bytes i

solve1 :: Bool -> Input -> IO Int
solve1 _ = countInstructions

solve2 :: Bool -> Input -> IO Int
solve2 _ = countMultipleInstructions
