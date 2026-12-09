{-# LANGUAGE BangPatterns #-}
module Day9
  ( solve1
  , solve2
  ) where

import           Helpers.Input (Input, bytes)
import Data.Word (Word8, Word16)
import Data.Bits (shiftL, (.&.), shiftR, setBit, testBit, popCount, countTrailingZeros)
import Data.Vector.Primitive.Mutable (IOVector)
import qualified Data.Vector.Primitive.Mutable as MV (unsafeModify, unsafeRead, unsafeWrite, replicate, ifoldr)
import Data.Foldable (foldrM)
import qualified Streamly.Data.Stream as S (fold)
import qualified Streamly.Data.Fold as F (foldlM')
import Control.Monad (forM, unless, when)
import Data.Vector.Unboxed (Vector)
import qualified Data.Vector.Unboxed as U (generate, unsafeIndex)

data WalkState = Empty Int Int | Dead

-- Magic Numbers
side :: Bool -> Int
side True = 6
side False = 140

north :: Int
north = 3

east :: Int
east = 6

south :: Int
south = 9

west :: Int
west = 12

convert :: Word8 -> Word16
convert 46 = 0 -- '.'
convert 124 = 1 -- '|'
convert 45 = 2 -- '-'
convert 70 = 3 -- 'F'
convert 55 = 4 -- '7'
convert 76 = 5 -- 'L'
convert 74 = 6 -- 'J'
convert 35 = 7 -- '#'
convert w = error $ show w ++ " is not a known trace"

linkDirs :: Word16 -> [Int]
linkDirs 1 = [north, south]
linkDirs 2 = [east, west]
linkDirs 3 = [east, south]
linkDirs 4 = [south, west]
linkDirs 5 = [north, east]
linkDirs 6 = [north, west]
linkDirs _ = []

dirTo :: Int -> Int -> Int -> Int
dirTo s a b
  | b == a - s = north
  | b == a + 1 = east
  | b == a + s = south
  | otherwise = west

step :: Int -> Int -> Int -> Int
step s p 3 = p - s
step _ p 6 = p + 1
step s p 9 = p + s
step _ p _ = p - 1

dirBit :: Int -> Int
dirBit d = (d - 3) `div` 3 

banned :: Word8 -> Int -> Bool
banned m d = testBit m (dirBit d)

opposite :: Int -> Int
opposite 3 = south
opposite 6 = west
opposite 9 = north
opposite _ = east

okSlot :: Int -> Word16 -> Word16 -> Bool
okSlot d k v
  | v == 0 = True
  | otherwise = (d `elem` linkDirs k) == (v /= 7 && opposite d `elem` linkDirs v)

allowedMask :: Int -> Word8
allowedMask i = foldl' setBit 0
  [fromIntegral k | k <- [1 .. 6]
  , and [okSlot d k (slot j) | (j, d) <- zip [0 ..] [north, east, south, west] ] ]
    where
      slot j = fromIntegral ((i `shiftR` (3 * j)) .&. 7)

potTable :: Vector Word8
potTable = U.generate 4096 allowedMask

potMask :: Word16 -> Word8
potMask cur = U.unsafeIndex potTable (fromIntegral (cur `shiftR` 3) .&. 0xFFF)
{-# NOINLINE potTable #-}

banTable :: Vector Word8
banTable = U.generate 16 $ \m ->
  foldl' setBit 0 [ fromIntegral k | k <- [1 .. 6] , all (\d -> not (testBit m (dirBit d))) (linkDirs k)]

readGrid :: Int -> IOVector Word16 -> (Int, Int, [Int]) -> Word8 -> IO (Int, Int, [Int])
readGrid _ _ ps 10 = pure ps
readGrid s vec (!p, !acc, !ps) _
  | p == 0 = MV.unsafeModify vec (+ ((7 `shiftL` north) + (7 `shiftL` west) + 3)) p 
              >> spread s vec p 3 (+) >> pure (p + 1, acc + val s 3 p, p:ps)
  | p == s - 1 = MV.unsafeModify vec (+ ((7 `shiftL` north) + (7 `shiftL` east) + 4)) p 
                  >> spread s vec p 4 (+) >> pure (p + 1, acc + val s 4 p, p:ps)
  | p == s * (s - 1) = MV.unsafeModify vec 
                          (+ ((7 `shiftL` west) + (7 `shiftL` south)+ 5)) p 
                        >> spread s vec p 5 (+) 
                        >> pure (p + 1, acc + val s 5 p, p:ps )
  | p == s^(2 :: Int) - 1 = MV.unsafeModify vec
                               (+ ((7 `shiftL` south) + (7 `shiftL` east) + 6)) p
                             >> spread s vec p 6 (+)
                             >> pure (p + 1, acc + val s 6 p, p:ps )
readGrid s vec (!p, !acc, !ps) w = MV.unsafeModify vec (+ modified) p >> spread s vec p c (+)
                                  >> pure (p + 1, acc + val s c p, p:ps )
  where
    c = convert w
    modified
      | p `div` s == 0 = (7 `shiftL` north) + c
      | p `mod` s == 0 = (7 `shiftL` west) + c
      | p `mod` s == s - 1 = (7 `shiftL` east) + c
      | p `div` s == s - 1 = (7 `shiftL` south) + c
      | otherwise = c

spread :: Int -> IOVector Word16 -> Int -> Word16 -> (Word16 -> Word16 -> Word16) -> IO ()
spread s vec pos v' op = mapM_ (\(p', b) -> MV.unsafeModify vec (\v -> op v (v' `shiftL` b)) p') ps
  where
    ps
      | pos == 0 = [(1, west), (s, north)]
      | pos == s - 1 = [(s - 2, east), (2 * s - 1, north)]
      | pos == s * (s - 1) = [(s * (s - 2), south), (s * (s - 1) + 1, west)]
      | pos == s^(2 :: Int) - 1 = [(s * (s - 1) - 1, south), (s^(2 :: Int) - 2, east)]
      | pos `div` s == 0 = [(pos - 1, east), (pos + 1, west), (pos + s, north)]
      | pos `mod` s == 0 = [(pos - s, south), (pos + 1, west), (pos + s, north)]
      | pos `mod` s == s - 1 = [(pos - s, south), (pos - 1, east), (pos + s, north)]
      | pos `div` s == s - 1 = [(pos - s, south), (pos - 1, east), (pos + 1, west)]
      | otherwise = [(pos - s, south), (pos - 1, east), (pos + 1, west), (pos + s, north)]

val :: Int -> Word16 -> Int -> Int
val _ 7 _ = 0
val _ 0 _ = 0
val s shape pos = value shape * modPos
  where
    modPos = 1 + pos `div` s + 1000 * (pos `mod` s)
    value 1 = 2
    value 2 = 3
    value 3 = 5
    value 4 = 7
    value 5 = 11
    value 6 = 13
    value v = error $ show v ++ " is not an expected printable trace"

neighbours :: Int -> Int -> [Int]
neighbours s p
        | p == 0 = [1, s]
        | p == s - 1 = [s - 2, 2 * s - 1]
        | p == s * (s - 1) = [s * (s - 2), s * (s - 1) + 1]
        | p == s^(2 :: Int) - 1 = [s * (s - 1) - 1, s^(2 :: Int) - 2]
        | p `div` s == 0 = [p - 1, p + 1, p + s]
        | p `mod` s == 0 = [p - s, p + 1, p + s]
        | p `mod` s == s - 1 = [p - s, p - 1, p + s]
        | p `div` s == s - 1 = [p - s, p - 1, p + 1 ]
        | otherwise = [p -s, p - 1, p + 1, p + s]

walk :: Int -> IOVector Word16 -> Int -> [Int] -> IO Int
walk _ _ acc [] = pure acc
walk s vec acc (p:ps) = do
  let go n (v, t) = do
        cur <- MV.unsafeRead vec n
        if (cur .&. 7) /= 0 
            then pure (v, t)
            else do
              let mask = potMask cur
              if popCount mask /= 1
                 then pure (v, t)
                 else do
                   let shape = fromIntegral (countTrailingZeros mask) :: Word16
                   MV.unsafeWrite vec n (cur + shape) 
                   spread s vec n shape (+)
                   pure (v + val s shape n, n:t)
  (acc', ps') <- foldrM go (acc, ps) (neighbours s p)
  walk s vec acc' ps'

moveOn :: Word16 -> Int -> Maybe Int
moveOn trace from
  | trace == 0 || trace == 7 = Nothing
  | (trace == 1 && from == north) || (trace == 3 && from == east) || (trace == 4 && from == west) = Just south
  | (trace == 1 && from == south) || (trace == 5 && from == east) || (trace == 6 && from == west) = Just north
  | (trace == 2 && from == east) || (trace == 4 && from == south) || (trace == 6 && from == north) = Just west
  | (trace == 2 && from == west) || (trace == 3 && from == south) || (trace == 5 && from == north) = Just east
  | otherwise = Nothing

walkChain :: Int -> IOVector Word16 -> Int -> Int -> IO WalkState
walkChain s vec p from = do
  cur <- (.&. 7) <$> MV.unsafeRead vec p
  if cur == 0 then pure $ Empty p from
      else case moveOn cur from of
             Just 3 -> walkChain s vec (p - s) south
             Just 6 -> walkChain s vec (p + 1) west
             Just 9 -> walkChain s vec (p + s) north
             Just 12 -> walkChain s vec (p - 1) east
             _ -> pure Dead

propagate :: Int -> IOVector Word16 -> IOVector Word8 -> [Int] -> [Int] -> IO (Bool, [Int])
propagate _ _ _ [] forced = pure (True, forced)
propagate s vec forbid (pos:ps) forced = do
  cur <- MV.unsafeRead vec pos
  if cur .&. 7 /= 0
     then propagate s vec forbid ps forced
     else do
      m <- MV.unsafeRead forbid pos 
      let mask = potMask cur .&. U.unsafeIndex banTable (fromIntegral m)
      if mask == 0 then pure (False, forced)
         else if popCount mask == 1
          then do
            let x = fromIntegral (countTrailingZeros mask) :: Word16
            MV.unsafeModify vec (+ x)pos 
            spread s vec pos x (+)
            propagate s vec forbid (neighbours s pos ++ ps) (pos : forced)
          else propagate s vec forbid ps forced

danglingEnds :: Int -> IOVector Word16 -> IO [(Int, Int, Int)]
danglingEnds s vec = fmap concat . forM [0 .. s * s - 1] $ \u -> do
  cur <- (.&. 7) <$> MV.unsafeRead vec u
  if cur `elem` [0, 7] then pure []
    else fmap concat . forM (linkDirs cur) $ \d -> do
      let c = step s u d
      w <- (.&. 7) <$> MV.unsafeRead vec c
      pure [(c, u, d) | w == 0]

loopBans :: Int -> IOVector Word16 -> IO [(Int, Int)]
loopBans s vec = do
  ends <- danglingEnds s vec
  fmap concat . forM ends $ \(c1, u, d) -> do
    r <- walkChain s vec u d
    pure $ case r of
             Empty c2 _
              | c2 /= c1, c2 `elem` neighbours s c1
                -> [(c1, dirTo s c1 c2), (c2, dirTo s c2 c1)]
             _ -> []

countValue :: Int -> IOVector Word16 -> IO Int
countValue s = MV.ifoldr (\p v acc -> acc + val s (v .&. 7) p) 0

countMilliseconds :: Bool -> Input -> IO Int
countMilliseconds isTest i = do
  let s = side isTest
  vec <- MV.replicate (s^(2 :: Int)) 0
  (_, acc, ps) <- S.fold (F.foldlM' (readGrid s vec) (pure (0, 0, []))) $ bytes i
  walk s vec acc ps

simplify :: Int -> IOVector Word16 -> IOVector Word8 -> IO ()
simplify s vec forbid = do
  bans <- loopBans s vec
  new <- fmap or . forM bans $ \(c, d) -> do
    m <- MV.unsafeRead forbid c
    if banned m d
       then pure False
       else MV.unsafeWrite forbid c (setBit m (dirBit d)) >> pure True
  (ok, filled) <- propagate s vec forbid (map fst bans) []
  unless ok $ error "contradiction while simplifying"
  when (new || not (null filled)) $ simplify s vec forbid

countFullCircuit :: Bool -> Input -> IO Int
countFullCircuit isTest i = do
  let s = side isTest
  vec <- MV.replicate (s^(2 :: Int)) 0
  (_, acc, ps) <- S.fold (F.foldlM' (readGrid s vec) (pure (0, 0, []))) $ bytes i
  forbid <- MV.replicate (s^(2 :: Int)) 0
  _ <- walk s vec acc ps
  simplify s vec forbid
  countValue s vec

solve1 :: Bool -> Input -> IO Int
solve1 = countMilliseconds

solve2 :: Bool -> Input -> IO Int
solve2 = countFullCircuit
