{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}

module Main (main) where

import Control.Monad.Primitive (PrimMonad, PrimState)
import Control.Monad.ST (runST)
import Criterion.Main (bench, bgroup, defaultMain, env, nf)
import qualified Data.Vector as V
import qualified Data.Vector.Generic as VG
import qualified Data.Vector.Generic.Mutable as VGM
import qualified Data.Vector.Unboxed as VU
import Statistics.Median.Randomized
import Statistics.Median.Randomized.Internal.Select (sortInPlace)
import System.Random (StdGen, mkStdGen)
import System.Random.Stateful (StatefulGen, runSTGen_, uniformRM)

shuffleInPlace :: (PrimMonad m, VGM.MVector v a, StatefulGen g m) => g -> v (PrimState m) a -> m ()
shuffleInPlace gen mv = go (VGM.length mv - 1)
 where
  go !i
    | i <= 0 = pure ()
    | otherwise = do
        j <- uniformRM (0, i) gen
        VGM.unsafeSwap mv i j
        go (i - 1)
{-# INLINEABLE shuffleInPlace #-}

-- | Shuffled unboxed vector of @[1 .. n]@ using Fisher-Yates in ST.
shuffledDoubles :: Int -> Int -> VU.Vector Double
shuffledDoubles seed n = runSTGen_ (mkStdGen seed) $ \gen -> do
  mv <- VU.unsafeThaw (VU.generate n (\i -> fromIntegral (i + 1)))
  shuffleInPlace gen mv
  VU.unsafeFreeze mv

-- | Shuffled unboxed vector of @[1 .. n :: Int]@.
shuffledInts :: Int -> Int -> VU.Vector Int
shuffledInts seed n = runSTGen_ (mkStdGen seed) $ \gen -> do
  mv <- VU.unsafeThaw (VU.generate n (+ 1))
  shuffleInPlace gen mv
  VU.unsafeFreeze mv

-- | Baseline O(n log n) exact median via copying and in-place introsort.
sortMedian :: (VG.Vector v a, Ord a) => v a -> Maybe a
sortMedian v
  | n == 0 = Nothing
  | otherwise = Just $ runST $ do
      mv <- VG.thaw v
      sortInPlace mv 0 (n - 1)
      VGM.unsafeRead mv (n `div` 2)
 where
  !n = VG.length v
{-# INLINEABLE sortMedian #-}

benchSeed :: StdGen
benchSeed = mkStdGen 42

main :: IO ()
main =
  defaultMain
    [ bgroup
        "unboxed_double"
        [ env (pure (shuffledDoubles 42 n)) $ \v ->
            bgroup
              ("n=" <> show n)
              [ bench "randomizedMedian" $ nf (randomizedMedian benchSeed) v
              , bench "lasVegasMedian" $ nf (lasVegasMedian benchSeed) v
              , bench "exactMedian (introselect)" $ nf exactMedian v
              , bench "sortMedian (introsort)" $ nf sortMedian v
              ]
        | n <- [10_001, 100_001, 1_000_001, 10_000_001]
        ]
    , bgroup
        "unboxed_int"
        [ env (pure (shuffledInts 42 1_000_001)) $ \v ->
            bgroup
              "n=1000001"
              [ bench "randomizedMedian" $ nf (randomizedMedian benchSeed) v
              , bench "exactMedian (introselect)" $ nf exactMedian v
              , bench "sortMedian (introsort)" $ nf sortMedian v
              ]
        ]
    , bgroup
        "boxed_double"
        [ env (pure (V.convert (shuffledDoubles 42 1_000_001) :: V.Vector Double)) $ \v ->
            bgroup
              "n=1000001"
              [ bench "randomizedMedian" $ nf (randomizedMedian benchSeed) v
              , bench "exactMedian (introselect)" $ nf exactMedian v
              , bench "sortMedian (introsort)" $ nf sortMedian v
              ]
        ]
    , bgroup
        "duplicates_double"
        [ env (pure (VU.generate 1_000_001 (\i -> fromIntegral (i `mod` 10 :: Int) :: Double))) $ \v ->
            bgroup
              "n=1000001 (10 distinct values)"
              [ bench "randomizedMedian" $ nf (randomizedMedian benchSeed) v
              , bench "exactMedian (introselect)" $ nf exactMedian v
              , bench "sortMedian (introsort)" $ nf sortMedian v
              ]
        ]
    ]
