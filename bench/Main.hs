{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}

module Main (main) where

import Control.Monad (unless)
import Control.Monad.Primitive (PrimMonad, PrimState)
import Control.Monad.ST (runST)
import Criterion.Main (bench, bgroup, defaultMain, env, nf, nfIO)
import qualified Data.Vector as V
import qualified Data.Vector.Algorithms.Intro as VA
import qualified Data.Vector.Generic as VG
import qualified Data.Vector.Generic.Mutable as VGM
import qualified Data.Vector.Unboxed as VU
import Statistics.Median.Randomized
import Statistics.Median.Randomized.Internal.Select (minInRange)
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

-- | Independent seeds for input shuffling and algorithm sampling.
shuffleSeed :: Int
shuffleSeed = 12_345

sampleSeed :: StdGen
sampleSeed = mkStdGen 42

-- | Shuffled unboxed vector of @[1 .. n]@ using Fisher-Yates in ST.
shuffledDoubles :: Int -> VU.Vector Double
shuffledDoubles n = runSTGen_ (mkStdGen shuffleSeed) $ \gen -> do
  mv <- VU.unsafeThaw (VU.generate n (\i -> fromIntegral (i + 1)))
  shuffleInPlace gen mv
  VU.unsafeFreeze mv

-- | Shuffled unboxed vector of @[1 .. n :: Int]@.
shuffledInts :: Int -> VU.Vector Int
shuffledInts n = runSTGen_ (mkStdGen shuffleSeed) $ \gen -> do
  mv <- VU.unsafeThaw (VU.generate n (+ 1))
  shuffleInPlace gen mv
  VU.unsafeFreeze mv

-- | Ecosystem baseline: copy + @vector-algorithms@ introselect.
vaSelectMedian :: (VG.Vector v a, Ord a) => v a -> Maybe a
vaSelectMedian v
  | n == 0 = Nothing
  | otherwise = Just $! runST $ do
      mv <- VG.thaw v
      VA.select mv mid
      minInRange mv mid (n - 1)
 where
  !n = VG.length v
  !mid = n `div` 2
{-# INLINEABLE vaSelectMedian #-}

-- | Ecosystem baseline: copy + @vector-algorithms@ introsort.
vaSortMedian :: (VG.Vector v a, Ord a) => v a -> Maybe a
vaSortMedian v
  | n == 0 = Nothing
  | otherwise = Just $! runST $ do
      mv <- VG.thaw v
      VA.sort mv
      VGM.unsafeRead mv mid
 where
  !n = VG.length v
  !mid = n `div` 2
{-# INLINEABLE vaSortMedian #-}

{- | Prepare a benchmark vector and verify in untimed setup that every
benchmarked implementation returns the expected median (so a failed single
attempt is never silently timed as a median calculation).
-}
prepareChecked :: (VG.Vector v a, Ord a, Show a) => a -> v a -> IO (v a)
prepareChecked expected v = do
  let check name actual =
        unless (actual == Just expected) $
          error (name <> " returned " <> show actual <> ", expected Just " <> show expected)
  check "randomizedMedian" (randomizedMedian sampleSeed v)
  check "lasVegasMedian" (lasVegasMedian sampleSeed v)
  check "exactMedian" (exactMedian v)
  check "vaSelectMedian" (vaSelectMedian v)
  check "vaSortMedian" (vaSortMedian v)
  pure v

main :: IO ()
main =
  defaultMain
    [ bgroup
        "unboxed_double"
        [ env (prepareChecked (fromIntegral (n `div` 2 + 1)) (shuffledDoubles n)) $ \v ->
            bgroup
              ("n=" <> show n)
              [ bench "randomizedMedian" $ nf (randomizedMedian sampleSeed) v
              , bench "lasVegasMedian" $ nf (lasVegasMedian sampleSeed) v
              , bench "lasVegasMedianIO" $ nfIO (lasVegasMedianIO v)
              , bench "vector-algorithms select" $ nf vaSelectMedian v
              , bench "exactMedian" $ nf exactMedian v
              , bench "vector-algorithms sort" $ nf vaSortMedian v
              ]
        | n <- [10_001, 100_001, 1_000_001, 10_000_001]
        ]
    , bgroup
        "unboxed_int"
        [ env (prepareChecked 500_001 (shuffledInts 1_000_001)) $ \v ->
            bgroup
              "n=1000001"
              [ bench "randomizedMedian" $ nf (randomizedMedian sampleSeed) v
              , bench "vector-algorithms select" $ nf vaSelectMedian v
              , bench "exactMedian" $ nf exactMedian v
              , bench "vector-algorithms sort" $ nf vaSortMedian v
              ]
        ]
    , bgroup
        "boxed_double"
        [ env (prepareChecked 500_001.0 (V.convert (shuffledDoubles 1_000_001) :: V.Vector Double)) $ \v ->
            bgroup
              "n=1000001"
              [ bench "randomizedMedian" $ nf (randomizedMedian sampleSeed) v
              , bench "vector-algorithms select" $ nf vaSelectMedian v
              , bench "exactMedian" $ nf exactMedian v
              , bench "vector-algorithms sort" $ nf vaSortMedian v
              ]
        ]
    , bgroup
        "duplicates_double"
        [ env (prepareChecked 4.0 (VU.generate 1_000_001 (\i -> fromIntegral (i `mod` 10 :: Int) :: Double))) $ \v ->
            bgroup
              "n=1000001 (10 distinct values)"
              [ bench "randomizedMedian" $ nf (randomizedMedian sampleSeed) v
              , bench "vector-algorithms select" $ nf vaSelectMedian v
              , bench "exactMedian" $ nf exactMedian v
              , bench "vector-algorithms sort" $ nf vaSortMedian v
              ]
        ]
    ]
