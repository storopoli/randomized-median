{-# LANGUAGE NumericUnderscores #-}

module Unit (testUnit) where

import Control.Monad (forM_)
import Data.List (sort)
import Data.Maybe (catMaybes)
import qualified Data.Vector as V
import qualified Data.Vector.Primitive as VP
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Statistics.Median.Randomized
import System.Random (RandomGen (..), mkStdGen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

-- | Reference upper median (0-based index @n \`div\` 2@) via sorting.
refUpper :: (Ord a) => [a] -> Maybe a
refUpper [] = Nothing
refUpper xs = Just (sort xs !! (length xs `div` 2))

-- | Reference statistical median (mean of two middle elements when even).
refMean :: (Ord a, Fractional a) => [a] -> Maybe a
refMean [] = Nothing
refMean xs =
  let s = sort xs
      n = length s
      mid = n `div` 2
   in if odd n
        then Just (s !! mid)
        else Just ((s !! (mid - 1) + s !! mid) / 2)

-- | Degenerate constant generator that always outputs zero bits (used to verify
-- termination of 'lasVegasMedian' even with a broken RNG).
data BrokenGen = BrokenGen

instance RandomGen BrokenGen where
  genWord32 g = (0, g)
  genWord64 g = (0, g)
  split g = (g, g)

testUnit :: TestTree
testUnit =
  testGroup
    "unit tests"
    [ testCase "empty inputs return Nothing" testEmpty
    , testCase "all small sizes n = 1 .. 64 (odd and even, around n = 16 and n = 30..31)" testSmallSizes
    , testCase "blog post examples (10_000 even and 10_001 odd)" testBlogExamples
    , testCase "duplicate-heavy and boundary distributions" testDuplicates
    , testCase "all vector representations (Boxed, Unboxed, Storable, Primitive, List)" testVectorTypes
    , testCase "IO variants succeed on non-empty vectors" testIOVariants
    , testCase "With variants advance the generator" testWithVariants
    , testCase "empirical failure rate well below Chebyshev bound n^(-1/4)" testFailureRate
    , testCase "lasVegasMedian terminates under broken RNG and NaN inputs" testTerminationSafety
    ]

testEmpty :: IO ()
testEmpty = do
  let emptyU = VU.empty :: VU.Vector Double
      g = mkStdGen 42
  assertEqual "randomizedMedian" Nothing (randomizedMedian g emptyU)
  assertEqual "randomizedMedianMean" Nothing (randomizedMedianMean g emptyU)
  assertEqual "lasVegasMedian" Nothing (lasVegasMedian g emptyU)
  assertEqual "lasVegasMedianMean" Nothing (lasVegasMedianMean g emptyU)
  assertEqual "exactMedian" Nothing (exactMedian emptyU)
  assertEqual "exactMedianMean" Nothing (exactMedianMean emptyU)
  assertEqual "randomizedMedianList" Nothing (randomizedMedianList g ([] :: [Double]))
  assertEqual "randomizedMedianMeanList" Nothing (randomizedMedianMeanList g ([] :: [Double]))
  assertEqual "lasVegasMedianList" Nothing (lasVegasMedianList g ([] :: [Double]))
  assertEqual "lasVegasMedianMeanList" Nothing (lasVegasMedianMeanList g ([] :: [Double]))
  assertEqual "exactMedianList" Nothing (exactMedianList ([] :: [Double]))
  assertEqual "exactMedianMeanList" Nothing (exactMedianMeanList ([] :: [Double]))
  assertEqual "randomizedMedianIO" Nothing =<< randomizedMedianIO emptyU
  assertEqual "randomizedMedianMeanIO" Nothing =<< randomizedMedianMeanIO emptyU
  assertEqual "lasVegasMedianIO" Nothing =<< lasVegasMedianIO emptyU
  assertEqual "lasVegasMedianMeanIO" Nothing =<< lasVegasMedianMeanIO emptyU

testSmallSizes :: IO ()
testSmallSizes =
  forM_ [1 .. 64] $ \n -> do
    -- Reversed order so the median is never trivially at the start/end.
    let xs = map fromIntegral [n, n - 1 .. 1 :: Int] :: [Double]
        v = VU.fromList xs
        g = mkStdGen (1000 + n)
        expUpper = refUpper xs
        expMean = refMean xs
    assertEqual ("exactMedian n=" <> show n) expUpper (exactMedian v)
    assertEqual ("exactMedianMean n=" <> show n) expMean (exactMedianMean v)
    assertEqual ("lasVegasMedian n=" <> show n) expUpper (lasVegasMedian g v)
    assertEqual ("lasVegasMedianMean n=" <> show n) expMean (lasVegasMedianMean g v)
    case randomizedMedian g v of
      Nothing -> assertBool ("small n <= 30 should never fail: n=" <> show n) (n > 30)
      Just m -> assertEqual ("randomizedMedian n=" <> show n) expUpper (Just m)
    case randomizedMedianMean g v of
      Nothing -> assertBool ("small n <= 30 should never fail (mean): n=" <> show n) (n > 30)
      Just m -> assertEqual ("randomizedMedianMean n=" <> show n) expMean (Just m)

testBlogExamples :: IO ()
testBlogExamples = do
  let g = mkStdGen 42
      even10k = VU.fromList [1 .. 10_000 :: Double]
      odd10k = VU.fromList [1 .. 10_001 :: Double]
  assertEqual "even exactMedianMean" (Just 5000.5) (exactMedianMean even10k)
  assertEqual "even lasVegasMedianMean" (Just 5000.5) (lasVegasMedianMean g even10k)
  assertEqual "even lasVegasMedian (upper)" (Just 5001.0) (lasVegasMedian g even10k)
  assertEqual "odd exactMedian" (Just 5001.0) (exactMedian odd10k)
  assertEqual "odd lasVegasMedian" (Just 5001.0) (lasVegasMedian g odd10k)
  assertEqual "odd exactMedianMean" (Just 5001.0) (exactMedianMean odd10k)
  assertEqual "odd lasVegasMedianMean" (Just 5001.0) (lasVegasMedianMean g odd10k)
  assertEqual "even exactMedianMeanList" (Just 5000.5) (exactMedianMeanList [1 .. 10_000 :: Double])
  assertEqual "even lasVegasMedianList" (Just 5001) (lasVegasMedianList g [1 .. 10_000 :: Int])

testDuplicates :: IO ()
testDuplicates = do
  let g = mkStdGen 42
      -- All identical elements (previously always failed with |C| > 4 * r).
      allSame = VU.replicate 10_000 (5 :: Int)
  assertEqual "all-equal single attempt" (Just 5) (randomizedMedian g allSame)
  assertEqual "all-equal lasVegas" (Just 5) (lasVegasMedian g allSame)

  -- Two distinct values splitting right across the median (even length).
  let twoVal = VU.replicate 5_000 (1.0 :: Double) <> VU.replicate 5_000 2.0
  assertEqual "two-valued upper" (Just 2.0) (lasVegasMedian g twoVal)
  assertEqual "two-valued mean" (Just 1.5) (lasVegasMedianMean g twoVal)
  assertEqual "two-valued exact mean" (Just 1.5) (exactMedianMean twoVal)

  -- Bimodal with huge duplicate clusters at both d and u and narrow middle.
  let bimodal =
        VU.replicate 4_900 (1.0 :: Double)
          <> VU.fromList [2.0 .. 201.0]
          <> VU.replicate 4_900 300.0
  assertEqual "bimodal upper" (Just 102.0) (lasVegasMedian g bimodal)
  assertEqual "bimodal mean" (Just 101.5) (lasVegasMedianMean g bimodal)
  assertEqual "bimodal single attempt" (Just 102.0) (randomizedMedian g bimodal)

  -- Median sits right at the boundary between a plateau and unique elements.
  -- 5,000 copies of 10.0 (indices 0..4999), followed by [11.0 .. 5010.0] (5,000 elements, indices 5000..9999).
  let plateauLow = VU.replicate 5_000 (10.0 :: Double) <> VU.fromList [11.0 .. 5_010.0]
  assertEqual "plateau low upper" (Just 11.0) (lasVegasMedian g plateauLow)
  assertEqual "plateau low mean" (Just 10.5) (lasVegasMedianMean g plateauLow)

  -- Odd total (10,001 elements): 5,000 copies of 10.0 + [11.0 .. 5011.0] (5,001 elements); index 5000 is 11.0.
  let plateauOdd = VU.replicate 5_000 (10.0 :: Double) <> VU.fromList [11.0 .. 5_011.0]
  assertEqual "plateau odd exact" (Just 11.0) (exactMedian plateauOdd)
  assertEqual "plateau odd lasVegas" (Just 11.0) (lasVegasMedian g plateauOdd)
  assertEqual "plateau odd mean" (Just 11.0) (lasVegasMedianMean g plateauOdd)

  -- Exact boundary where loRank is in eqD and hiRank is min of mid (or loRank is max of mid and hiRank is in eqU).
  let boundaryLeft = VU.replicate 5_000 (0.0 :: Double) <> VU.fromList [1.0 .. 5_000.0]
  assertEqual "boundary eqD / min(mid)" (Just 0.5) (lasVegasMedianMean g boundaryLeft)

  let boundaryRight = VU.fromList [1.0 .. 5_000.0] <> VU.replicate 5_000 (10_000.0 :: Double)
  assertEqual "boundary max(mid) / eqU" (Just 7500.0) (lasVegasMedianMean g boundaryRight)

testVectorTypes :: IO ()
testVectorTypes = do
  let xs = [1000, 999 .. 1 :: Double]
      g = mkStdGen 7
      expectedUpper = Just 501.0
      expectedMean = Just 500.5
  assertEqual "Boxed Vector upper" expectedUpper (lasVegasMedian g (V.fromList xs))
  assertEqual "Boxed Vector mean" expectedMean (lasVegasMedianMean g (V.fromList xs))
  assertEqual "Unboxed Vector upper" expectedUpper (lasVegasMedian g (VU.fromList xs))
  assertEqual "Unboxed Vector mean" expectedMean (lasVegasMedianMean g (VU.fromList xs))
  assertEqual "Storable Vector upper" expectedUpper (lasVegasMedian g (VS.fromList xs))
  assertEqual "Storable Vector mean" expectedMean (lasVegasMedianMean g (VS.fromList xs))
  assertEqual "Primitive Vector upper" expectedUpper (lasVegasMedian g (VP.fromList xs))
  assertEqual "Primitive Vector mean" expectedMean (lasVegasMedianMean g (VP.fromList xs))
  assertEqual "List upper" expectedUpper (lasVegasMedianList g xs)
  assertEqual "List mean" expectedMean (lasVegasMedianMeanList g xs)

testIOVariants :: IO ()
testIOVariants = do
  let oddV = VU.fromList [1 .. 5_001 :: Double]
      evenV = VU.fromList [1 .. 5_000 :: Double]
  assertEqual "lasVegasMedianIO odd" (Just 2501.0) =<< lasVegasMedianIO oddV
  assertEqual "lasVegasMedianMeanIO even" (Just 2500.5) =<< lasVegasMedianMeanIO evenV
  r1 <- randomizedMedianIO oddV
  assertBool "randomizedMedianIO returns Nothing or exact" (maybe True (== 2501.0) r1)
  r2 <- randomizedMedianMeanIO evenV
  assertBool "randomizedMedianMeanIO returns Nothing or exact" (maybe True (== 2500.5) r2)

testWithVariants :: IO ()
testWithVariants = do
  let v = VU.fromList [1 .. 1_001 :: Double]
      (r1, g1) = randomizedMedianWith (mkStdGen 42) v
      (r2, g2) = lasVegasMedianWith g1 v
      (r3, g3) = randomizedMedianMeanWith g2 v
      (r4, _g4) = lasVegasMedianMeanWith g3 v
  assertBool "r1 exact or Nothing" (maybe True (== 501.0) r1)
  assertEqual "r2 exact" (Just 501.0) r2
  assertBool "r3 exact or Nothing" (maybe True (== 501.0) r3)
  assertEqual "r4 exact" (Just 501.0) r4

testFailureRate :: IO ()
testFailureRate = do
  let n = 10_001 :: Int
      v = VU.fromList [1 .. n]
      trials = 200 :: Int
      results = [randomizedMedian (mkStdGen s) v | s <- [1 .. trials]]
      successes = catMaybes results
      failures = trials - length successes
  assertBool "every successful trial returns the exact median" (all (== 5001) successes)
  -- Chebyshev upper bound for n = 10_001 is n^(-1/4) ~= 0.10; empirical rate is much lower.
  assertBool
    ("too many failures: " <> show failures <> " / " <> show trials)
    (failures <= 15)

testTerminationSafety :: IO ()
testTerminationSafety = do
  let v = VU.fromList [1 .. 500 :: Int]
  assertEqual "broken RNG falls back cleanly" (Just 251) (lasVegasMedian BrokenGen v)
  let nan = 0 / 0 :: Double
      nanVec = VU.replicate 1_000 nan
  case lasVegasMedian (mkStdGen 1) nanVec of
    Just x -> assertBool "NaN vector terminates with NaN" (isNaN x)
    Nothing -> assertFailure "non-empty vector should return Just"
