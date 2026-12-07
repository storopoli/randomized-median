{-# LANGUAGE NumericUnderscores #-}

module Unit (testUnit) where

import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad (forM_)
import Data.Char (isAlphaNum)
import Data.List (isPrefixOf, sort)
import Data.Maybe (catMaybes, mapMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Primitive as VP
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word64)
import Statistics.Median.Randomized
import System.Random (RandomGen (..), StdGen, mkStdGen, uniformR)
import System.Random.Stateful (runSTGen_)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

-- | Reference upper median (0-based index @n \`div\` 2@) via sorting.
refUpper :: (Ord a) => [a] -> Maybe a
refUpper [] = Nothing
refUpper xs = Just (sort xs !! (length xs `div` 2))

-- | Overflow-safe reference statistical median (mean of two middle elements when even).
refMean :: (Ord a, Fractional a) => [a] -> Maybe a
refMean [] = Nothing
refMean xs =
  let s = sort xs
      n = length s
      mid = n `div` 2
   in if odd n
        then Just (s !! mid)
        else
          let lo = s !! (mid - 1)
              hi = s !! mid
              m = (lo + hi) / 2
           in Just (if lo == hi then lo else if lo <= m && m <= hi then m else lo / 2 + hi / 2)

{- | Degenerate constant generator that always outputs zero bits (used to verify
termination of 'lasVegasMedian' even with a broken RNG).
-}
data BrokenGen = BrokenGen

instance RandomGen BrokenGen where
  genWord32 g = (0, g)
  genWord64 g = (0, g)
  split g = (g, g)

{- | Scripted generator that alternates between @0@ and @maxBound@. On a
power-of-two length like @n = 1024@, @uniformR (0, 1023)@ masks the low 10
bits with zero rejections, sampling exclusively index @0@ and index @1023@.
-}
newtype TwoCornerGen = TwoCornerGen Bool

instance RandomGen TwoCornerGen where
  genWord32 (TwoCornerGen b) = (if b then maxBound else 0, TwoCornerGen (not b))
  genWord64 (TwoCornerGen b) = (if b then maxBound else 0, TwoCornerGen (not b))
  split g = (g, g)

testUnit :: TestTree
testUnit =
  testGroup
    "unit tests"
    [ testCase "empty inputs return Nothing" testEmpty
    , testCase "all small sizes n = 1 .. 64 (odd and even, around n = 16 and n = 30..31)" testSmallSizes
    , testCase "blog post examples (10_000 even and 10_001 odd)" testBlogExamples
    , testCase "duplicate-heavy and boundary distributions" testDuplicates
    , testCase "midpoint overflow, subnormals, and infinite endpoints" testMidpointEdgeCases
    , testCase "strictness: Just results do not retain unevaluated thunks" testStrictness
    , testCase "interior buffer overflow path (midLen > 4 * sampleSize)" testMidOverflowPath
    , testCase "all vector representations (Boxed, Unboxed, Storable, Primitive, List)" testVectorTypes
    , testCase "IO variants succeed on non-empty vectors" testIOVariants
    , testCase "With variants advance or preserve the generator as specified" testWithVariants
    , testCase "empirical failure rate well below Chebyshev bound n^(-1/4)" testFailureRate
    , testCase "lasVegasMedian terminates under broken RNG and NaN inputs" testTerminationSafety
    , testCase "every exported API function is exercised by the test suite" testAllExportsExercised
    ]

testEmpty :: IO ()
testEmpty = do
  let emptyU = VU.empty :: VU.Vector Double
      g = mkStdGen 42
  assertEqual "randomizedMedian" Nothing (randomizedMedian g emptyU)
  assertEqual "randomizedMedianWith" Nothing (fst (randomizedMedianWith g emptyU))
  assertEqual "randomizedMedianM" Nothing (runSTGen_ g (`randomizedMedianM` emptyU))
  assertEqual "randomizedMedianMean" Nothing (randomizedMedianMean g emptyU)
  assertEqual "randomizedMedianMeanWith" Nothing (fst (randomizedMedianMeanWith g emptyU))
  assertEqual "randomizedMedianMeanM" Nothing (runSTGen_ g (`randomizedMedianMeanM` emptyU))
  assertEqual "lasVegasMedian" Nothing (lasVegasMedian g emptyU)
  assertEqual "lasVegasMedianWith" Nothing (fst (lasVegasMedianWith g emptyU))
  assertEqual "lasVegasMedianM" Nothing (runSTGen_ g (`lasVegasMedianM` emptyU))
  assertEqual "lasVegasMedianMean" Nothing (lasVegasMedianMean g emptyU)
  assertEqual "lasVegasMedianMeanWith" Nothing (fst (lasVegasMedianMeanWith g emptyU))
  assertEqual "lasVegasMedianMeanM" Nothing (runSTGen_ g (`lasVegasMedianMeanM` emptyU))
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

testMidpointEdgeCases :: IO ()
testMidpointEdgeCases = do
  let g = mkStdGen 42
      posInf = 1 / 0 :: Double
      negInf = -(1 / 0) :: Double

  -- Large positive Double (sum overflows, midpoint is finite 1.25e308).
  let largePos = VU.fromList [1.0e308, 1.5e308 :: Double]
  assertEqual "exactMedianMean large positive Double" (Just 1.25e308) (exactMedianMean largePos)
  assertEqual "lasVegasMedianMean large positive Double" (Just 1.25e308) (lasVegasMedianMean g largePos)

  -- Large positive Double with n > 30 so the randomized path executes.
  let largePosBig = VU.replicate 50 (1.0e308 :: Double) <> VU.replicate 50 1.5e308
  assertEqual "exactMedianMean large positive n=100" (Just 1.25e308) (exactMedianMean largePosBig)
  assertEqual "lasVegasMedianMean large positive n=100" (Just 1.25e308) (lasVegasMedianMean g largePosBig)

  -- Large negative Double (sum overflows to -Infinity, midpoint is finite -1.25e308).
  let largeNeg = VU.fromList [-1.5e308, -1.0e308 :: Double]
  assertEqual "exactMedianMean large negative Double" (Just (-1.25e308)) (exactMedianMean largeNeg)
  assertEqual "lasVegasMedianMean large negative Double" (Just (-1.25e308)) (lasVegasMedianMean g largeNeg)

  -- Large positive Float (sum overflows to Infinity, midpoint is finite 3.1e38).
  let largeFloat = VU.fromList [3.0e38, 3.2e38 :: Float]
  case exactMedianMean largeFloat of
    Just m -> assertBool "Float midpoint is finite and close to 3.1e38" (not (isInfinite m) && abs (m - 3.1e38) <= 1.0e32)
    Nothing -> assertFailure "expected Just for non-empty Float vector"
  case lasVegasMedianMean g largeFloat of
    Just m -> assertBool "lasVegas Float midpoint is finite" (not (isInfinite m) && abs (m - 3.1e38) <= 1.0e32)
    Nothing -> assertFailure "expected Just for non-empty Float vector"

  -- Subnormal Doubles: halving first would underflow 5e-324 / 2 to 0.0, giving
  -- 5e-324 instead of the exact midpoint 1.0e-323.
  let sub1 = 5.0e-324 :: Double
      sub2 = 1.5e-323 :: Double
      subVec = VU.fromList [sub1, sub2]
  assertEqual "subnormal midpoint preserves precision" (Just ((sub1 + sub2) / 2)) (exactMedianMean subVec)

  -- Infinite endpoints.
  assertEqual "[0, +Inf]" (Just posInf) (exactMedianMean (VU.fromList [0.0, posInf]))
  assertEqual "[-Inf, 0]" (Just negInf) (exactMedianMean (VU.fromList [negInf, 0.0]))
  assertEqual "[+Inf, +Inf]" (Just posInf) (exactMedianMean (VU.fromList [posInf, posInf]))
  case exactMedianMean (VU.fromList [negInf, posInf]) of
    Just m -> assertBool "[-Inf, +Inf] yields NaN" (isNaN m)
    Nothing -> assertFailure "expected Just NaN for [-Inf, +Inf]"

assertForced :: String -> IO (Maybe a) -> IO ()
assertForced label action = do
  res <- tryErrorCall (action >>= evaluate)
  assertBool (label <> " forces payload before returning Just") (either (const True) (const False) res)
 where
  tryErrorCall :: IO b -> IO (Either ErrorCall b)
  tryErrorCall = try

testStrictness :: IO ()
testStrictness = do
  let g = mkStdGen 42
      -- Boxed singletons whose payload is bottom: forcing the Maybe to WHNF must
      -- force the payload rather than returning Just <thunk>.
      vInt = V.singleton (error "forced median" :: Int)
      vDouble = V.singleton (error "forced median" :: Double)
  assertForced "exactMedian" (pure (exactMedian vInt))
  assertForced "exactMedianMean" (pure (exactMedianMean vDouble))
  assertForced "lasVegasMedian" (pure (lasVegasMedian g vInt))
  assertForced "lasVegasMedianMean" (pure (lasVegasMedianMean g vDouble))
  assertForced "randomizedMedian" (pure (randomizedMedian g vInt))
  assertForced "randomizedMedianMean" (pure (randomizedMedianMean g vDouble))
  assertForced "randomizedMedianM" (pure (runSTGen_ g (`randomizedMedianM` vInt)))
  assertForced "randomizedMedianMeanM" (pure (runSTGen_ g (`randomizedMedianMeanM` vDouble)))
  assertForced "lasVegasMedianM" (pure (runSTGen_ g (`lasVegasMedianM` vInt)))
  assertForced "lasVegasMedianMeanM" (pure (runSTGen_ g (`lasVegasMedianMeanM` vDouble)))
  assertForced "lasVegasMedianIO" (lasVegasMedianIO vInt)
  assertForced "lasVegasMedianMeanIO" (lasVegasMedianMeanIO vDouble)

testMidOverflowPath :: IO ()
testMidOverflowPath = do
  -- n = 1024 -> sampleSize = ceil(1024^(3/4)) = 182, limit = 4 * 182 = 728.
  -- TwoCornerGen samples only index 0 (value 0) and index 1023 (value 1023),
  -- so d = 0, u = 1023, and midLen = 1022 > 728.
  let vInterior = VU.generate 1024 id
  assertEqual
    "interior overflow returns Nothing when median is strictly inside (d, u)"
    Nothing
    (randomizedMedian (TwoCornerGen False) vInterior)

  -- n = 8192 -> sampleSize = ceil(8192^(3/4)) = 862, limit = 4 * 862 = 3448.
  -- Put 4097 copies of 0 (ranks 0..4096, covering median rank 4096 in eqD),
  -- 4094 strictly interior elements (4094 > 3448 -> interior buffer overflows),
  -- and 1 copy of 10_000 at index 8191. Because the median rank falls in eqD,
  -- the exact answer 0 is still returned without needing the interior buffer.
  let vEndpoint =
        VU.replicate 4097 (0 :: Int)
          <> VU.generate 4094 (+ 1)
          <> VU.singleton 10_000
  assertEqual
    "interior overflow still returns Just d when target rank falls in eqD"
    (Just 0)
    (randomizedMedian (TwoCornerGen False) vEndpoint)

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

advanceDraws :: Int -> Int -> StdGen -> StdGen
advanceDraws 0 _ g = g
advanceDraws k n g =
  let (_, g') = uniformR (0, n - 1) g
   in advanceDraws (k - 1) n g'

nextWord :: StdGen -> Word64
nextWord g = fst (genWord64 g)

testWithVariants :: IO ()
testWithVariants = do
  let g0 = mkStdGen 42
      -- Empty and small (n <= 30) inputs take the exact fallback and preserve g0.
      (rEmpty, gEmpty) = randomizedMedianWith g0 (VU.empty :: VU.Vector Double)
      (rSmall, gSmall) = randomizedMedianWith g0 (VU.fromList [1 .. 10 :: Double])
      (rSmallLV, gSmallLV) = lasVegasMedianWith g0 (VU.fromList [1 .. 10 :: Double])
  assertEqual "empty returns Nothing" Nothing rEmpty
  assertEqual "empty preserves generator" (nextWord g0) (nextWord gEmpty)
  assertEqual "small returns exact median" (Just 6.0) rSmall
  assertEqual "small randomizedMedianWith preserves generator" (nextWord g0) (nextWord gSmall)
  assertEqual "small lasVegasMedianWith returns exact median" (Just 6.0) rSmallLV
  assertEqual "small lasVegasMedianWith preserves generator" (nextWord g0) (nextWord gSmallLV)

  -- Large vector (n = 1001 > 30): sampleSize = ceil(1001^(3/4)) = 178 draws.
  let n = 1_001 :: Int
      v = VU.fromList [1 .. fromIntegral n :: Double]
      sqrtN = sqrt (fromIntegral n :: Double)
      sampleSize = ceiling (sqrtN * sqrt sqrtN) :: Int
      expectedG1 = advanceDraws sampleSize n g0
      (r1, g1) = randomizedMedianWith g0 v
  assertBool "r1 exact or Nothing" (maybe True (== 501.0) r1)
  assertBool "generator actually advanced" (nextWord g1 /= nextWord g0)
  assertEqual "g1 matches sampleSize draws of uniformR (0, n - 1)" (nextWord expectedG1) (nextWord g1)

  -- lasVegasMedianWith ends at the same generator state as manually repeating randomizedMedianWith.
  let manualLoop g =
        case randomizedMedianWith g v of
          (Just m, g') -> (Just m, g')
          (Nothing, g') -> manualLoop g'
      (rLV, gLV) = lasVegasMedianWith g0 v
      (rManual, gManual) = manualLoop g0
  assertEqual "lasVegasMedianWith result matches manual loop" rManual rLV
  assertEqual "lasVegasMedianWith generator matches manual loop" (nextWord gManual) (nextWord gLV)

  -- Mean variants also preserve/advance the generator and compute even-length means.
  let (rEmptyMean, gEmptyMean) = randomizedMedianMeanWith g0 (VU.empty :: VU.Vector Double)
      (rSmallMean, gSmallMean) = randomizedMedianMeanWith g0 (VU.fromList [1 .. 10 :: Double])
      (rSmallLVMean, gSmallLVMean) = lasVegasMedianMeanWith g0 (VU.fromList [1 .. 10 :: Double])
      vEven = VU.fromList [1 .. 1_000 :: Double]
      (rMean, gMean) = randomizedMedianMeanWith g0 v
      (rLVMean, gLVMean) = lasVegasMedianMeanWith g0 v
      (rEvenMean, _) = lasVegasMedianMeanWith g0 vEven
      rEvenMeanM = runSTGen_ g0 (`lasVegasMedianMeanM` vEven)
      rRandMeanM = runSTGen_ g0 (`randomizedMedianMeanM` vEven)
  assertEqual "empty MeanWith returns Nothing" Nothing rEmptyMean
  assertEqual "empty MeanWith preserves generator" (nextWord g0) (nextWord gEmptyMean)
  assertEqual "small MeanWith returns exact even mean" (Just 5.5) rSmallMean
  assertEqual "small MeanWith preserves generator" (nextWord g0) (nextWord gSmallMean)
  assertEqual "small lasVegasMedianMeanWith returns exact even mean" (Just 5.5) rSmallLVMean
  assertEqual "small lasVegasMedianMeanWith preserves generator" (nextWord g0) (nextWord gSmallLVMean)
  assertBool "rMean exact or Nothing" (maybe True (== 501.0) rMean)
  assertEqual "gMean matches sampleSize draws" (nextWord expectedG1) (nextWord gMean)
  assertEqual "rLVMean exact" (Just 501.0) rLVMean
  assertEqual "gLVMean matches manual loop" (nextWord gManual) (nextWord gLVMean)
  assertEqual "even lasVegasMedianMeanWith" (Just 500.5) rEvenMean
  assertEqual "even lasVegasMedianMeanM" (Just 500.5) rEvenMeanM
  assertBool "even randomizedMedianMeanM exact or Nothing" (maybe True (== 500.5) rRandMeanM)

testFailureRate :: IO ()
testFailureRate = do
  let n = 10_001 :: Int
      v = VU.fromList [1 .. n]
      trials = 200 :: Int
      results = [randomizedMedian (mkStdGen s) v | s <- [1 .. trials]]
      successes = catMaybes results
      failures = trials - length successes
  assertBool "every successful trial returns the exact median" (all (== 5001) successes)
  -- Chebyshev upper bound for n = 10_001 is n^(-1/4) ~= 0.10; empirical rate is near 0%.
  assertBool
    ("too many failures: " <> show failures <> " / " <> show trials)
    (failures <= 5)

testTerminationSafety :: IO ()
testTerminationSafety = do
  let v = VU.fromList [1 .. 500 :: Int]
  assertEqual "broken RNG falls back cleanly" (Just 251) (lasVegasMedian BrokenGen v)
  let nan = 0 / 0 :: Double
      nanVec = VU.replicate 1_000 nan
  case lasVegasMedian (mkStdGen 1) nanVec of
    Just x -> assertBool "NaN vector terminates with NaN" (isNaN x)
    Nothing -> assertFailure "non-empty vector should return Just"
  -- Mixed finite + NaN vector exercises the d < u interior-buffer scan path.
  let mixedVec = VU.fromList ([1 .. 450] <> replicate 100 nan <> [451 .. 900])
  case lasVegasMedian (mkStdGen 42) mixedVec of
    Just _ -> pure ()
    Nothing -> assertFailure "mixed NaN vector should terminate with Just"
  case lasVegasMedianMean (mkStdGen 42) mixedVec of
    Just _ -> pure ()
    Nothing -> assertFailure "mixed NaN vector (mean) should terminate with Just"

extractExports :: [String] -> [String]
extractExports ls =
  let afterHeader = drop 1 (dropWhile (not . ("module Statistics.Median.Randomized (" `isPrefixOf`)) ls)
      exportLines = takeWhile (not . (") where" `isPrefixOf`)) afterHeader
      parseLine l =
        let trimmed = dropWhile (== ' ') l
            ident = takeWhile isIdentChar trimmed
         in if null ident || "--" `isPrefixOf` trimmed
              then Nothing
              else Just ident
   in mapMaybe parseLine exportLines

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\''

tokenizeIdents :: String -> [String]
tokenizeIdents [] = []
tokenizeIdents s =
  case dropWhile (not . isIdentChar) s of
    [] -> []
    rest ->
      let (tok, after) = span isIdentChar rest
       in tok : tokenizeIdents after

testAllExportsExercised :: IO ()
testAllExportsExercised = do
  libSrc <- lines <$> readFile "lib/Statistics/Median/Randomized.hs"
  let exports = extractExports libSrc
  assertBool "parsed non-empty export list" (not (null exports))
  testTokens <-
    concatMap tokenizeIdents
      <$> mapM readFile ["test/Unit.hs", "test/Properties.hs", "test/Example.hs"]
  let missing = filter (`notElem` testTokens) exports
  assertEqual "all exported functions appear in the test suite" [] missing
