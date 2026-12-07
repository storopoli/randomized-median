module Properties (testProperties) where

import Control.Monad.Primitive (PrimMonad, PrimState)
import Data.List (sort)
import qualified Data.Vector as V
import qualified Data.Vector.Generic as VG
import qualified Data.Vector.Generic.Mutable as VGM
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word64)
import Statistics.Median.Randomized
import System.Random (RandomGen (..), StdGen, mkStdGen)
import System.Random.Stateful (StatefulGen, runSTGen, runSTGen_, uniformRM)
import Test.QuickCheck (
  Gen,
  NonEmptyList (..),
  Property,
  chooseInt,
  forAll,
  vectorOf,
  (.&&.),
  (===),
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

refUpper :: (Ord a) => [a] -> Maybe a
refUpper [] = Nothing
refUpper xs = Just (sort xs !! (length xs `div` 2))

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

shuffleInPlace :: (PrimMonad m, VGM.MVector v a, StatefulGen g m) => g -> v (PrimState m) a -> m ()
shuffleInPlace gen mv = go (VGM.length mv - 1)
 where
  go i
    | i <= 0 = pure ()
    | otherwise = do
        j <- uniformRM (0, i) gen
        VGM.unsafeSwap mv i j
        go (i - 1)

-- | Fisher-Yates shuffle for permutation-invariance properties.
shuffleVec :: (VG.Vector v a) => Int -> v a -> v a
shuffleVec seed v = runSTGen_ (mkStdGen seed) $ \gen -> do
  mv <- VG.thaw v
  shuffleInPlace gen mv
  VG.unsafeFreeze mv

genLargeInts :: Gen [Int]
genLargeInts = do
  n <- chooseInt (31, 2000)
  vectorOf n (chooseInt (-100000, 100000))

genDuplicateInts :: Gen [Int]
genDuplicateInts = do
  n <- chooseInt (31, 1500)
  k <- chooseInt (1, 6)
  vectorOf n (chooseInt (0, k - 1))

testProperties :: TestTree
testProperties =
  testGroup
    "QuickCheck properties"
    [ testProperty "exactMedian matches sorted reference (Int)" propExactUpperInt
    , testProperty "exactMedianMean matches sorted reference (Rational)" propExactMeanRational
    , testProperty "exactMedianMean matches sorted reference (Float)" propExactMeanFloat
    , testProperty "randomizedMedian never returns a wrong value (small/medium)" propOneSidedSmall
    , testProperty "randomizedMedian never returns a wrong value (large n=31..2000)" propOneSidedLarge
    , testProperty "randomizedMedianMean never returns a wrong value (Rational)" propOneSidedMean
    , testProperty "lasVegasMedian always matches exact median (large n=31..2000)" propLasVegasLarge
    , testProperty "lasVegasMedian always matches exact median (heavy duplicates)" propLasVegasDuplicates
    , testProperty "lasVegasMedianMean always matches exact mean (Rational, large)" propLasVegasMeanLarge
    , testProperty "lasVegasMedianMean always matches exact mean (heavy duplicates)" propLasVegasMeanDuplicates
    , testProperty "lasVegasMedianMean matches sorted reference (Float)" propLasVegasMeanFloat
    , testProperty "lasVegasMedian is permutation-invariant" propPermutationInvariance
    , testProperty "pure and stateful APIs agree for fixed seed" propPureStatefulAgreement
    , testProperty "pure and stateful APIs agree for fixed seed (large n=31..2000)" propPureStatefulAgreementLarge
    , testProperty "list wrappers agree with vector functions" propListWrappers
    ]

propExactUpperInt :: [Int] -> Property
propExactUpperInt xs = exactMedian (VU.fromList xs) === refUpper xs

propExactMeanRational :: [Rational] -> Property
propExactMeanRational xs = exactMedianMean (V.fromList xs) === refMean xs

propExactMeanFloat :: [Float] -> Property
propExactMeanFloat xs = exactMedianMean (VU.fromList xs) === refMean xs

propOneSidedSmall :: Int -> [Int] -> Property
propOneSidedSmall seed xs =
  case randomizedMedian (mkStdGen seed) (VU.fromList xs) of
    Nothing -> True === True
    Just m -> Just m === refUpper xs

propOneSidedLarge :: Int -> Property
propOneSidedLarge seed =
  forAll genLargeInts $ \xs ->
    case randomizedMedian (mkStdGen seed) (VU.fromList xs) of
      Nothing -> True === True
      Just m -> Just m === refUpper xs

propOneSidedMean :: Int -> Property
propOneSidedMean seed =
  forAll genLargeInts $ \xs ->
    let rs = map fromIntegral xs :: [Rational]
     in case randomizedMedianMean (mkStdGen seed) (V.fromList rs) of
          Nothing -> True === True
          Just m -> Just m === refMean rs

propLasVegasLarge :: Int -> Property
propLasVegasLarge seed =
  forAll genLargeInts $ \xs ->
    lasVegasMedian (mkStdGen seed) (VU.fromList xs) === refUpper xs

propLasVegasDuplicates :: Int -> Property
propLasVegasDuplicates seed =
  forAll genDuplicateInts $ \xs ->
    lasVegasMedian (mkStdGen seed) (VU.fromList xs) === refUpper xs

propLasVegasMeanLarge :: Int -> Property
propLasVegasMeanLarge seed =
  forAll genLargeInts $ \xs ->
    let rs = map fromIntegral xs :: [Rational]
     in lasVegasMedianMean (mkStdGen seed) (V.fromList rs) === refMean rs

propLasVegasMeanDuplicates :: Int -> Property
propLasVegasMeanDuplicates seed =
  forAll genDuplicateInts $ \xs ->
    let rs = map fromIntegral xs :: [Rational]
     in lasVegasMedianMean (mkStdGen seed) (V.fromList rs) === refMean rs

propLasVegasMeanFloat :: Int -> [Float] -> Property
propLasVegasMeanFloat seed xs =
  lasVegasMedianMean (mkStdGen seed) (VU.fromList xs) === refMean xs

propPermutationInvariance :: Int -> Int -> NonEmptyList Int -> Property
propPermutationInvariance seed1 seed2 (NonEmpty xs) =
  let v = VU.fromList xs
      vShuffled = shuffleVec seed1 v
   in lasVegasMedian (mkStdGen seed2) v === lasVegasMedian (mkStdGen seed2) vShuffled

pureStatefulAgreementOn :: Int -> [Int] -> Property
pureStatefulAgreementOn seed xs =
  let v1 = VU.fromList xs
      v2 = VU.force (VU.fromList xs)
      r1 = V.fromList (map fromIntegral xs :: [Rational])
      r2 = V.force r1
      genState :: StdGen -> Word64
      genState = fst . genWord64
      pureRes = randomizedMedian (mkStdGen seed) v1
      (withRes, gWith) = randomizedMedianWith (mkStdGen seed) v2
      (statefulRes, gStateful) = runSTGen (mkStdGen seed) (`randomizedMedianM` v2)
      lvPure = lasVegasMedian (mkStdGen seed) v1
      (lvWith, gLvWith) = lasVegasMedianWith (mkStdGen seed) v2
      (lvStateful, gLvStateful) = runSTGen (mkStdGen seed) (`lasVegasMedianM` v2)
      pureMean = randomizedMedianMean (mkStdGen seed) r1
      (withMean, gWithMean) = randomizedMedianMeanWith (mkStdGen seed) r2
      (statefulMean, gStatefulMean) = runSTGen (mkStdGen seed) (`randomizedMedianMeanM` r2)
      lvPureMean = lasVegasMedianMean (mkStdGen seed) r1
      (lvWithMean, gLvWithMean) = lasVegasMedianMeanWith (mkStdGen seed) r2
      (lvStatefulMean, gLvStatefulMean) = runSTGen (mkStdGen seed) (`lasVegasMedianMeanM` r2)
   in pureRes === withRes
        .&&. pureRes === statefulRes
        .&&. genState gWith === genState gStateful
        .&&. lvPure === lvWith
        .&&. lvPure === lvStateful
        .&&. genState gLvWith === genState gLvStateful
        .&&. pureMean === withMean
        .&&. pureMean === statefulMean
        .&&. genState gWithMean === genState gStatefulMean
        .&&. lvPureMean === lvWithMean
        .&&. lvPureMean === lvStatefulMean
        .&&. genState gLvWithMean === genState gLvStatefulMean

propPureStatefulAgreement :: Int -> [Int] -> Property
propPureStatefulAgreement = pureStatefulAgreementOn

propPureStatefulAgreementLarge :: Int -> Property
propPureStatefulAgreementLarge seed =
  forAll genLargeInts (pureStatefulAgreementOn seed)

propListWrappers :: Int -> [Int] -> Property
propListWrappers seed xs =
  let rs = map fromIntegral xs :: [Rational]
      g = mkStdGen seed
   in lasVegasMedianList g xs === refUpper xs
        .&&. lasVegasMedianMeanList g rs === refMean rs
        .&&. exactMedianList xs === refUpper xs
        .&&. exactMedianMeanList rs === refMean rs
