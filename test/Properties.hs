module Properties (testProperties) where

import Control.Monad.Primitive (PrimMonad, PrimState)
import Data.List (sort)
import qualified Data.Vector as V
import qualified Data.Vector.Generic as VG
import qualified Data.Vector.Generic.Mutable as VGM
import qualified Data.Vector.Unboxed as VU
import Statistics.Median.Randomized
import System.Random (mkStdGen)
import System.Random.Stateful (StatefulGen, runSTGen_, uniformRM)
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
        else Just ((s !! (mid - 1) + s !! mid) / 2)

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
    , testProperty "randomizedMedian never returns a wrong value (small/medium)" propOneSidedSmall
    , testProperty "randomizedMedian never returns a wrong value (large n=31..2000)" propOneSidedLarge
    , testProperty "randomizedMedianMean never returns a wrong value (Rational)" propOneSidedMean
    , testProperty "lasVegasMedian always matches exact median (large n=31..2000)" propLasVegasLarge
    , testProperty "lasVegasMedian always matches exact median (heavy duplicates)" propLasVegasDuplicates
    , testProperty "lasVegasMedianMean always matches exact mean (Rational, large)" propLasVegasMeanLarge
    , testProperty "lasVegasMedian is permutation-invariant" propPermutationInvariance
    , testProperty "randomizedMedian is deterministic for fixed seed" propDeterministic
    , testProperty "list wrappers agree with vector functions" propListWrappers
    ]

propExactUpperInt :: [Int] -> Property
propExactUpperInt xs = exactMedian (VU.fromList xs) === refUpper xs

propExactMeanRational :: [Rational] -> Property
propExactMeanRational xs = exactMedianMean (V.fromList xs) === refMean xs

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

propPermutationInvariance :: Int -> Int -> NonEmptyList Int -> Property
propPermutationInvariance seed1 seed2 (NonEmpty xs) =
  let v = VU.fromList xs
      vShuffled = shuffleVec seed1 v
   in lasVegasMedian (mkStdGen seed2) v === lasVegasMedian (mkStdGen seed2) vShuffled

propDeterministic :: Int -> [Int] -> Property
propDeterministic seed xs =
  let v = VU.fromList xs
   in randomizedMedian (mkStdGen seed) v === randomizedMedian (mkStdGen seed) v

propListWrappers :: Int -> [Int] -> Property
propListWrappers seed xs =
  let rs = map fromIntegral xs :: [Rational]
      g = mkStdGen seed
   in lasVegasMedianList g xs === refUpper xs
        .&&. lasVegasMedianMeanList g rs === refMean rs
        .&&. exactMedianList xs === refUpper xs
        .&&. exactMedianMeanList rs === refMean rs
