{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module: Statistics.Median.Randomized
Copyright: (c) 2025 Jose Storopoli
License: MIT
Maintainer: Jose Storopoli <jose@storopoli.com>

A pure Haskell implementation of the randomized linear-time median algorithm
(Algorithm 3.1) from Michael Mitzenmacher and Eli Upfal,
/Probability and Computing: Randomization and Probabilistic Techniques in Algorithms and Data Analysis/
(2nd ed., Cambridge University Press, 2017).

Given a vector \(S\) of \(n\) elements over a totally ordered type:

1. Sample a multiset \(R\) of \(r = \lceil n^{3/4} \rceil\) elements from
   \(S\) uniformly at random with replacement.
2. Select the lower bracket \(d\) at 1-based rank
   \(\lfloor \tfrac{1}{2} n^{3/4} - \sqrt{n} \rfloor\) and the upper bracket
   \(u\) at 1-based rank
   \(\lceil \tfrac{1}{2} n^{3/4} + \sqrt{n} \rceil\) in \(R\).
3. Scan \(S\) once without copying it, counting elements \(< d\), \(== d\),
   and \(== u\), and collecting elements strictly in \((d, u)\) into a scratch
   buffer capped at \(4 r\).
4. If the target rank falls outside \([d, u]\), or if a requested rank lands
   strictly inside \((d, u)\) while the interior count exceeds \(4 r\), fail
   and return 'Nothing'. Otherwise resolve the exact median from the scratch
   buffer via in-place introselect.

== Guarantees and complexity

* __One-sided error (Las Vegas):__ Every function either returns the /exact/
  median or 'Nothing'—it never returns an approximate or wrong value.
* __Success probability:__ On a single attempt ('randomizedMedian'), the
  textbook Chebyshev analysis bounds failure probability by \(n^{ -1/4}\) for
  distinct elements and a single rank (e.g. \(\le 0.032\) for \(n = 10^6\),
  \(\le 0.018\) for \(n = 10^7\)); empirical failure rates are much lower. The
  'lasVegasMedian' family retries up to 64 attempts with fresh randomness and
  falls back to 'exactMedian' if all 64 fail (probability \(< 10^{ -23}\) under
  a valid PRNG and total order), guaranteeing termination as long as bounded
  draws ('uniformR' / 'uniformRM') from the supplied generator terminate.
* __Time and space:__ A single randomized attempt for \(n > 30\) runs in
  \(O(n)\) time with a single read-only sequential pass over the input vector
  and \(O(n^{3/4})\) auxiliary space (no copy of the input). For small inputs
  where the asymptotic bracket indices do not fall inside \(R\) (\(n \le 30\)),
  the algorithm falls back directly to exact in-place selection on a small copy
  in \(O(1)\) time and space (leaving the generator unchanged in @*With@
  variants). If 'lasVegasMedian' ever exhausts its 64-attempt cap, the
  deterministic fallback copies the input (\(O(n)\) auxiliary space,
  \(O(n \log n)\) worst-case time).
* __Optimization flag:__ Because the API is polymorphic over
  "Data.Vector.Generic", compile client code with @-O@ (Cabal's default) so GHC
  specializes the generic vector loops to unboxed operations.
* __Duplicates, ties, and total orders:__ Duplicate elements (including
  all-equal or heavily tied vectors) are handled accurately without overflowing
  the interior buffer. For types where 'Eq' ignores auxiliary payload fields,
  which equal representative is returned when the median lies in a tie is
  seed-dependent. Inputs must obey the 'Ord' total-order laws; floating-point
  @NaN@ values violate total ordering and produce unspecified results (though
  they will never crash or loop forever).

== Even-length inputs

* Functions without a @Mean@ suffix ('randomizedMedian', 'lasVegasMedian',
  'exactMedian') require only 'Ord' and return the /upper median/ (the element
  at 0-based index @n \`div\` 2@ in sorted order) when \(n\) is even, and the
  unique middle element when \(n\) is odd.
* Functions with a @Mean@ suffix ('randomizedMedianMean',
  'lasVegasMedianMean', 'exactMedianMean') additionally require 'Fractional'
  and return the arithmetic mean of the two middle elements when \(n\) is even
  (avoiding intermediate overflow on large finite floating-point values while
  preserving subnormal precision; @[-Infinity, +Infinity]@ yields @NaN@), and
  the exact middle element when \(n\) is odd.

== Usage

> import qualified Data.Vector.Unboxed as VU
> import Statistics.Median.Randomized
> import System.Random (mkStdGen)
>
> -- | Compute the median of an unboxed vector with a deterministic seed.
> vectorExample :: Maybe Double
> vectorExample =
>   let xs = VU.fromList [1 .. 10001 :: Double]
>    in lasVegasMedian (mkStdGen 42) xs
>
> -- | Compute the exact statistical median (mean of two middle elements when even).
> evenMeanExample :: Maybe Double
> evenMeanExample =
>   let xs = VU.fromList [1 .. 10000 :: Double]
>    in lasVegasMedianMean (mkStdGen 42) xs
>
> -- | Compute the Las Vegas median in IO using the global RNG.
> ioExample :: IO (Maybe Int)
> ioExample = do
>   let xs = VU.fromList [1 .. 10001 :: Int]
>   lasVegasMedianIO xs
-}
module Statistics.Median.Randomized (
  -- * Single-attempt randomized median (Algorithm 3.1)
  randomizedMedian,
  randomizedMedianWith,
  randomizedMedianM,
  randomizedMedianIO,
  randomizedMedianMean,
  randomizedMedianMeanWith,
  randomizedMedianMeanM,
  randomizedMedianMeanIO,

  -- * Las Vegas median (automatic retry)
  lasVegasMedian,
  lasVegasMedianWith,
  lasVegasMedianM,
  lasVegasMedianIO,
  lasVegasMedianMean,
  lasVegasMedianMeanWith,
  lasVegasMedianMeanM,
  lasVegasMedianMeanIO,

  -- * Exact deterministic median
  exactMedian,
  exactMedianMean,

  -- * List convenience functions
  randomizedMedianList,
  randomizedMedianMeanList,
  lasVegasMedianList,
  lasVegasMedianMeanList,
  exactMedianList,
  exactMedianMeanList,
) where

import Control.Monad (when)
import Control.Monad.Primitive (PrimMonad, PrimState)
import Control.Monad.ST (ST, runST)
import Data.Bits ((.|.))
import qualified Data.Vector as V
import qualified Data.Vector.Generic as VG
import qualified Data.Vector.Generic.Mutable as VGM
import GHC.Exts (Int (..), dataToTag#)
import Statistics.Median.Randomized.Internal.Select (
  maxInRange,
  minInRange,
  selectInPlace,
 )
import System.Random (RandomGen, newStdGen, uniformR)
import System.Random.Stateful (StatefulGen, uniformRM)

{- | Maximum randomized retry attempts in 'lasVegasBoundsPure' /
'lasVegasBoundsM' before falling back to 'exactBoundsM'. With a valid PRNG
and total order, the probability of hitting this cap is less than
@0.43^64 < 10^-23@; the cap guarantees termination as long as bounded draws
from the generator terminate.
-}
maxLasVegasAttempts :: Int
maxLasVegasAttempts = 64
{-# INLINE maxLasVegasAttempts #-}

{- | Branchless 'Bool' to @0@/@1@ conversion. On primitive comparisons GHC
cancels @dataToTag# . tagToEnum#@ into the raw comparison primop with no
conditional jump.
-}
boolToInt :: Bool -> Int
boolToInt b = I# (dataToTag# b)
{-# INLINE boolToInt #-}

-- ==================== SINGLE-ATTEMPT RANDOMIZED MEDIAN ====================

{- | Single attempt of Mitzenmacher & Upfal's Algorithm 3.1.

Returns 'Nothing' if the vector is empty or if the random sample fails to
bracket the median (probability at most \(n^{ -1/4}\) for distinct elements).
Otherwise returns the exact median (upper median at 0-based index
@n \`div\` 2@ for even lengths).
-}
randomizedMedian ::
  (VG.Vector v a, Ord a, RandomGen g) =>
  g ->
  v a ->
  Maybe a
randomizedMedian g v = fst (randomizedMedianWith g v)
{-# INLINEABLE randomizedMedian #-}

{- | Like 'randomizedMedian', also returning the updated random generator.

For empty vectors and small vectors (\(n \le 30\)) handled via the exact
fallback, the generator is returned unchanged.
-}
randomizedMedianWith ::
  (VG.Vector v a, Ord a, RandomGen g) =>
  g ->
  v a ->
  (Maybe a, g)
randomizedMedianWith g v
  | n == 0 = (Nothing, g)
  | otherwise =
      case runST (randomizedMedianBoundsPure g v mid mid) of
        (Nothing, g') -> (Nothing, g')
        (Just (!m, _), g') -> (Just m, g')
 where
  !n = VG.length v
  !mid = n `div` 2
{-# INLINEABLE randomizedMedianWith #-}

{- | Monadic single attempt of Algorithm 3.1 using any 'StatefulGen' in a
'PrimMonad' (such as 'ST' or 'IO', including @mwc-random@ generators).
-}
randomizedMedianM ::
  (VG.Vector v a, Ord a, PrimMonad m, StatefulGen g m) =>
  g ->
  v a ->
  m (Maybe a)
randomizedMedianM gen v
  | n == 0 = pure Nothing
  | otherwise = do
      res <- randomizedMedianBoundsM gen v mid mid
      pure $! strictFst res
 where
  !n = VG.length v
  !mid = n `div` 2
{-# INLINEABLE randomizedMedianM #-}

{- | Single attempt of Algorithm 3.1 in 'IO', splitting the global standard
generator once via 'newStdGen'.
-}
randomizedMedianIO ::
  (VG.Vector v a, Ord a) =>
  v a ->
  IO (Maybe a)
randomizedMedianIO v = do
  g <- newStdGen
  pure $! randomizedMedian g v
{-# INLINEABLE randomizedMedianIO #-}

{- | Single attempt of Algorithm 3.1 returning the statistical median: the exact
middle element for odd-length vectors, and the arithmetic mean of the two
middle elements for even-length vectors.
-}
randomizedMedianMean ::
  (VG.Vector v a, Ord a, Fractional a, RandomGen g) =>
  g ->
  v a ->
  Maybe a
randomizedMedianMean g v = fst (randomizedMedianMeanWith g v)
{-# INLINEABLE randomizedMedianMean #-}

{- | Like 'randomizedMedianMean', also returning the updated random generator.

For empty vectors and small vectors (\(n \le 30\)) handled via the exact
fallback, the generator is returned unchanged.
-}
randomizedMedianMeanWith ::
  (VG.Vector v a, Ord a, Fractional a, RandomGen g) =>
  g ->
  v a ->
  (Maybe a, g)
randomizedMedianMeanWith g v
  | n == 0 = (Nothing, g)
  | otherwise =
      case runST (randomizedMedianBoundsPure g v loRank hiRank) of
        (Nothing, g') -> (Nothing, g')
        (Just pair, g') ->
          let !m = combineBounds loRank hiRank pair
           in (Just m, g')
 where
  !n = VG.length v
  !hiRank = n `div` 2
  !loRank = (n - 1) `div` 2
{-# INLINEABLE randomizedMedianMeanWith #-}

{- | Monadic single attempt of Algorithm 3.1 returning the statistical median
(mean of the two middle elements when the length is even).
-}
randomizedMedianMeanM ::
  (VG.Vector v a, Ord a, Fractional a, PrimMonad m, StatefulGen g m) =>
  g ->
  v a ->
  m (Maybe a)
randomizedMedianMeanM gen v
  | n == 0 = pure Nothing
  | otherwise = do
      res <- randomizedMedianBoundsM gen v loRank hiRank
      pure $! strictCombine loRank hiRank res
 where
  !n = VG.length v
  !hiRank = n `div` 2
  !loRank = (n - 1) `div` 2
{-# INLINEABLE randomizedMedianMeanM #-}

{- | Single attempt of 'randomizedMedianMean' in 'IO', splitting the global
standard generator once via 'newStdGen'.
-}
randomizedMedianMeanIO ::
  (VG.Vector v a, Ord a, Fractional a) =>
  v a ->
  IO (Maybe a)
randomizedMedianMeanIO v = do
  g <- newStdGen
  pure $! randomizedMedianMean g v
{-# INLINEABLE randomizedMedianMeanIO #-}

-- ==================== LAS VEGAS MEDIAN (WITH RETRY) ====================

{- | Las Vegas randomized median: repeats Algorithm 3.1 with fresh randomness
until it succeeds (falling back to 'exactMedian' after 64 consecutive failed
attempts).

Returns 'Nothing' /only/ when the vector is empty. On any non-empty vector,
always returns the exact median (upper median at 0-based index @n \`div\` 2@
for even lengths).
-}
lasVegasMedian ::
  (VG.Vector v a, Ord a, RandomGen g) =>
  g ->
  v a ->
  Maybe a
lasVegasMedian g v = fst (lasVegasMedianWith g v)
{-# INLINEABLE lasVegasMedian #-}

{- | Like 'lasVegasMedian', also returning the updated random generator.

For empty vectors and small vectors (\(n \le 30\)) handled via the exact
fallback, the generator is returned unchanged.
-}
lasVegasMedianWith ::
  (VG.Vector v a, Ord a, RandomGen g) =>
  g ->
  v a ->
  (Maybe a, g)
lasVegasMedianWith g v
  | n == 0 = (Nothing, g)
  | otherwise =
      let !((!m, _), g') = runST (lasVegasBoundsPure g v mid mid)
       in (Just m, g')
 where
  !n = VG.length v
  !mid = n `div` 2
{-# INLINEABLE lasVegasMedianWith #-}

{- | Monadic Las Vegas randomized median using any 'StatefulGen' in a
'PrimMonad'.
-}
lasVegasMedianM ::
  (VG.Vector v a, Ord a, PrimMonad m, StatefulGen g m) =>
  g ->
  v a ->
  m (Maybe a)
lasVegasMedianM gen v
  | n == 0 = pure Nothing
  | otherwise = do
      (!m, _) <- lasVegasBoundsM gen v mid mid
      pure (Just m)
 where
  !n = VG.length v
  !mid = n `div` 2
{-# INLINEABLE lasVegasMedianM #-}

{- | Las Vegas randomized median in 'IO', splitting the global standard
generator once via 'newStdGen'.
-}
lasVegasMedianIO ::
  (VG.Vector v a, Ord a) =>
  v a ->
  IO (Maybe a)
lasVegasMedianIO v = do
  g <- newStdGen
  pure $! lasVegasMedian g v
{-# INLINEABLE lasVegasMedianIO #-}

{- | Las Vegas statistical median: returns 'Nothing' only for empty vectors;
otherwise returns the exact middle element (odd length) or the arithmetic mean
of the two middle elements (even length).
-}
lasVegasMedianMean ::
  (VG.Vector v a, Ord a, Fractional a, RandomGen g) =>
  g ->
  v a ->
  Maybe a
lasVegasMedianMean g v = fst (lasVegasMedianMeanWith g v)
{-# INLINEABLE lasVegasMedianMean #-}

{- | Like 'lasVegasMedianMean', also returning the updated random generator.

For empty vectors and small vectors (\(n \le 30\)) handled via the exact
fallback, the generator is returned unchanged.
-}
lasVegasMedianMeanWith ::
  (VG.Vector v a, Ord a, Fractional a, RandomGen g) =>
  g ->
  v a ->
  (Maybe a, g)
lasVegasMedianMeanWith g v
  | n == 0 = (Nothing, g)
  | otherwise =
      let !(!pair, g') = runST (lasVegasBoundsPure g v loRank hiRank)
          !m = combineBounds loRank hiRank pair
       in (Just m, g')
 where
  !n = VG.length v
  !hiRank = n `div` 2
  !loRank = (n - 1) `div` 2
{-# INLINEABLE lasVegasMedianMeanWith #-}

{- | Monadic Las Vegas statistical median using any 'StatefulGen' in a
'PrimMonad'.
-}
lasVegasMedianMeanM ::
  (VG.Vector v a, Ord a, Fractional a, PrimMonad m, StatefulGen g m) =>
  g ->
  v a ->
  m (Maybe a)
lasVegasMedianMeanM gen v
  | n == 0 = pure Nothing
  | otherwise = do
      pair <- lasVegasBoundsM gen v loRank hiRank
      let !m = combineBounds loRank hiRank pair
      pure (Just m)
 where
  !n = VG.length v
  !hiRank = n `div` 2
  !loRank = (n - 1) `div` 2
{-# INLINEABLE lasVegasMedianMeanM #-}

{- | Las Vegas statistical median in 'IO', splitting the global standard
generator once via 'newStdGen'.
-}
lasVegasMedianMeanIO ::
  (VG.Vector v a, Ord a, Fractional a) =>
  v a ->
  IO (Maybe a)
lasVegasMedianMeanIO v = do
  g <- newStdGen
  pure $! lasVegasMedianMean g v
{-# INLINEABLE lasVegasMedianMeanIO #-}

-- ==================== EXACT DETERMINISTIC MEDIAN ====================

{- | Exact deterministic median via in-place introselect on a mutable copy of
the input vector.

Requires \(O(n)\) average-case time (\(O(n \log n)\) worst-case) and \(O(n)\)
auxiliary space. For even-length vectors, returns the upper median (0-based
index @n \`div\` 2@).
-}
exactMedian ::
  (VG.Vector v a, Ord a) =>
  v a ->
  Maybe a
exactMedian v
  | n == 0 = Nothing
  | otherwise =
      let !(!m, _) = runST (exactBoundsM v mid mid)
       in Just m
 where
  !n = VG.length v
  !mid = n `div` 2
{-# INLINEABLE exactMedian #-}

{- | Exact deterministic statistical median via in-place introselect on a
mutable copy of the input vector.

Returns the exact middle element for odd-length vectors and the arithmetic mean
of the two middle elements for even-length vectors.
-}
exactMedianMean ::
  (VG.Vector v a, Ord a, Fractional a) =>
  v a ->
  Maybe a
exactMedianMean v
  | n == 0 = Nothing
  | otherwise =
      let !pair = runST (exactBoundsM v loRank hiRank)
       in Just $! combineBounds loRank hiRank pair
 where
  !n = VG.length v
  !hiRank = n `div` 2
  !loRank = (n - 1) `div` 2
{-# INLINEABLE exactMedianMean #-}

-- ==================== LIST CONVENIENCE FUNCTIONS ====================

{- | Single-attempt randomized median on a list.

Converts the list to a boxed 'V.Vector' in \(O(n)\) time and space. For best
performance on numeric data, store elements in an unboxed vector from
"Data.Vector.Unboxed" and call 'randomizedMedian' directly.
-}
randomizedMedianList ::
  (Ord a, RandomGen g) =>
  g ->
  [a] ->
  Maybe a
randomizedMedianList g = randomizedMedian g . V.fromList
{-# INLINEABLE randomizedMedianList #-}

-- | Single-attempt randomized statistical median on a list (averages the two middle elements when even).
randomizedMedianMeanList ::
  (Ord a, Fractional a, RandomGen g) =>
  g ->
  [a] ->
  Maybe a
randomizedMedianMeanList g = randomizedMedianMean g . V.fromList
{-# INLINEABLE randomizedMedianMeanList #-}

-- | Las Vegas randomized median on a list (retries on failure; returns 'Nothing' only for @[]@).
lasVegasMedianList ::
  (Ord a, RandomGen g) =>
  g ->
  [a] ->
  Maybe a
lasVegasMedianList g = lasVegasMedian g . V.fromList
{-# INLINEABLE lasVegasMedianList #-}

-- | Las Vegas randomized statistical median on a list (averages the two middle elements when even).
lasVegasMedianMeanList ::
  (Ord a, Fractional a, RandomGen g) =>
  g ->
  [a] ->
  Maybe a
lasVegasMedianMeanList g = lasVegasMedianMean g . V.fromList
{-# INLINEABLE lasVegasMedianMeanList #-}

-- | Exact deterministic median on a list (upper median for even lengths).
exactMedianList ::
  (Ord a) =>
  [a] ->
  Maybe a
exactMedianList = exactMedian . V.fromList
{-# INLINEABLE exactMedianList #-}

-- | Exact deterministic statistical median on a list (averages the two middle elements when even).
exactMedianMeanList ::
  (Ord a, Fractional a) =>
  [a] ->
  Maybe a
exactMedianMeanList = exactMedianMean . V.fromList
{-# INLINEABLE exactMedianMeanList #-}

-- ==================== CORE IMPLEMENTATION ====================

strictFst :: Maybe (a, b) -> Maybe a
strictFst Nothing = Nothing
strictFst (Just (!m, _)) = Just m
{-# INLINE strictFst #-}

strictCombine :: (Ord a, Fractional a) => Int -> Int -> Maybe (a, a) -> Maybe a
strictCombine _ _ Nothing = Nothing
strictCombine !loRank !hiRank (Just pair) = Just $! combineBounds loRank hiRank pair
{-# INLINE strictCombine #-}

{- | Combine two middle order statistics (@loVal <= hiVal@ for total orders).
Uses @(loVal + hiVal) / 2@ when it does not overflow (preserving precision on
subnormal floating-point values) and falls back to @loVal / 2 + hiVal / 2@
when the sum overflows outside @[loVal, hiVal]@.
-}
combineBounds :: (Ord a, Fractional a) => Int -> Int -> (a, a) -> a
combineBounds !loRank !hiRank (!loVal, !hiVal)
  | loRank == hiRank || loVal == hiVal = loVal
  | otherwise =
      let !m = (loVal + hiVal) / 2
       in if loVal <= m && m <= hiVal
            then m
            else loVal / 2 + hiVal / 2
{-# INLINE combineBounds #-}

lasVegasBoundsPure ::
  (VG.Vector v a, Ord a, RandomGen g) =>
  g ->
  v a ->
  Int ->
  Int ->
  ST s ((a, a), g)
lasVegasBoundsPure g0 v !loRank !hiRank = go maxLasVegasAttempts g0
 where
  go !remaining !g
    | remaining <= 0 = do
        pair <- exactBoundsM v loRank hiRank
        pure (pair, g)
    | otherwise = do
        (res, g') <- randomizedMedianBoundsPure g v loRank hiRank
        case res of
          Just pair -> pure (pair, g')
          Nothing -> go (remaining - 1) g'
{-# INLINE lasVegasBoundsPure #-}

lasVegasBoundsM ::
  (VG.Vector v a, Ord a, PrimMonad m, StatefulGen g m) =>
  g ->
  v a ->
  Int ->
  Int ->
  m (a, a)
lasVegasBoundsM gen v !loRank !hiRank = go maxLasVegasAttempts
 where
  go !remaining
    | remaining <= 0 = exactBoundsM v loRank hiRank
    | otherwise = do
        res <- randomizedMedianBoundsM gen v loRank hiRank
        case res of
          Just pair -> pure pair
          Nothing -> go (remaining - 1)
{-# INLINE lasVegasBoundsM #-}

exactBoundsM ::
  (VG.Vector v a, Ord a, PrimMonad m) =>
  v a ->
  Int ->
  Int ->
  m (a, a)
exactBoundsM v !loRank !hiRank = do
  let !n = VG.length v
  mv <- VG.thaw v
  selectInPlace mv 0 (n - 1) hiRank
  hiVal <- VGM.unsafeRead mv hiRank
  if loRank == hiRank
    then pure (hiVal, hiVal)
    else do
      loVal <- maxInRange mv 0 (hiRank - 1)
      pure (loVal, hiVal)
{-# INLINE exactBoundsM #-}

{- | Algorithm 3.1 sample size and bracket indices @sampleSize dIdx uIdx@.
Only 'samplePlan' constructs it, which ensures @0 <= dIdx < uIdx < sampleSize@.
-}
data SamplePlan = SamplePlan !Int !Int !Int

{- | Compute validated Algorithm 3.1 sampling parameters for a vector of length
@n@, or 'Nothing' when the asymptotic bracket indices do not fall inside the
sample (@n <= 30@).
-}
samplePlan :: Int -> Maybe SamplePlan
samplePlan !n
  | dIdx < 0 || uIdx >= sampleSize || dIdx >= uIdx = Nothing
  | otherwise = Just (SamplePlan sampleSize dIdx uIdx)
 where
  !nD = fromIntegral n :: Double
  !sqrtN = sqrt nD
  !n34 = sqrtN * sqrt sqrtN
  !sampleSize = ceiling n34 :: Int
  !dIdx = floor (0.5 * n34 - sqrtN) - 1 :: Int
  !uIdx = ceiling (0.5 * n34 + sqrtN) - 1 :: Int
{-# INLINE samplePlan #-}

{- | Pure-'RandomGen' entry point threading the generator directly without
@STRef@ mutation during sampling.
-}
randomizedMedianBoundsPure ::
  forall v a g s.
  (VG.Vector v a, Ord a, RandomGen g) =>
  g ->
  v a ->
  Int ->
  Int ->
  ST s (Maybe (a, a), g)
randomizedMedianBoundsPure g0 v !loRank !hiRank =
  case samplePlan n of
    Nothing -> do
      pair <- exactBoundsM v loRank hiRank
      pure (Just pair, g0)
    Just plan@(SamplePlan sampleSize _ _) -> do
      sample :: VG.Mutable v s a <- VGM.unsafeNew sampleSize
      let fillSample !i !g
            | i >= sampleSize = pure g
            | otherwise =
                let (!idx, !g') = uniformR (0, n - 1) g
                 in do
                      x <- VG.unsafeIndexM v idx
                      VGM.unsafeWrite sample i x
                      fillSample (i + 1) g'
      g1 <- fillSample 0 g0
      res <- resolveFromSampleM v sample plan loRank hiRank
      pure (res, g1)
 where
  !n = VG.length v
{-# INLINE randomizedMedianBoundsPure #-}

-- | Stateful-'StatefulGen' entry point.
randomizedMedianBoundsM ::
  forall v a m g.
  (VG.Vector v a, Ord a, PrimMonad m, StatefulGen g m) =>
  g ->
  v a ->
  Int ->
  Int ->
  m (Maybe (a, a))
randomizedMedianBoundsM gen v !loRank !hiRank =
  case samplePlan n of
    Nothing -> Just <$> exactBoundsM v loRank hiRank
    Just plan@(SamplePlan sampleSize _ _) -> do
      sample :: VG.Mutable v (PrimState m) a <- VGM.unsafeNew sampleSize
      let fillSample !i
            | i >= sampleSize = pure ()
            | otherwise = do
                idx <- uniformRM (0, n - 1) gen
                x <- VG.unsafeIndexM v idx
                VGM.unsafeWrite sample i x
                fillSample (i + 1)
      fillSample 0
      resolveFromSampleM v sample plan loRank hiRank
 where
  !n = VG.length v
{-# INLINE randomizedMedianBoundsM #-}

{- | Steps 2–8 of Mitzenmacher & Upfal Algorithm 3.1 given the filled sample
buffer @sample@ and its validated @SamplePlan@.
-}
resolveFromSampleM ::
  forall v a m.
  (VG.Vector v a, Ord a, PrimMonad m) =>
  v a ->
  VG.Mutable v (PrimState m) a ->
  SamplePlan ->
  Int ->
  Int ->
  m (Maybe (a, a))
resolveFromSampleM v sample (SamplePlan !sampleSize !dIdx !uIdx) !loRank !hiRank = do
  let !n = VG.length v

  -- Steps 2-4: Select bracket elements d and u from R in O(n^(3/4)) average-case time.
  selectInPlace sample 0 (sampleSize - 1) dIdx
  d <- VGM.unsafeRead sample dIdx
  selectInPlace sample (dIdx + 1) (sampleSize - 1) uIdx
  u <- VGM.unsafeRead sample uIdx

  -- Step 5: Single read-only pass over v.
  if not (d < u)
    then do
      -- Fast path when d == u (e.g. duplicate-heavy or constant vectors).
      let scanEq !i !ltD !eqD
            | i >= n = pure (ltD, eqD)
            | otherwise = do
                x <- VG.unsafeIndexM v i
                let !isLt = boolToInt (x < d)
                    !isEq = boolToInt (x == d)
                scanEq (i + 1) (ltD + isLt) (eqD + isEq)
      (ltD, eqD) <- scanEq 0 0 0
      if loRank >= ltD && hiRank < ltD + eqD
        then pure (Just (d, d))
        else pure Nothing
    else do
      let !limit = min n (4 * sampleSize)
      buf :: VG.Mutable v (PrimState m) a <- VGM.unsafeNew limit
      let scan !i !ltD !eqD !midLen !eqU
            | i >= n = pure (ltD, eqD, midLen, eqU)
            | otherwise = do
                x <- VG.unsafeIndexM v i
                let !isLt = boolToInt (x < d)
                    !isGt = boolToInt (x > u)
                if (isLt .|. isGt) /= 0
                  then scan (i + 1) (ltD + isLt) eqD midLen eqU
                  else
                    if x == d
                      then scan (i + 1) ltD (eqD + 1) midLen eqU
                      else
                        if x == u
                          then scan (i + 1) ltD eqD midLen (eqU + 1)
                          else do
                            when (midLen < limit) $
                              VGM.unsafeWrite buf midLen x
                            scan (i + 1) ltD eqD (midLen + 1) eqU

      (ltD, eqD, midLen, eqU) <- scan 0 0 0 0 0
      let !endD = ltD + eqD
          !endMid = endD + midLen
          !endU = endMid + eqU

      -- Step 6: Check that the target rank(s) lie within [d, u].
      if loRank < ltD || hiRank >= endU
        then pure Nothing
        else do
          let !loInMid = loRank >= endD && loRank < endMid
              !hiInMid = hiRank >= endD && hiRank < endMid
          -- Step 7: Fail if a requested rank needs the interior buffer and it overflowed 4 * r.
          if (loInMid || hiInMid) && midLen > limit
            then pure Nothing
            else
              -- Step 8: Resolve target rank(s) via introselect / range extrema.
              if loRank == hiRank
                then
                  if loRank < endD
                    then pure (Just (d, d))
                    else
                      if loRank >= endMid
                        then pure (Just (u, u))
                        else do
                          let !k = loRank - endD
                          selectInPlace buf 0 (midLen - 1) k
                          val <- VGM.unsafeRead buf k
                          pure (Just (val, val))
                else
                  if loInMid && hiInMid
                    then do
                      let !kLo = loRank - endD
                      selectInPlace buf 0 (midLen - 1) kLo
                      loVal <- VGM.unsafeRead buf kLo
                      hiVal <- minInRange buf (kLo + 1) (midLen - 1)
                      pure (Just (loVal, hiVal))
                    else do
                      loVal <-
                        if loRank < endD
                          then pure d
                          else
                            if loRank >= endMid
                              then pure u
                              else maxInRange buf 0 (midLen - 1)
                      hiVal <-
                        if hiRank < endD
                          then pure d
                          else
                            if hiRank >= endMid
                              then pure u
                              else minInRange buf 0 (midLen - 1)
                      pure (Just (loVal, hiVal))
{-# INLINE resolveFromSampleM #-}
