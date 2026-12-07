{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module: Statistics.Median.Randomized.Internal.Select
Copyright: (c) 2025 Jose Storopoli
License: MIT
Maintainer: Jose Storopoli <jose@storopoli.com>

In-place introselect, introsort, and range extrema on generic mutable vectors.
-}
module Statistics.Median.Randomized.Internal.Select (
  selectInPlace,
  sortInPlace,
  minInRange,
  maxInRange,
  insertionSortRange,
  heapSortRange,
  hasLeftChild,
) where

import Control.Monad (when)
import Control.Monad.Primitive (PrimMonad, PrimState)
import Data.Bits (countLeadingZeros, finiteBitSize, unsafeShiftL, unsafeShiftR)
import qualified Data.Vector.Generic.Mutable as VGM

-- | Cutoff below which insertion sort is used.
insertionThreshold :: Int
insertionThreshold = 16
{-# INLINE insertionThreshold #-}

-- | Maximum recursion depth before falling back to heapsort: @2 * floor(log2 n) + 2@.
maxDepth :: Int -> Int
maxDepth !len
  | len <= 1 = 0
  | otherwise = 2 * (finiteBitSize (0 :: Int) - countLeadingZeros len)
{-# INLINE maxDepth #-}

{- | Whether node @root@ has a left child inside a 0-indexed binary heap of
size @bound@. Checking @root < bound \`div\` 2@ before computing
@2 * root + 1@ prevents signed 'Int' overflow on 32-bit platforms.
-}
hasLeftChild :: Int -> Int -> Bool
hasLeftChild !root !bound = root >= 0 && bound > 0 && root < (bound `unsafeShiftR` 1)
{-# INLINE hasLeftChild #-}

{- | In-place introselect on the slice @[lo .. hi]@.

Precondition: @0 <= lo <= k <= hi < VGM.length mv@.

Postcondition: @mv[lo .. hi]@ is a permutation of its original elements such
that every element in @mv[lo .. k - 1]@ is @<= mv[k]@ and every element in
@mv[k + 1 .. hi]@ is @>= mv[k]@.

Average-case time: \(O(m)\); worst-case time: \(O(m \log m)\) via heapsort
fallback, where \(m = hi - lo + 1\). Auxiliary space: \(O(1)\).
-}
selectInPlace ::
  (PrimMonad m, VGM.MVector v a, Ord a) =>
  v (PrimState m) a ->
  Int ->
  Int ->
  Int ->
  m ()
selectInPlace mv !lo0 !hi0 !k = go lo0 hi0 (maxDepth (hi0 - lo0 + 1))
 where
  go !lo !hi !depth
    | hi - lo < insertionThreshold = insertionSortRange mv lo hi
    | depth <= 0 = heapSortRange mv lo hi
    | otherwise = do
        pivot <- medianOf3 mv lo hi
        p <- partitionHoare mv lo hi pivot
        if p < lo || p >= hi
          -- Only reachable for a non-total Ord (e.g. NaN); guarantee termination.
          then heapSortRange mv lo hi
          else
            if k <= p
              then go lo p (depth - 1)
              else go (p + 1) hi (depth - 1)
{-# INLINE selectInPlace #-}

{- | In-place introsort on the slice @[lo .. hi]@.

Precondition: @0 <= lo <= hi < VGM.length mv@.

Worst-case time: \(O(m \log m)\), where \(m = hi - lo + 1\).
-}
sortInPlace ::
  (PrimMonad m, VGM.MVector v a, Ord a) =>
  v (PrimState m) a ->
  Int ->
  Int ->
  m ()
sortInPlace mv !lo0 !hi0
  | lo0 >= hi0 = pure ()
  | otherwise = go lo0 hi0 (maxDepth (hi0 - lo0 + 1))
 where
  go !lo !hi !depth
    | hi - lo < insertionThreshold = insertionSortRange mv lo hi
    | depth <= 0 = heapSortRange mv lo hi
    | otherwise = do
        pivot <- medianOf3 mv lo hi
        p <- partitionHoare mv lo hi pivot
        if p < lo || p >= hi
          then heapSortRange mv lo hi
          else do
            go lo p (depth - 1)
            go (p + 1) hi (depth - 1)
{-# INLINE sortInPlace #-}

{- | Sort the three elements at @lo@, @mid@, and @hi@ in place and return the
median value (now stored at @mid@).
-}
medianOf3 ::
  (PrimMonad m, VGM.MVector v a, Ord a) =>
  v (PrimState m) a ->
  Int ->
  Int ->
  m a
medianOf3 mv !lo !hi = do
  let !mid = lo + ((hi - lo) `unsafeShiftR` 1)
  a <- VGM.unsafeRead mv lo
  b <- VGM.unsafeRead mv mid
  c <- VGM.unsafeRead mv hi
  -- Sort (a, b, c) into (a2 <= b2 <= c2) and write back.
  let (a1, b1) = if b < a then (b, a) else (a, b)
      (a2, c1) = if c < a1 then (c, a1) else (a1, c)
      (b2, c2) = if c1 < b1 then (c1, b1) else (b1, c1)
  VGM.unsafeWrite mv lo a2
  VGM.unsafeWrite mv mid b2
  VGM.unsafeWrite mv hi c2
  pure b2
{-# INLINE medianOf3 #-}

{- | Hoare two-way partition of @mv[lo .. hi]@ around @pivot@.

Returns @p@ such that every element in @mv[lo .. p]@ is @<= pivot@ and every
element in @mv[p + 1 .. hi]@ is @>= pivot@. When @pivot@ occurs at an index
strictly less than @hi@ (guaranteed by 'medianOf3' for total orders with
@hi - lo >= 2@), @lo <= p < hi@.
-}
partitionHoare ::
  (PrimMonad m, VGM.MVector v a, Ord a) =>
  v (PrimState m) a ->
  Int ->
  Int ->
  a ->
  m Int
partitionHoare mv !lo !hi pivot = go lo hi
 where
  go !i !j = scanRight i
   where
    scanRight !ii
      | ii > hi = pure j
      | otherwise = do
          xi <- VGM.unsafeRead mv ii
          if xi < pivot
            then scanRight (ii + 1)
            else scanLeft ii xi j

    scanLeft !ii xi !jj
      | jj < lo = pure jj
      | otherwise = do
          xj <- VGM.unsafeRead mv jj
          if pivot < xj
            then scanLeft ii xi (jj - 1)
            else
              if ii >= jj
                then pure jj
                else do
                  VGM.unsafeWrite mv ii xj
                  VGM.unsafeWrite mv jj xi
                  go (ii + 1) (jj - 1)
{-# INLINE partitionHoare #-}

-- | In-place insertion sort on @mv[lo .. hi]@.
insertionSortRange ::
  (PrimMonad m, VGM.MVector v a, Ord a) =>
  v (PrimState m) a ->
  Int ->
  Int ->
  m ()
insertionSortRange mv !lo !hi = go (lo + 1)
 where
  go !i
    | i > hi = pure ()
    | otherwise = do
        key <- VGM.unsafeRead mv i
        insert key (i - 1)
        go (i + 1)

  insert key !j
    | j < lo = VGM.unsafeWrite mv lo key
    | otherwise = do
        x <- VGM.unsafeRead mv j
        if key < x
          then do
            VGM.unsafeWrite mv (j + 1) x
            insert key (j - 1)
          else VGM.unsafeWrite mv (j + 1) key
{-# INLINE insertionSortRange #-}

-- | In-place heapsort on @mv[lo .. hi]@.
heapSortRange ::
  (PrimMonad m, VGM.MVector v a, Ord a) =>
  v (PrimState m) a ->
  Int ->
  Int ->
  m ()
heapSortRange mv !lo !hi
  | len <= 1 = pure ()
  | otherwise = do
      buildHeap ((len `unsafeShiftR` 1) - 1)
      extractAll (len - 1)
 where
  !len = hi - lo + 1

  buildHeap !r
    | r < 0 = pure ()
    | otherwise = do
        siftDown r len
        buildHeap (r - 1)

  extractAll !end
    | end <= 0 = pure ()
    | otherwise = do
        VGM.unsafeSwap mv lo (lo + end)
        siftDown 0 end
        extractAll (end - 1)

  siftDown !root !bound =
    when (hasLeftChild root bound) $ do
      let !left = (root `unsafeShiftL` 1) + 1
          !right = left + 1
      rootVal <- VGM.unsafeRead mv (lo + root)
      leftVal <- VGM.unsafeRead mv (lo + left)
      (best, bestVal) <-
        if right < bound
          then do
            rightVal <- VGM.unsafeRead mv (lo + right)
            pure (if leftVal < rightVal then (right, rightVal) else (left, leftVal))
          else pure (left, leftVal)
      when (rootVal < bestVal) $ do
        VGM.unsafeWrite mv (lo + root) bestVal
        VGM.unsafeWrite mv (lo + best) rootVal
        siftDown best bound
{-# INLINE heapSortRange #-}

{- | Minimum element in @mv[lo .. hi]@.

Precondition: @0 <= lo <= hi < VGM.length mv@.
-}
minInRange ::
  (PrimMonad m, VGM.MVector v a, Ord a) =>
  v (PrimState m) a ->
  Int ->
  Int ->
  m a
minInRange mv !lo !hi = do
  x0 <- VGM.unsafeRead mv lo
  go (lo + 1) x0
 where
  go !i !acc
    | i > hi = pure acc
    | otherwise = do
        x <- VGM.unsafeRead mv i
        go (i + 1) (min x acc)
{-# INLINE minInRange #-}

{- | Maximum element in @mv[lo .. hi]@.

Precondition: @0 <= lo <= hi < VGM.length mv@.
-}
maxInRange ::
  (PrimMonad m, VGM.MVector v a, Ord a) =>
  v (PrimState m) a ->
  Int ->
  Int ->
  m a
maxInRange mv !lo !hi = do
  x0 <- VGM.unsafeRead mv lo
  go (lo + 1) x0
 where
  go !i !acc
    | i > hi = pure acc
    | otherwise = do
        x <- VGM.unsafeRead mv i
        go (i + 1) (max acc x)
{-# INLINE maxInRange #-}
