module Select (testSelect) where

import Control.Monad (forM_)
import Control.Monad.ST (runST)
import Data.List (sort)
import qualified Data.Vector as V
import qualified Data.Vector.Generic as VG
import qualified Data.Vector.Unboxed as VU
import Statistics.Median.Randomized.Internal.Select (
  hasLeftChild,
  heapSortRange,
  insertionSortRange,
  maxInRange,
  minInRange,
  selectInPlace,
  sortInPlace,
 )
import Test.QuickCheck (Property, chooseInt, counterexample, forAll, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

testSelect :: TestTree
testSelect =
  testGroup
    "Internal.Select"
    [ testProperty "selectInPlace satisfies partition postconditions (Int)" propSelectInt
    , testProperty "selectInPlace satisfies partition postconditions (Double)" propSelectDouble
    , testProperty "selectInPlace on sub-slice preserves outside elements" propSelectSlice
    , testProperty "selectInPlace handles heavy duplicates" propSelectDuplicates
    , testProperty "sortInPlace matches Data.List.sort" propSortInPlace
    , testProperty "heapSortRange matches Data.List.sort" propHeapSort
    , testProperty "insertionSortRange matches Data.List.sort" propInsertionSort
    , testProperty "minInRange and maxInRange match reference" propMinMax
    , testCase "selectInPlace handles adversarial inputs" testAdversarial
    , testCase "selectInPlace and sortInPlace terminate on NaN" testNaNTermination
    , testCase "hasLeftChild avoids signed Int overflow at heap boundaries" testHasLeftChildBoundary
    ]

runSelect :: (VG.Vector v a, Ord a) => v a -> Int -> Int -> Int -> v a
runSelect v lo hi k = runST $ do
  mv <- VG.thaw v
  selectInPlace mv lo hi k
  VG.unsafeFreeze mv

checkSelectInvariants :: (Ord a, Show a) => [a] -> Int -> Int -> Int -> [a] -> Property
checkSelectInvariants orig lo hi k out =
  let prefixOrig = take lo orig
      sliceOrig = take (hi - lo + 1) (drop lo orig)
      suffixOrig = drop (hi + 1) orig
      prefixOut = take lo out
      sliceOut = take (hi - lo + 1) (drop lo out)
      suffixOut = drop (hi + 1) out
      relK = k - lo
      pivotVal = sliceOut !! relK
      expectedVal = sort sliceOrig !! relK
      leftOk = all (<= pivotVal) (take relK sliceOut)
      rightOk = all (>= pivotVal) (drop (relK + 1) sliceOut)
   in counterexample
        ("lo=" <> show lo <> " hi=" <> show hi <> " k=" <> show k)
        ( prefixOut === prefixOrig
            .&&. suffixOut === suffixOrig
            .&&. sort sliceOut === sort sliceOrig
            .&&. pivotVal === expectedVal
            .&&. counterexample "left partition <= pivot" leftOk
            .&&. counterexample "right partition >= pivot" rightOk
        )

propSelectInt :: [Int] -> Property
propSelectInt xs
  | null xs = True === True
  | otherwise =
      let n = length xs
          v = VU.fromList xs
       in forAll (chooseInt (0, n - 1)) $ \k ->
            let out = VU.toList (runSelect v 0 (n - 1) k)
             in checkSelectInvariants xs 0 (n - 1) k out

propSelectDouble :: [Double] -> Property
propSelectDouble xs
  | null xs = True === True
  | otherwise =
      let n = length xs
          v = VU.fromList xs
       in forAll (chooseInt (0, n - 1)) $ \k ->
            let out = VU.toList (runSelect v 0 (n - 1) k)
             in checkSelectInvariants xs 0 (n - 1) k out

propSelectSlice :: [Int] -> Property
propSelectSlice xs
  | null xs = True === True
  | otherwise =
      let n = length xs
          v = V.fromList xs
       in forAll (chooseInt (0, n - 1)) $ \lo ->
            forAll (chooseInt (lo, n - 1)) $ \hi ->
              forAll (chooseInt (lo, hi)) $ \k ->
                let out = V.toList (runSelect v lo hi k)
                 in checkSelectInvariants xs lo hi k out

propSelectDuplicates :: [Int] -> Property
propSelectDuplicates raw
  | null raw = True === True
  | otherwise =
      let xs = map (`mod` 4) raw
          n = length xs
          v = VU.fromList xs
       in forAll (chooseInt (0, n - 1)) $ \k ->
            let out = VU.toList (runSelect v 0 (n - 1) k)
             in checkSelectInvariants xs 0 (n - 1) k out

propSortInPlace :: [Int] -> Property
propSortInPlace xs =
  let v = VU.fromList xs
      out = runST $ do
        mv <- VU.thaw v
        sortInPlace mv 0 (VU.length v - 1)
        VU.unsafeFreeze mv
   in VU.toList out === sort xs

propHeapSort :: [Int] -> Property
propHeapSort xs =
  let v = VU.fromList xs
      out = runST $ do
        mv <- VU.thaw v
        heapSortRange mv 0 (VU.length v - 1)
        VU.unsafeFreeze mv
   in VU.toList out === sort xs

propInsertionSort :: [Int] -> Property
propInsertionSort xs =
  let v = VU.fromList xs
      out = runST $ do
        mv <- VU.thaw v
        insertionSortRange mv 0 (VU.length v - 1)
        VU.unsafeFreeze mv
   in VU.toList out === sort xs

propMinMax :: [Int] -> Property
propMinMax xs
  | null xs = True === True
  | otherwise =
      let n = length xs
          v = VU.fromList xs
       in forAll (chooseInt (0, n - 1)) $ \lo ->
            forAll (chooseInt (lo, n - 1)) $ \hi ->
              let (mn, mx) = runST $ do
                    mv <- VU.thaw v
                    a <- minInRange mv lo hi
                    b <- maxInRange mv lo hi
                    pure (a, b)
                  slice = take (hi - lo + 1) (drop lo xs)
               in (mn, mx) === (minimum slice, maximum slice)

testAdversarial :: IO ()
testAdversarial = do
  let patterns :: [(String, [Int])]
      patterns =
        [ ("all-equal 200", replicate 200 7)
        , ("sorted 257", [1 .. 257])
        , ("reversed 257", [257, 256 .. 1])
        , ("organ-pipe 256", [1 .. 128] <> [128, 127 .. 1])
        , ("sawtooth 256", take 256 (cycle [1 .. 8]))
        , ("two-valued 200", replicate 100 0 <> replicate 100 1)
        ]
  mapM_
    ( \(label, xs) -> do
        let n = length xs
            mid = n `div` 2
            v = VU.fromList xs
            selected = runSelect v 0 (n - 1) mid VU.! mid
            expected = sort xs !! mid
        assertEqual label expected selected
    )
    patterns

testNaNTermination :: IO ()
testNaNTermination = do
  let nan = 0 / 0 :: Double
      v = VU.fromList (replicate 50 nan <> [1 .. 50])
      sel = runSelect v 0 (VU.length v - 1) 50
      sorted = runST $ do
        mv <- VU.thaw v
        sortInPlace mv 0 (VU.length v - 1)
        VU.unsafeFreeze mv
  assertBool "selectInPlace terminates with same length" (VU.length sel == VU.length v)
  assertBool "sortInPlace terminates with same length" (VU.length sorted == VU.length v)

testHasLeftChildBoundary :: IO ()
testHasLeftChildBoundary = do
  let halfMax = maxBound `div` 2 :: Int
  assertBool "negative root has no child" (not (hasLeftChild (-1) 10))
  assertBool "zero bound has no child" (not (hasLeftChild 0 0))
  assertBool "singleton heap has no child" (not (hasLeftChild 0 1))
  assertBool "two-element heap root has left child" (hasLeftChild 0 2)
  assertBool "two-element heap leaf has no child" (not (hasLeftChild 1 2))
  assertBool "halfMax - 1 has left child at maxBound" (hasLeftChild (halfMax - 1) maxBound)
  assertBool "halfMax has no left child at maxBound (would overflow 2*root+1)" (not (hasLeftChild halfMax maxBound))
  assertBool "halfMax + 1 has no left child at maxBound" (not (hasLeftChild (halfMax + 1) maxBound))
  assertBool "maxBound leaf has no left child" (not (hasLeftChild maxBound maxBound))
  forM_ [0 .. 32 :: Int] $ \bound ->
    forM_ [0 .. bound] $ \root ->
      assertEqual
        ("exact match bound=" <> show bound <> " root=" <> show root)
        (2 * root + 1 < bound)
        (hasLeftChild root bound)
