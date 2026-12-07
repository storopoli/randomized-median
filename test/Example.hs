{- | The usage examples of the README and of the "Statistics.Median.Randomized"
documentation, compiled and run by the test suite. Keep the three copies in
sync.
-}
module Example (testExample, vectorExample, evenMeanExample, ioExample) where

import Data.List (isInfixOf)
import qualified Data.Vector.Unboxed as VU
import Statistics.Median.Randomized
import System.Random (mkStdGen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, testCase)

testExample :: TestTree
testExample =
  testGroup
    "documentation examples"
    [ testCase "vectorExample" (assertEqual "odd vector median" (Just 5001.0) vectorExample)
    , testCase "evenMeanExample" (assertEqual "even statistical median" (Just 5000.5) evenMeanExample)
    , testCase "ioExample" (ioExample >>= assertEqual "IO vector median" (Just 5001))
    , testCase "the README and module documentation show this code verbatim" docsInSync
    ]

{- | The code between the markers below must appear verbatim in README.md and,
behind Haddock bird tracks, in the module header of
"Statistics.Median.Randomized".
-}
docsInSync :: Assertion
docsInSync = do
  source <- readFile "test/Example.hs"
  readme <- readFile "README.md"
  moduleDoc <- readFile "lib/Statistics/Median/Randomized.hs"
  let trim = dropWhile null . reverse . dropWhile null . reverse
      region from to = trim (takeWhile (/= to) (drop 1 (dropWhile (/= from) (lines source))))
      bird l = if null l then ">" else "> " <> l
      exampleBlock = region "-- example start" "-- example end"
  assertBool "README.md contains the example" (unlines exampleBlock `isInfixOf` readme)
  assertBool
    "lib/Statistics/Median/Randomized.hs contains the example"
    (unlines (map bird exampleBlock) `isInfixOf` moduleDoc)

-- example start

-- | Compute the median of an unboxed vector with a deterministic seed.
vectorExample :: Maybe Double
vectorExample =
  let xs = VU.fromList [1 .. 10001 :: Double]
   in lasVegasMedian (mkStdGen 42) xs

-- | Compute the exact statistical median (mean of two middle elements when even).
evenMeanExample :: Maybe Double
evenMeanExample =
  let xs = VU.fromList [1 .. 10000 :: Double]
   in lasVegasMedianMean (mkStdGen 42) xs

-- | Compute the Las Vegas median in IO using the global RNG.
ioExample :: IO (Maybe Int)
ioExample = do
  let xs = VU.fromList [1 .. 10001 :: Int]
  lasVegasMedianIO xs

-- example end
