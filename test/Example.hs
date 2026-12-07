{- | The usage examples of the README and of the "Statistics.Median.Randomized"
documentation, compiled and run by the test suite. Keep the three copies in
sync.
-}
module Example (testExample, vectorExample, evenMeanExample, ioExample) where

import Data.List (isPrefixOf)
-- example imports start
import qualified Data.Vector.Unboxed as VU
import Statistics.Median.Randomized
import System.Random (mkStdGen)
-- example imports end
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, assertFailure, testCase)

testExample :: TestTree
testExample =
  testGroup
    "documentation examples"
    [ testCase "vectorExample" (assertEqual "odd vector median" (Just 5001.0) vectorExample)
    , testCase "evenMeanExample" (assertEqual "even statistical median" (Just 5000.5) evenMeanExample)
    , testCase "ioExample" (ioExample >>= assertEqual "IO vector median" (Just 5001))
    , testCase "the README and module documentation show this code verbatim" docsInSync
    ]

trimBlankLines :: [String] -> [String]
trimBlankLines = dropWhile null . reverse . dropWhile null . reverse

extractBetween :: String -> String -> String -> [String] -> IO [String]
extractBetween label from to ls =
  case break (== from) ls of
    (_, []) -> assertFailure (label <> ": missing start marker " <> show from)
    (_, _ : afterStart) ->
      case break (== to) afterStart of
        (_, []) -> assertFailure (label <> ": missing end marker " <> show to)
        (inner, _) ->
          let trimmed = trimBlankLines inner
           in if null trimmed
                then assertFailure (label <> ": empty block between markers")
                else pure trimmed

{- | The imports and code between the markers in this file must appear verbatim
as the whole fenced block between the @example start@/@example end@ markers in
README.md, and as the bird-track block opening the @== Usage@ section of
"Statistics.Median.Randomized". The expected block is never empty, so a missing
or renamed marker on the documentation side also fails the equality checks.
-}
docsInSync :: Assertion
docsInSync = do
  source <- lines <$> readFile "test/Example.hs"
  readme <- lines <$> readFile "README.md"
  moduleDoc <- lines <$> readFile "lib/Statistics/Median/Randomized.hs"
  exampleImports <- extractBetween "test/Example.hs imports" "-- example imports start" "-- example imports end" source
  exampleBody <- extractBetween "test/Example.hs body" "-- example start" "-- example end" source
  readmeBlock <- extractBetween "README.md" "<!-- example start -->" "<!-- example end -->" readme
  let example = exampleImports <> [""] <> exampleBody
      bird l = if null l then ">" else "> " <> l
      usageBlock = takeWhile (">" `isPrefixOf`) (dropWhile null (drop 1 (dropWhile (/= "== Usage") moduleDoc)))
  assertEqual
    "README.md example block matches test/Example.hs verbatim"
    (["```haskell"] <> example <> ["```"])
    readmeBlock
  assertEqual
    "lib/Statistics/Median/Randomized.hs '== Usage' block matches test/Example.hs verbatim"
    (map bird example)
    usageBlock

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
