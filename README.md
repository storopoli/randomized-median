# randomized-median

[![](https://img.shields.io/hackage/v/randomized-median?color=blue)](https://hackage.haskell.org/package/randomized-median)
![](https://img.shields.io/badge/license-MIT-brightgreen)
[![](https://img.shields.io/badge/haddock-randomized--median-lightblue)](https://hackage-content.haskell.org/package/randomized-median/docs/Statistics-Median-Randomized.html)

A fast, pure Haskell implementation of the randomized linear-time median
algorithm (Algorithm 3.1) from Michael Mitzenmacher and Eli Upfal's textbook
[*Probability and Computing*][mitzenmacher-upfal].

For background and the probabilistic analysis via Chebyshev's inequality, see
the companion blog post:
[*Randomness in computation: sprinkle a little bit of randomness, and voilà!*][blogpost].

## Algorithm Overview

Given an immutable vector $S$ of $n$ elements from a totally ordered type:

1. Sample $r = \lceil n^{3/4} \rceil$ elements uniformly at random with
   replacement.
2. Select two sample order statistics bracketing the median:
   $d$ at rank $\lfloor \frac{1}{2} n^{3/4} - \sqrt{n} \rfloor$ and
   $u$ at rank $\lceil \frac{1}{2} n^{3/4} + \sqrt{n} \rceil$.
3. Scan $S$ once (read-only, without copying $S$) to count elements $< d$,
   $== d$, $== u$, and $> u$, collecting elements strictly in $(d, u)$ into a
   buffer capped at $4r$.
4. If the median falls outside $[d, u]$ or the middle buffer exceeds $4r$, fail
   (`Nothing`); otherwise resolve the exact median via in-place introselect.

The algorithm has **one-sided (Las Vegas) error**: it either returns the exact
median or `Nothing`, with single-attempt failure probability at most
$n^{-1/4}$. It runs in $O(n)$ time with $O(n^{3/4})$ auxiliary space and never
copies the input vector. The `lasVegasMedian*` family automatically retries on
failure so it always succeeds on non-empty vectors.

## Usage

<!-- example start -->
```haskell
import qualified Data.Vector.Unboxed as VU
import Statistics.Median.Randomized
import System.Random (mkStdGen)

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
```
<!-- example end -->

These examples are compiled and run by the test suite (`test/Example.hs`),
which also verifies that this README and the module Haddock header show them
verbatim.

## Documentation

Haddocks (API documentation, complexity guarantees, and edge-case semantics)
are hosted on [Hackage][hackage].

## Benchmarks

Measured with Criterion on GHC 9.10.3 (`x86_64-linux`) over shuffled unboxed
vectors (`Data.Vector.Unboxed.Vector`), comparing zero-copy `randomizedMedian`
(Algorithm 3.1, $O(n^{3/4})$ auxiliary space) against copying + in-place
introselect (`exactMedian`, $O(n)$ space) and copying + in-place introsort
(`sortMedian`, $O(n \log n)$ time, $O(n)$ space):

| Input | `randomizedMedian` | `lasVegasMedian` | `exactMedian` (introselect) | `sortMedian` (introsort) | Speedup vs. sort |
|---|---:|---:|---:|---:|---:|
| `Double`, $n = 10{,}001$ | 44.5 µs | 36.4 µs | 74.6 µs | 718.0 µs | 16.2x |
| `Double`, $n = 100{,}001$ | 477.6 µs | 507.9 µs | 1.03 ms | 9.23 ms | 19.3x |
| `Double`, $n = 1{,}000{,}001$ | 4.92 ms | 4.45 ms | 14.69 ms | 111.4 ms | 22.6x |
| `Double`, $n = 10{,}000{,}001$ | 37.80 ms | 36.46 ms | 139.9 ms | 1.31 s | 34.7x |
| `Int`, $n = 1{,}000{,}001$ | 3.79 ms | — | 11.07 ms | 82.38 ms | 21.7x |
| Boxed `Double`, $n = 1{,}000{,}001$ | 16.67 ms | — | 22.69 ms | 292.3 ms | 17.5x |
| `Double` (10 distinct), $n = 1{,}000{,}001$ | 2.69 ms | — | 8.80 ms | 26.81 ms | 10.0x |

Run the Criterion benchmark suite yourself with:

```console
$ cabal bench --enable-benchmarks
```

## Development

Requires [GHCup][ghcup] (GHC 9.10+ and Cabal 3.0+).

```console
$ cabal build all --enable-tests --enable-benchmarks
$ cabal test
$ cabal haddock
```

[mitzenmacher-upfal]: https://www.cambridge.org/core/books/probability-and-computing/58333339C4D0269E450A39A286F50469
[blogpost]: https://storopoli.com/posts/2025-04-07-randomness.html
[hackage]: https://hackage.haskell.org/package/randomized-median
[ghcup]: https://www.haskell.org/ghcup/
