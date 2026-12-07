# Changelog for `randomized-median`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## 0.1.0.0

- Initial Hackage release of `Statistics.Median.Randomized`.
- Implement Mitzenmacher & Upfal Algorithm 3.1 over generic vectors
  (`Data.Vector.Generic.Vector`), supporting boxed, unboxed, storable, and
  primitive vectors with zero-copy single-pass scanning and `O(n^(3/4))`
  auxiliary space.
- Provide single-attempt (`randomizedMedian*`), automatic-retry Las Vegas
  (`lasVegasMedian*`), exact deterministic (`exactMedian*`), overflow-safe
  statistical mean (`*Mean*` for even-length inputs), `StatefulGen`/`IO`, and
  list convenience APIs.
- Handle small inputs (`n <= 30`) via exact fallback and duplicate-heavy
  distributions via boundary counting (`ltD`, `eqD`, strictly-interior `mid`,
  and `eqU`).
- Add comprehensive Tasty/HUnit/QuickCheck test suite, doc-sync checks, and
  Criterion benchmarks comparing against `vector-algorithms`.
