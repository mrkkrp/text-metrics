# Text Metrics

[![License BSD3](https://img.shields.io/badge/license-BSD3-brightgreen.svg)](https://opensource.org/licenses/BSD-3-Clause)
[![Hackage](https://img.shields.io/hackage/v/text-metrics.svg?style=flat)](https://hackage.haskell.org/package/text-metrics)
[![Stackage Nightly](https://www.stackage.org/package/text-metrics/badge/nightly)](https://www.stackage.org/nightly/package/text-metrics)
[![Stackage LTS](https://www.stackage.org/package/text-metrics/badge/lts)](https://www.stackage.org/lts/package/text-metrics)

The library provides efficient implementations of various string metric
algorithms. It works with strict `Text` values.

The current version of the package implements:

* [Levenshtein distance](https://en.wikipedia.org/wiki/Levenshtein_distance)
* [Normalized Levenshtein similarity](https://en.wikipedia.org/wiki/Levenshtein_distance)
* [Damerau-Levenshtein distance](https://en.wikipedia.org/wiki/Damerau%E2%80%93Levenshtein_distance)
  (optimal string alignment)
* [Normalized Damerau-Levenshtein similarity](https://en.wikipedia.org/wiki/Damerau%E2%80%93Levenshtein_distance)
* [Unrestricted Damerau-Levenshtein distance](https://en.wikipedia.org/wiki/Damerau%E2%80%93Levenshtein_distance)
* [Normalized unrestricted Damerau-Levenshtein similarity](https://en.wikipedia.org/wiki/Damerau%E2%80%93Levenshtein_distance)
* [Indel distance](https://en.wikipedia.org/wiki/Longest_common_subsequence)
  (insertions and deletions only)
* [Normalized indel similarity](https://en.wikipedia.org/wiki/Longest_common_subsequence)
* [Hamming distance](https://en.wikipedia.org/wiki/Hamming_distance)
* [Jaro similarity](https://en.wikipedia.org/wiki/Jaro%E2%80%93Winkler_distance)
* [Jaro-Winkler similarity](https://en.wikipedia.org/wiki/Jaro%E2%80%93Winkler_distance)
* [Overlap coefficient](https://en.wikipedia.org/wiki/Overlap_coefficient)
* [Jaccard similarity coefficient](https://en.wikipedia.org/wiki/Jaccard_index)
* [Sørensen-Dice coefficient](https://en.wikipedia.org/wiki/Dice-S%C3%B8rensen_coefficient)
* The overlap, Jaccard, and Sørensen-Dice coefficients of
  [q-grams](https://en.wikipedia.org/wiki/N-gram)

The Levenshtein variants also come with versions that take a cutoff and
stop as soon as the distance must exceed it.

## Comparison with the `edit-distance` package

There is the
[`edit-distance`](https://hackage.haskell.org/package/edit-distance) package
whose scope overlaps with the scope of this package. The differences are:

* `edit-distance` allows specifying costs for every operation when
  calculating Levenshtein distance (insertion, deletion, substitution, and
  transposition). This is rarely needed though in real-world applications,
  IMO.

* `edit-distance` only provides Levenshtein distance; `text-metrics` aims to
  provide implementations of most string metric algorithms.

* `edit-distance` works on `String`s, while `text-metrics` works on strict
  `Text` values.

## Implementation

Although we originally used C for speed, currently all functions are pure
Haskell tuned for performance. See [this blog
post](https://markkarpov.com/post/migrating-text-metrics.html) for more
info.

## Contribution

Issues, bugs, and questions may be reported in [the GitHub issue tracker for
this project](https://github.com/mrkkrp/text-metrics/issues).

Pull requests are also welcome.

## License

Copyright © 2016–present Mark Karpov

Distributed under the BSD 3-clause license.
