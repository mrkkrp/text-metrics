## Text Metrics 1.0.0

* Added `unrestrictedDamerauLevenshtein` and
  `unrestrictedDamerauLevenshteinNorm`, which, unlike `damerauLevenshtein`,
  let a substring be edited more than once and satisfy the triangle
  inequality. [PR 68](https://github.com/mrkkrp/text-metrics/pull/68).

* Added `indel`, the number of insertions and deletions that turn one
  string into another, and `indelNorm`, twice the length of the longest
  common subsequence over the sum of the lengths. [PR
  68](https://github.com/mrkkrp/text-metrics/pull/68).

* Added `sorensenDice`, the Sørensen-Dice coefficient. [PR
  68](https://github.com/mrkkrp/text-metrics/pull/68).

* Added `overlapGrams`, `jaccardGrams`, and `sorensenDiceGrams`, which
  compare the multisets of q-grams of their inputs rather than of
  characters, padded at both ends so that two different texts shorter
  than q do not compare as equal. [PR
  68](https://github.com/mrkkrp/text-metrics/pull/68).

* Added `levenshteinWithin`, `damerauLevenshteinWithin`,
  `unrestrictedDamerauLevenshteinWithin`, and `indelWithin`, which give the
  distance only if it is at most a cutoff. They compute only the cells
  within the cutoff of the diagonal of the table and, except for the
  unrestricted variant, stop as soon as the distance must exceed the
  cutoff. With a cutoff of 3, they retire up to 600 times fewer
  instructions than the distances in the benchmarks. [Issue
  2](https://github.com/mrkkrp/text-metrics/issues/2), [PR
  68](https://github.com/mrkkrp/text-metrics/pull/68).

* `jaro` and `jaroWinkler` now count transpositions as half the number of
  matching characters that are out of order, rounded down as in Winkler's
  `strcmp95`. They used to count every match that comes before an earlier
  match in the second input, which gives, for example, 11/18 rather than
  13/18 for “caa” and “aacaaa”. [PR
  67](https://github.com/mrkkrp/text-metrics/pull/67).

* `jaro` and `jaroWinkler` now take the match window from the longer input
  when the other one is a single character, so that `jaro "b" "abcd"` is
  3/4 rather than 0. [PR
  67](https://github.com/mrkkrp/text-metrics/pull/67).

* `jaro` and `jaroWinkler` now return 1 for two empty inputs, like the
  other similarities. [PR
  67](https://github.com/mrkkrp/text-metrics/pull/67).

* `levenshtein`, `damerauLevenshtein`, `hamming`, `jaro`, and their
  variants no longer read past the ends of their inputs, and
  `damerauLevenshtein` no longer reads before the start of its table.
  `damerauLevenshtein` and `damerauLevenshteinNorm` retire 18% and 53%
  fewer instructions in the benchmarks. [PR
  67](https://github.com/mrkkrp/text-metrics/pull/67).

* The documentation now calls `levenshteinNorm`, `damerauLevenshteinNorm`,
  `jaro`, and `jaroWinkler` similarities, says that `damerauLevenshtein` is
  the optimal string alignment distance, also known as the restricted
  Damerau-Levenshtein distance, and that `overlap` and `jaccard` treat their
  inputs as multisets of characters. [PR
  67](https://github.com/mrkkrp/text-metrics/pull/67).

## Text Metrics 0.3.3

* Slightly optimized the `levenshtein` and `levenshteinNorm` functions. [PR
  50](https://github.com/mrkkrp/text-metrics/pull/50).

## Text Metrics 0.3.2

* Works with `text-2.0`.

## Text Metrics 0.3.1

* Fixed a bug in the implementation of Jaro-Winkler distance when two
  strings share a long prefix. [PR
  21](https://github.com/mrkkrp/text-metrics/pull/21).

* Dropped support for GHC 8.6 and older.

## Text Metrics 0.3.0

* All functions are now implemented in pure Haskell.

* All functions return `Int` or `Ratio Int` instead of `Natural` and `Ratio
  Natural`.

* Added `overlap` (returns overlap coefficient) and `jaccard` (returns
  Jaccard similarity coefficient).

## Text Metrics 0.2.0

* Made the `levenshtein`, `levenshteinNorm`, `damerauLevenshtein`, and
  `demerauLevenshtein` more efficient.

* Added `jaro` and `jaroWinkler` functions.

## Text Metrics 0.1.0

* Initial release.
