{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.DeepSeq
import Data.Text (Text)
import Data.Text qualified as T
import Lynceus

import Data.Text.Metrics

main :: IO ()
main =
  defaultMain
    "bench/bench.record"
    [ metric "levenshtein" levenshtein,
      metric "levenshteinNorm" levenshteinNorm,
      metric "damerauLevenshtein" damerauLevenshtein,
      metric "damerauLevenshteinNorm" damerauLevenshteinNorm,
      metric
        "unrestrictedDamerauLevenshtein"
        unrestrictedDamerauLevenshtein,
      metric
        "unrestrictedDamerauLevenshteinNorm"
        unrestrictedDamerauLevenshteinNorm,
      metric "indel" indel,
      metric "indelNorm" indelNorm,
      metric "levenshteinWithin" (levenshteinWithin 3),
      metric "damerauLevenshteinWithin" (damerauLevenshteinWithin 3),
      metric
        "unrestrictedDamerauLevenshteinWithin"
        (unrestrictedDamerauLevenshteinWithin 3),
      metric "indelWithin" (indelWithin 3),
      metric "overlap" overlap,
      metric "jaccard" jaccard,
      metric "sorensenDice" sorensenDice,
      metric "overlapGrams" (overlapGrams 2),
      metric "jaccardGrams" (jaccardGrams 2),
      metric "sorensenDiceGrams" (sorensenDiceGrams 2),
      metric "hamming" hamming,
      metric "jaro" jaro,
      metric "jaroWinkler" jaroWinkler
    ]

-- | Measure a metric on every shape of inputs.
metric :: NFData a => String -> (Text -> Text -> a) -> Group
metric name f =
  group name $
    [bench shape (repeated 1000 inputs) | (shape, inputs) <- shapes]
      <> [bench shape (repeated 100 inputs) | (shape, inputs) <- longShapes]
  where
    repeated n = nf (fmap (uncurry f)) . replicate n

-- | Pairs of short inputs, by name.
shapes :: [(String, (Text, Text))]
shapes =
  [ ("empty", ("", "")),
    ("empty first", ("", "kitten")),
    ("empty second", ("kitten", "")),
    ("single character", ("a", "an")),
    ("equal", (pangram, pangram)),
    ("disjoint", (T.pack ['a' .. 'z'], T.pack ['A' .. 'Z'])),
    ("substitutions", (pangram, substituted)),
    ("transpositions", (pangram, transposed)),
    ( "insertions and deletions",
      (pangram, "a quick brown fox jumped over the very lazy dog")
    ),
    ( "Cyrillic",
      ( "съешь же ещё этих мягких французских булок",
        "съешь же ещё этих мягких фрацнузских булак"
      )
    ),
    ( "Japanese and emoji",
      ( "色は匂へど 散りぬるを 我が世誰ぞ 常ならむ 🦊🐶",
        "色は匂えど 散ぬりるを 我が世誰ぞ 常ならん 🐶🦊"
      )
    )
  ]

-- | Pairs of long inputs, by name.
longShapes :: [(String, (Text, Text))]
longShapes =
  [ ("word first", ("quick", long)),
    ("word second", (long, "quick")),
    ( "long",
      (long, T.unwords [substituted, transposed, substituted, transposed])
    ),
    ( "long disjoint",
      ( T.replicate 7 (T.pack ['a' .. 'z']),
        T.replicate 7 (T.pack ['A' .. 'Z'])
      )
    ),
    ( "large alphabet",
      (T.pack ['\x100' .. '\x17f'], T.pack ['\x140' .. '\x1bf'])
    )
  ]
  where
    long = T.unwords (replicate 4 pangram)

-- | A pangram that the other inputs edit.
pangram :: Text
pangram = "the quick brown fox jumps over the lazy dog"

-- | 'pangram' with substitutions.
substituted :: Text
substituted = "the quack brawn fix jumps ovar the lazy dug"

-- | 'pangram' with adjacent characters transposed.
transposed :: Text
transposed = "teh quikc borwn fox jmups oevr the lazy dgo"
