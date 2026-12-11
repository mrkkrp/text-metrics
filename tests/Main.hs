{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Main (main) where

import Data.Array
import Data.List (inits, tails, (\\))
import Data.Ratio
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec
import Test.QuickCheck

import Data.Text.Metrics

-- | Text of mostly a small alphabet with characters of every width in
-- UTF-8, in an array of its own or sliced from a larger one.
instance Arbitrary Text where
  arbitrary = do
    s <- text
    oneof
      [ pure (T.copy s),
        do
          prefix <- text
          suffix <- text
          let whole = prefix <> s <> suffix
          pure (T.take (T.length s) (T.drop (T.length prefix) whole))
      ]
    where
      text = T.pack <$> listOf character
      character = frequency [(5, elements "abcё€😀"), (1, arbitrary)]
  shrink = fmap T.pack . shrink . T.unpack

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "levenshtein" $ do
    testDefinition levenshtein (editDistance False)
    testOperations levenshtein [deletions, insertions, substitutions]
    testSwap levenshtein
    testTriangle levenshtein
    context "with concrete examples" $ do
      testPair levenshtein "kitten" "sitting" 3
      testPair levenshtein "cake" "drake" 2
      testPair levenshtein "saturday" "sunday" 3
      testPair levenshtein "red" "wax" 3
      testPair levenshtein "a😀c" "abc" 1
      testPair levenshtein "lucky" "lucky" 0
      testPair levenshtein "" "" 0
  describe "levenshteinNorm" $ do
    testDefinition levenshteinNorm (normalized (editDistance False))
    testSwap levenshteinNorm
    testPair levenshteinNorm "kitten" "sitting" (4 % 7)
    testPair levenshteinNorm "cake" "drake" (3 % 5)
    testPair levenshteinNorm "saturday" "sunday" (5 % 8)
    testPair levenshteinNorm "red" "wax" (0 % 1)
    testPair levenshteinNorm "a😀c" "abc" (2 % 3)
    testPair levenshteinNorm "lucky" "lucky" (1 % 1)
    testPair levenshteinNorm "" "" (1 % 1)
  describe "damerauLevenshtein" $ do
    testDefinition damerauLevenshtein (editDistance True)
    testSwap damerauLevenshtein
    testPair damerauLevenshtein "veryvery long" "very long" 4
    testPair damerauLevenshtein "thing" "think" 1
    testPair damerauLevenshtein "nose" "ones" 2
    testPair damerauLevenshtein "thing" "sign" 3
    testPair damerauLevenshtein "ca" "abc" 3
    testPair damerauLevenshtein "red" "wax" 3
    testPair damerauLevenshtein "a😀c" "abc" 1
    testPair damerauLevenshtein "lucky" "lucky" 0
    testPair damerauLevenshtein "" "" 0
  describe "damerauLevenshteinNorm" $ do
    testDefinition damerauLevenshteinNorm (normalized (editDistance True))
    testSwap damerauLevenshteinNorm
    testPair damerauLevenshteinNorm "veryvery long" "very long" (9 % 13)
    testPair damerauLevenshteinNorm "thing" "think" (4 % 5)
    testPair damerauLevenshteinNorm "nose" "ones" (1 % 2)
    testPair damerauLevenshteinNorm "thing" "sign" (2 % 5)
    testPair damerauLevenshteinNorm "ca" "abc" (0 % 1)
    testPair damerauLevenshteinNorm "red" "wax" (0 % 1)
    testPair damerauLevenshteinNorm "a😀c" "abc" (2 % 3)
    testPair damerauLevenshteinNorm "lucky" "lucky" (1 % 1)
    testPair damerauLevenshteinNorm "" "" (1 % 1)
  describe "unrestrictedDamerauLevenshtein" $ do
    testDefinition unrestrictedDamerauLevenshtein unrestrictedDistance
    testOperations
      unrestrictedDamerauLevenshtein
      [deletions, insertions, substitutions, transpositions]
    testSwap unrestrictedDamerauLevenshtein
    testTriangle unrestrictedDamerauLevenshtein
    testPair unrestrictedDamerauLevenshtein "veryvery long" "very long" 4
    testPair unrestrictedDamerauLevenshtein "thing" "think" 1
    testPair unrestrictedDamerauLevenshtein "nose" "ones" 2
    testPair unrestrictedDamerauLevenshtein "thing" "sign" 3
    testPair unrestrictedDamerauLevenshtein "ca" "abc" 2
    testPair unrestrictedDamerauLevenshtein "red" "wax" 3
    testPair unrestrictedDamerauLevenshtein "a😀c" "abc" 1
    testPair unrestrictedDamerauLevenshtein "lucky" "lucky" 0
    testPair unrestrictedDamerauLevenshtein "" "" 0
  describe "unrestrictedDamerauLevenshteinNorm" $ do
    testDefinition
      unrestrictedDamerauLevenshteinNorm
      (normalized unrestrictedDistance)
    testSwap unrestrictedDamerauLevenshteinNorm
    testPair unrestrictedDamerauLevenshteinNorm "ca" "abc" (1 % 3)
    testPair unrestrictedDamerauLevenshteinNorm "nose" "ones" (1 % 2)
    testPair unrestrictedDamerauLevenshteinNorm "red" "wax" (0 % 1)
    testPair unrestrictedDamerauLevenshteinNorm "lucky" "lucky" (1 % 1)
    testPair unrestrictedDamerauLevenshteinNorm "" "" (1 % 1)
  describe "indel" $ do
    testDefinition indel indelDefinition
    testOperations indel [deletions, insertions]
    testSwap indel
    testTriangle indel
    testPair indel "kitten" "sitting" 5
    testPair indel "night" "nacht" 4
    testPair indel "red" "wax" 6
    testPair indel "a😀c" "abc" 2
    testPair indel "lucky" "lucky" 0
    testPair indel "" "lucky" 5
    testPair indel "" "" 0
  describe "indelNorm" $ do
    testDefinition indelNorm indelNormDefinition
    testSwap indelNorm
    testPair indelNorm "kitten" "sitting" (8 % 13)
    testPair indelNorm "night" "nacht" (3 % 5)
    testPair indelNorm "red" "wax" (0 % 1)
    testPair indelNorm "a😀c" "abc" (2 % 3)
    testPair indelNorm "lucky" "lucky" (1 % 1)
    testPair indelNorm "" "lucky" (0 % 1)
    testPair indelNorm "" "" (1 % 1)
  describe "levenshteinWithin" $ do
    testWithin levenshteinWithin (editDistance False)
    testPair (levenshteinWithin 3) "kitten" "sitting" (Just 3)
    testPair (levenshteinWithin 2) "kitten" "sitting" Nothing
    testPair (levenshteinWithin 0) "" "" (Just 0)
  describe "damerauLevenshteinWithin" $ do
    testWithin damerauLevenshteinWithin (editDistance True)
    testPair (damerauLevenshteinWithin 1) "thing" "think" (Just 1)
    testPair (damerauLevenshteinWithin 2) "ca" "abc" Nothing
    testPair (damerauLevenshteinWithin 0) "" "" (Just 0)
  describe "unrestrictedDamerauLevenshteinWithin" $ do
    testWithin unrestrictedDamerauLevenshteinWithin unrestrictedDistance
    testPair (unrestrictedDamerauLevenshteinWithin 2) "ca" "abc" (Just 2)
    testPair (unrestrictedDamerauLevenshteinWithin 1) "ca" "abc" Nothing
    testPair (unrestrictedDamerauLevenshteinWithin 0) "" "" (Just 0)
  describe "indelWithin" $ do
    testWithin indelWithin indelDefinition
    testPair (indelWithin 5) "kitten" "sitting" (Just 5)
    testPair (indelWithin 4) "kitten" "sitting" Nothing
    testPair (indelWithin 0) "" "" (Just 0)
  describe "overlapGrams" $ do
    testGrams overlapGrams overlapDefinition overlap
    testSwap (overlapGrams 2)
    testPair (overlapGrams 2) "night" "nacht" (1 % 2)
    testPair (overlapGrams 2) "listen" "silent" (1 % 7)
    testPair (overlapGrams 2) "a" "b" (0 % 1)
    testPair (overlapGrams 3) "a😀c" "a😀c" (1 % 1)
    testPair (overlapGrams 2) "" "lucky" (1 % 1)
    testPair (overlapGrams 2) "" "" (1 % 1)
  describe "jaccardGrams" $ do
    testGrams jaccardGrams jaccardDefinition jaccard
    testSwap (jaccardGrams 2)
    testPair (jaccardGrams 2) "night" "nacht" (1 % 3)
    testPair (jaccardGrams 2) "listen" "silent" (1 % 13)
    testPair (jaccardGrams 2) "a" "b" (0 % 1)
    testPair (jaccardGrams 3) "a😀c" "a😀c" (1 % 1)
    testPair (jaccardGrams 2) "" "lucky" (0 % 1)
    testPair (jaccardGrams 2) "" "" (1 % 1)
  describe "sorensenDiceGrams" $ do
    testGrams sorensenDiceGrams sorensenDiceDefinition sorensenDice
    testSwap (sorensenDiceGrams 2)
    testPair (sorensenDiceGrams 2) "night" "nacht" (1 % 2)
    testPair (sorensenDiceGrams 2) "listen" "silent" (1 % 7)
    testPair (sorensenDiceGrams 2) "a" "b" (0 % 1)
    testPair (sorensenDiceGrams 3) "a😀c" "a😀c" (1 % 1)
    testPair (sorensenDiceGrams 2) "" "lucky" (0 % 1)
    testPair (sorensenDiceGrams 2) "" "" (1 % 1)
  describe "hamming" $ do
    testDefinition hamming hammingDefinition
    testSwap hamming
    testPair hamming "karolin" "kathrin" (Just 3)
    testPair hamming "karolin" "kerstin" (Just 3)
    testPair hamming "1011101" "1001001" (Just 2)
    testPair hamming "2173896" "2233796" (Just 3)
    testPair hamming "toned" "roses" (Just 3)
    testPair hamming "red" "wax" (Just 3)
    testPair hamming "a😀c" "abc" (Just 1)
    testPair hamming "lucky" "lucky" (Just 0)
    testPair hamming "" "" (Just 0)
    testPair hamming "small" "big" Nothing
  describe "jaro" $ do
    testDefinition jaro jaroDefinition
    testPair jaro "aa" "a" (5 % 6)
    testPair jaro "a" "aa" (5 % 6)
    testPair jaro "martha" "marhta" (17 % 18)
    testPair jaro "marhta" "martha" (17 % 18)
    testPair jaro "dwayne" "duane" (37 % 45)
    testPair jaro "duane" "dwayne" (37 % 45)
    testPair jaro "dixon" "dicksonx" (23 % 30)
    testPair jaro "dicksonx" "dixon" (23 % 30)
    testPair jaro "jones" "johnson" (83 % 105)
    testPair jaro "johnson" "jones" (83 % 105)
    testPair jaro "brain" "brian" (14 % 15)
    testPair jaro "brian" "brain" (14 % 15)
    testPair jaro "five" "ten" (0 % 1)
    testPair jaro "ten" "five" (0 % 1)
    testPair jaro "lucky" "lucky" (1 % 1)
    testPair jaro "a😀c" "abc" (7 % 9)
    testPair jaro "b" "abcd" (3 % 4)
    testPair jaro "caa" "aacaaa" (13 % 18)
    testPair jaro "xyzpqr" "yzxpqr" (17 % 18)
    testPair jaro "" "" (1 % 1)
    testPair jaro "" "a" (0 % 1)
  describe "jaroWinkler" $ do
    testDefinition jaroWinkler jaroWinklerDefinition
    testPair jaroWinkler "aa" "a" (17 % 20)
    testPair jaroWinkler "a" "aa" (17 % 20)
    testPair jaroWinkler "martha" "marhta" (173 % 180)
    testPair jaroWinkler "marhta" "martha" (173 % 180)
    testPair jaroWinkler "dwayne" "duane" (21 % 25)
    testPair jaroWinkler "duane" "dwayne" (21 % 25)
    testPair jaroWinkler "dixon" "dicksonx" (61 % 75)
    testPair jaroWinkler "dicksonx" "dixon" (61 % 75)
    testPair jaroWinkler "jones" "johnson" (437 % 525)
    testPair jaroWinkler "johnson" "jones" (437 % 525)
    testPair jaroWinkler "brain" "brian" (71 % 75)
    testPair jaroWinkler "brian" "brain" (71 % 75)
    testPair jaroWinkler "five" "ten" (0 % 1)
    testPair jaroWinkler "ten" "five" (0 % 1)
    testPair jaroWinkler "lucky" "lucky" (1 % 1)
    testPair jaroWinkler "a😀c" "abc" (4 % 5)
    testPair jaroWinkler "b" "abcd" (3 % 4)
    testPair jaroWinkler "caa" "aacaaa" (13 % 18)
    testPair jaroWinkler "xyzpqr" "yzxpqr" (17 % 18)
    testPair jaroWinkler "" "" (1 % 1)
    testPair jaroWinkler "" "a" (0 % 1)
    testPair jaroWinkler "aaaaaaaaaab" "aaaaaaaaaa" (54 % 55)
    testPair
      jaroWinkler
      "aaaaaaaaaaaaaaaaaaaab"
      "aaaaaaaaaaaaaaaaaaaa"
      (104 % 105)
  describe "overlap" $ do
    testDefinition overlap overlapDefinition
    testSwap overlap
    testPair overlap "fly" "butterfly" (1 % 1)
    testPair overlap "night" "nacht" (3 % 5)
    testPair overlap "context" "contact" (5 % 7)
    testPair overlap "red" "wax" (0 % 1)
    testPair overlap "a😀c" "abc" (2 % 3)
    testPair overlap "lucky" "lucky" (1 % 1)
    testPair overlap "" "lucky" (1 % 1)
    testPair overlap "" "" (1 % 1)
  describe "jaccard" $ do
    testDefinition jaccard jaccardDefinition
    testSwap jaccard
    testPair jaccard "xxx" "xyx" (1 % 2)
    testPair jaccard "night" "nacht" (3 % 7)
    testPair jaccard "context" "contact" (5 % 9)
    testPair jaccard "a😀c" "abc" (1 % 2)
    testPair jaccard "lucky" "lucky" (1 % 1)
    testPair jaccard "" "lucky" (0 % 1)
    testPair jaccard "" "" (1 % 1)
  describe "sorensenDice" $ do
    testDefinition sorensenDice sorensenDiceDefinition
    testSwap sorensenDice
    it "is 2J / (1 + J) where J is jaccard" $
      property $ \a b ->
        let j = jaccard a b
         in sorensenDice a b === 2 * j / (1 + j)
    testPair sorensenDice "xxx" "xyx" (2 % 3)
    testPair sorensenDice "night" "nacht" (3 % 5)
    testPair sorensenDice "context" "contact" (5 % 7)
    testPair sorensenDice "a😀c" "abc" (2 % 3)
    testPair sorensenDice "lucky" "lucky" (1 % 1)
    testPair sorensenDice "" "lucky" (0 % 1)
    testPair sorensenDice "" "" (1 % 1)

-- | Test that given function agrees with its definition on 'String's.
testDefinition ::
  (Eq a, Show a) =>
  -- | Function to test
  (Text -> Text -> a) ->
  -- | Its definition
  (String -> String -> a) ->
  SpecWith ()
testDefinition f g =
  it "agrees with the definition" $
    property $ \a b ->
      f a b === g (T.unpack a) (T.unpack b)

-- | Test that a distance is the least number of the given operations that
-- turn one input into the other, on short inputs of a small alphabet.
testOperations ::
  -- | Distance to test
  (Text -> Text -> Int) ->
  -- | Operations that it counts
  [String -> [String]] ->
  SpecWith ()
testOperations f operations =
  it "is the least number of operations" $
    forAll short $ \a ->
      forAll short $ \b ->
        f (T.pack a) (T.pack b) === steps a b
  where
    short = resize 4 (listOf (elements alphabet))
    steps a b = go 0 [a] (Set.singleton a)
      where
        go n frontier seen
          | b `elem` frontier = n
          | otherwise =
              let next =
                    Set.fromList (concatMap expand frontier)
                      `Set.difference` seen
               in go (n + 1) (Set.toList next) (seen <> next)
    expand x = concatMap ($ x) operations

-- | Test that a coefficient of q-grams agrees with the coefficient of the
-- multisets of q-grams, and with the given coefficient of characters for
-- @q = 1@.
testGrams ::
  -- | Function to test
  (Int -> Text -> Text -> Ratio Int) ->
  -- | Coefficient of multisets
  ([[Maybe Char]] -> [[Maybe Char]] -> Ratio Int) ->
  -- | Coefficient of characters
  (Text -> Text -> Ratio Int) ->
  SpecWith ()
testGrams f g h = do
  it "agrees with the definition" $
    forAll (choose (-1, 5)) $ \q ->
      property $ \a b ->
        f q a b === g (grams q (T.unpack a)) (grams q (T.unpack b))
  it "agrees with the coefficient of characters for q = 1" $
    property $ \a b ->
      f 1 a b === h a b

-- | Test that a distance with a cutoff agrees with the definition of the
-- distance where it is within the cutoff and gives 'Nothing' elsewhere.
testWithin ::
  -- | Function to test
  (Int -> Text -> Text -> Maybe Int) ->
  -- | Definition of the distance
  (String -> String -> Int) ->
  SpecWith ()
testWithin f g = do
  it "agrees with the definition within the cutoff" $
    forAll (choose (-1, 12)) $ \k ->
      property $ \a b ->
        let d = distance a b
         in f k a b === if d <= k then Just d else Nothing
  it "gives the distance for the distance as the cutoff, and not for less" $
    property $ \a b ->
      let d = distance a b
       in f d a b === Just d .&&. f (d - 1) a b === Nothing
  it "gives the distance for any cutoff as large as maxBound" $
    property $ \a b ->
      f maxBound a b === Just (distance a b)
  where
    distance a b = g (T.unpack a) (T.unpack b)

-- | Test that a distance satisfies the triangle inequality.
testTriangle :: (Text -> Text -> Int) -> SpecWith ()
testTriangle f =
  it "satisfies the triangle inequality" $
    property $ \a b c ->
      f a c <= f a b + f b c

-- | Test that given function returns the same results when order of
-- arguments is swapped.
testSwap :: (Eq a, Show a) => (Text -> Text -> a) -> SpecWith ()
testSwap f = context "if we swap the arguments" $
  it "produces the same result" $
    property $ \a b ->
      f a b === f b a

-- | Create spec for given metric function applying it to two 'Text' values
-- and comparing the result with expected one.
testPair ::
  (Eq a, Show a) =>
  -- | Function to test
  (Text -> Text -> a) ->
  -- | First input
  Text ->
  -- | Second input
  Text ->
  -- | Expected result
  a ->
  SpecWith ()
testPair f a b r =
  it ("‘" ++ T.unpack a ++ "’ and ‘" ++ T.unpack b ++ "’") $
    f a b `shouldBe` r

-- | The Levenshtein distance, or, when the flag is set, the optimal string
-- alignment distance, by the recurrence that defines it.
editDistance :: Bool -> String -> String -> Int
editDistance withTranspositions a b = d ! (m, n)
  where
    m = length a
    n = length b
    x = listArray (1, m) a
    y = listArray (1, n) b
    d = listArray ((0, 0), (m, n)) [dist i j | i <- [0 .. m], j <- [0 .. n]]
    dist i 0 = i
    dist 0 j = j
    dist i j =
      minimum $
        [ d ! (i - 1, j) + 1,
          d ! (i, j - 1) + 1,
          d ! (i - 1, j - 1) + fromEnum (x ! i /= y ! j)
        ]
          <> [ d ! (i - 2, j - 2) + 1
             | withTranspositions,
               i > 1,
               j > 1,
               x ! i == y ! (j - 1),
               x ! (i - 1) == y ! j
             ]

-- | The unrestricted Damerau-Levenshtein distance by the recurrence of
-- Lowrance and Wagner.
unrestrictedDistance :: String -> String -> Int
unrestrictedDistance a b = d ! (m, n)
  where
    m = length a
    n = length b
    x = listArray (1, m) a
    y = listArray (1, n) b
    d = listArray ((0, 0), (m, n)) [dist i j | i <- [0 .. m], j <- [0 .. n]]
    dist i 0 = i
    dist 0 j = j
    dist i j =
      minimum $
        [ d ! (i - 1, j) + 1,
          d ! (i, j - 1) + 1,
          d ! (i - 1, j - 1) + fromEnum (x ! i /= y ! j)
        ]
          <> [ d ! (k - 1, l - 1) + (i - k - 1) + 1 + (j - l - 1)
             | k <- take 1 [k | k <- [i - 1, i - 2 .. 1], x ! k == y ! j],
               l <- take 1 [l | l <- [j - 1, j - 2 .. 1], y ! l == x ! i]
             ]

-- | The indel distance by the length of the longest common subsequence.
indelDefinition :: String -> String -> Int
indelDefinition a b = m + n - 2 * l ! (m, n)
  where
    m = length a
    n = length b
    x = listArray (1, m) a
    y = listArray (1, n) b
    l = listArray ((0, 0), (m, n)) [lcs i j | i <- [0 .. m], j <- [0 .. n]]
    lcs 0 _ = 0
    lcs _ 0 = 0
    lcs i j
      | x ! i == y ! j = l ! (i - 1, j - 1) + 1
      | otherwise = max (l ! (i - 1, j)) (l ! (i, j - 1))

-- | Normalize the indel distance by the sum of the lengths of the inputs.
indelNormDefinition :: String -> String -> Ratio Int
indelNormDefinition a b
  | s == 0 = 1
  | otherwise = 1 - indelDefinition a b % s
  where
    s = length a + length b

-- | The alphabet of the short inputs of 'testOperations'.
alphabet :: String
alphabet = "abc"

-- | Every way to split a string in two.
splits :: String -> [(String, String)]
splits s = zip (inits s) (tails s)

-- | The strings that deleting a character makes.
deletions :: String -> [String]
deletions s = [l <> r | (l, _ : r) <- splits s]

-- | The strings that inserting a character of 'alphabet' makes.
insertions :: String -> [String]
insertions s = [l <> (c : r) | (l, r) <- splits s, c <- alphabet]

-- | The strings that substituting a character of 'alphabet' makes.
substitutions :: String -> [String]
substitutions s = [l <> (c : r) | (l, _ : r) <- splits s, c <- alphabet]

-- | The strings that transposing two adjacent characters makes.
transpositions :: String -> [String]
transpositions s = [l <> (y : x : r) | (l, x : y : r) <- splits s]

-- | Normalize a distance by the length of the longer input.
normalized :: (String -> String -> Int) -> String -> String -> Ratio Int
normalized f a b
  | l == 0 = 1
  | otherwise = 1 - f a b % l
  where
    l = max (length a) (length b)

-- | The Hamming distance by its definition.
hammingDefinition :: String -> String -> Maybe Int
hammingDefinition a b
  | length a == length b = Just (length (filter id (zipWith (/=) a b)))
  | otherwise = Nothing

-- | The size of the multiset intersection of the elements of the inputs.
common :: Eq a => [a] -> [a] -> Int
common a b = length (a \\ (a \\ b))

-- | The overlap coefficient of multisets.
overlapDefinition :: Eq a => [a] -> [a] -> Ratio Int
overlapDefinition a b
  | d == 0 = 1
  | otherwise = common a b % d
  where
    d = min (length a) (length b)

-- | The Jaccard similarity coefficient of multisets.
jaccardDefinition :: Eq a => [a] -> [a] -> Ratio Int
jaccardDefinition a b
  | d == 0 = 1
  | otherwise = common a b % d
  where
    d = length a + length b - common a b

-- | The Sørensen-Dice coefficient of multisets.
sorensenDiceDefinition :: Eq a => [a] -> [a] -> Ratio Int
sorensenDiceDefinition a b
  | d == 0 = 1
  | otherwise = 2 * common a b % d
  where
    d = length a + length b

-- | The q-grams of a string, with 'Nothing' for the markers that pad it.
grams :: Int -> String -> [[Maybe Char]]
grams q s
  | null s = []
  | otherwise = [take q' (drop i padded) | i <- [0 .. length padded - q']]
  where
    q' = max 1 q
    padded = pad <> fmap Just s <> pad
    pad = replicate (q' - 1) Nothing

-- | The Jaro similarity by its definition.
jaroDefinition :: String -> String -> Ratio Int
jaroDefinition a b
  | null a && null b = 1
  | m == 0 = 0
  | otherwise = (m % length a + m % length b + (m - t `quot` 2) % m) / 3
  where
    window = max 0 (max (length a) (length b) `quot` 2 - 1)
    matches = match [] (zip [0 ..] a)
    match _ [] = []
    match used ((i, c) : rest) =
      case [ j
           | (j, c') <- zip [0 ..] b,
             c == c',
             abs (i - j) <= window,
             j `notElem` used
           ] of
        [] -> match used rest
        j : _ -> (c, j) : match (j : used) rest
    m = length matches
    t =
      length . filter id $
        zipWith
          (/=)
          (fst <$> matches)
          [c | (j, c) <- zip [0 :: Int ..] b, j `elem` (snd <$> matches)]

-- | The Jaro-Winkler similarity by its definition.
jaroWinklerDefinition :: String -> String -> Ratio Int
jaroWinklerDefinition a b = j + l % 10 * (1 - j)
  where
    j = jaroDefinition a b
    l = min 4 (length (takeWhile id (zipWith (==) a b)))
