{-# LANGUAGE BangPatterns #-}

-- |
-- Module      :  Data.Text.Metrics
-- Copyright   :  © 2016–present Mark Karpov
-- License     :  BSD 3 clause
--
-- Maintainer  :  Mark Karpov <markkarpov92@gmail.com>
-- Stability   :  experimental
-- Portability :  portable
--
-- The module provides efficient implementations of various string metric
-- algorithms. It works with strict 'Text' values.
--
-- __Note__: before version /0.3.0/ the package used C implementations of
-- the algorithms under the hood. Beginning from version /0.3.0/, the
-- implementations are written in Haskell while staying almost as fast, see:
--
-- <https://markkarpov.com/post/migrating-text-metrics.html>
module Data.Text.Metrics
  ( -- * Levenshtein variants
    levenshtein,
    levenshteinNorm,
    damerauLevenshtein,
    damerauLevenshteinNorm,
    unrestrictedDamerauLevenshtein,
    unrestrictedDamerauLevenshteinNorm,
    indel,
    indelNorm,

    -- * Levenshtein variants with a cutoff
    levenshteinWithin,
    damerauLevenshteinWithin,
    unrestrictedDamerauLevenshteinWithin,
    indelWithin,

    -- * Treating inputs like sets
    overlap,
    jaccard,
    sorensenDice,

    -- * Treating q-grams of inputs like sets
    -- $qgrams
    overlapGrams,
    jaccardGrams,
    sorensenDiceGrams,

    -- * Other
    hamming,
    jaro,
    jaroWinkler,
  )
where

import Control.Monad
import Control.Monad.ST
import Data.Char (ord)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Primitive qualified as P
import Data.Ratio
import Data.Text
import Data.Text qualified as T
import Data.Text.Internal qualified as T
import Data.Text.Unsafe qualified as TU
import Data.Vector.Unboxed.Mutable qualified as VUM
import GHC.Exts (inline)

----------------------------------------------------------------------------
-- Levenshtein variants

-- | Return the Levenshtein distance between two 'Text' values. The
-- Levenshtein distance between two strings is the minimal number of
-- operations necessary to transform one string into another. For the
-- Levenshtein distance allowed operations are: deletion, insertion, and
-- substitution.
--
-- See also: <https://en.wikipedia.org/wiki/Levenshtein_distance>.
--
-- __Heads up__, before version /0.3.0/ this function returned
-- 'Numeric.Natural'.
levenshtein :: Text -> Text -> Int
levenshtein a b = fst (levenshtein_ a b)

-- | Return the normalized Levenshtein similarity between two 'Text' values,
-- 1 less 'levenshtein' over the length of the longer one. 0 signifies no
-- similarity between the strings, while 1 means exact match.
--
-- See also: <https://en.wikipedia.org/wiki/Levenshtein_distance>.
--
-- __Heads up__, before version /0.3.0/ this function returned @'Ratio'
-- 'Numeric.Natural'@.
levenshteinNorm :: Text -> Text -> Ratio Int
levenshteinNorm = norm levenshtein_

-- | An internal helper, returns the Levenshtein distance as the first
-- element of the tuple and max length of the two inputs as the second
-- element of the tuple.
levenshtein_ :: Text -> Text -> (Int, Int)
levenshtein_ a b
  | T.null a = (lenb, lenm)
  | T.null b = (lena, lenm)
  | otherwise = runST $ do
      let v_len = lenb + 1
      v <- P.newPrimArray (v_len * 2)
      let gov !i =
            when (i < v_len) $ do
              P.writePrimArray v i i
              gov (i + 1)
          goi !i !na !v0 !v1 =
            when (i < lena) $ do
              let !(TU.Iter ai da) = TU.iter a na
                  goj !j !nb =
                    when (j < lenb) $ do
                      let !(TU.Iter bj db) = TU.iter b nb
                      if ai == bj
                        then do
                          z <- P.readPrimArray v (v0 + j)
                          P.writePrimArray v (v1 + j + 1) z
                          goj (j + 1) (nb + db)
                        else do
                          x <- P.readPrimArray v (v1 + j)
                          y <- P.readPrimArray v (v0 + j + 1)
                          z <- P.readPrimArray v (v0 + j)
                          P.writePrimArray
                            v
                            (v1 + j + 1)
                            (1 + (min x (min y z)))
                          goj (j + 1) (nb + db)
              P.writePrimArray v v1 (i + 1)
              goj 0 0
              goi (i + 1) (na + da) v1 v0
      gov 0
      goi 0 0 0 v_len
      ld <- P.readPrimArray v (lenb + if even lena then 0 else v_len)
      return (ld, lenm)
  where
    lena = T.length a
    lenb = T.length b
    lenm = max lena lenb
{-# INLINE levenshtein_ #-}

-- | Return the Damerau-Levenshtein distance between two 'Text' values. The
-- function works like 'levenshtein', but the collection of allowed
-- operations also includes transposition of two /adjacent/ characters.
--
-- This is the optimal string alignment distance, also known as the
-- restricted Damerau-Levenshtein distance: no substring is edited more than
-- once, so the distance between “ca” and “abc” is 3 rather than 2.
--
-- See also: <https://en.wikipedia.org/wiki/Damerau%E2%80%93Levenshtein_distance>.
--
-- __Heads up__, before version /0.3.0/ this function returned
-- 'Numeric.Natural'.
damerauLevenshtein :: Text -> Text -> Int
damerauLevenshtein a b = fst (damerauLevenshtein_ a b)

-- | Return the normalized Damerau-Levenshtein similarity between two 'Text'
-- values, 1 less 'damerauLevenshtein' over the length of the longer one. 0
-- signifies no similarity between the strings, while 1 means exact match.
--
-- See also: <https://en.wikipedia.org/wiki/Damerau%E2%80%93Levenshtein_distance>.
--
-- __Heads up__, before version /0.3.0/ this function returned @'Ratio'
-- 'Numeric.Natural'@.
damerauLevenshteinNorm :: Text -> Text -> Ratio Int
damerauLevenshteinNorm = norm damerauLevenshtein_

-- | An internal helper, returns the Damerau-Levenshtein distance as the
-- first element of the tuple and max length of the two inputs as the second
-- element of the tuple.
damerauLevenshtein_ :: Text -> Text -> (Int, Int)
damerauLevenshtein_ a b
  | T.null a = (lenb, lenm)
  | T.null b = (lena, lenm)
  | otherwise = runST $ do
      let v_len = lenb + 1
      v <- VUM.unsafeNew (v_len * 3)
      let gov !i =
            when (i < v_len) $ do
              VUM.unsafeWrite v i i
              gov (i + 1)
          goi !i !na !ai_1 !v0 !v1 !v2 =
            when (i < lena) $ do
              let !(TU.Iter ai da) = TU.iter a na
                  goj !j !nb !bj_1 =
                    when (j < lenb) $ do
                      let !(TU.Iter bj db) = TU.iter b nb
                          cost = if ai == bj then 0 else 1
                      x <- (+ 1) <$> VUM.unsafeRead v (v1 + j)
                      y <- (+ 1) <$> VUM.unsafeRead v (v0 + j + 1)
                      z <- (+ cost) <$> VUM.unsafeRead v (v0 + j)
                      let g = min x (min y z)
                      r <-
                        if ai == bj_1 && ai_1 == bj && i > 0 && j > 0
                          then do
                            val <- VUM.unsafeRead v (v2 + j - 1)
                            return (min g (val + cost))
                          else return g
                      VUM.unsafeWrite v (v1 + j + 1) r
                      goj (j + 1) (nb + db) bj
              VUM.unsafeWrite v v1 (i + 1)
              goj 0 0 'a'
              goi (i + 1) (na + da) ai v1 v2 v0
      gov 0
      goi 0 0 'a' 0 v_len (v_len * 2)
      ld <- VUM.unsafeRead v (lenb + (lena `mod` 3) * v_len)
      return (ld, lenm)
  where
    lena = T.length a
    lenb = T.length b
    lenm = max lena lenb
{-# INLINE damerauLevenshtein_ #-}

-- | Return the unrestricted Damerau-Levenshtein distance between two 'Text'
-- values. The function works like 'damerauLevenshtein', but a substring
-- may be edited more than once, so that the distance between “ca” and
-- “abc” is 2 and the distance satisfies the triangle inequality.
--
-- Unlike the other Levenshtein variants, which take /O(n)/ memory, this
-- function takes /O(mn)/ memory.
--
-- See also: <https://en.wikipedia.org/wiki/Damerau%E2%80%93Levenshtein_distance>.
--
-- @since 1.0.0
unrestrictedDamerauLevenshtein :: Text -> Text -> Int
unrestrictedDamerauLevenshtein a b =
  fst (unrestrictedDamerauLevenshtein_ a b)

-- | Return the normalized unrestricted Damerau-Levenshtein similarity
-- between two 'Text' values, 1 less 'unrestrictedDamerauLevenshtein' over
-- the length of the longer one. 0 signifies no similarity between the
-- strings, while 1 means exact match.
--
-- See also: <https://en.wikipedia.org/wiki/Damerau%E2%80%93Levenshtein_distance>.
--
-- @since 1.0.0
unrestrictedDamerauLevenshteinNorm :: Text -> Text -> Ratio Int
unrestrictedDamerauLevenshteinNorm = norm unrestrictedDamerauLevenshtein_

-- | An internal helper, returns the unrestricted Damerau-Levenshtein
-- distance as the first element of the tuple and max length of the two
-- inputs as the second element of the tuple.
--
-- This is the algorithm of Lowrance and Wagner: the characters of the
-- second input are numbered so that the row where each of them last
-- occurred in the first input can be kept in an array.
unrestrictedDamerauLevenshtein_ :: Text -> Text -> (Int, Int)
unrestrictedDamerauLevenshtein_ a b
  | T.null a = (lenb, lenm)
  | T.null b = (lena, lenm)
  | otherwise = runST $ do
      let w = lenb + 1
      ys <- P.newPrimArray lenb
      let goy !j !nb !alphabet
            | j < lenb = do
                let !(TU.Iter bj db) = TU.iter b nb
                case M.lookup bj alphabet of
                  Just y -> do
                    P.writePrimArray ys j y
                    goy (j + 1) (nb + db) alphabet
                  Nothing -> do
                    let y = M.size alphabet
                    P.writePrimArray ys j y
                    goy (j + 1) (nb + db) (M.insert bj y alphabet)
            | otherwise = return alphabet
      alphabet <- goy 0 0 M.empty
      rows <- P.newPrimArray (M.size alphabet)
      P.setPrimArray rows 0 (M.size alphabet) 0
      v <- P.newPrimArray ((lena + 1) * w)
      let gov !j =
            when (j <= lenb) $ do
              P.writePrimArray v j j
              gov (j + 1)
          goi !i !na =
            when (i <= lena) $ do
              let !(TU.Iter ai da) = TU.iter a na
                  x = M.findWithDefault (-1) ai alphabet
                  r = i * w
                  goj !j !l =
                    when (j <= lenb) $ do
                      y <- P.readPrimArray ys (j - 1)
                      k <- P.readPrimArray rows y
                      let cost = if x == y then 0 else 1
                      p <- (+ cost) <$> P.readPrimArray v (r - w + j - 1)
                      q <- (+ 1) <$> P.readPrimArray v (r + j - 1)
                      s <- (+ 1) <$> P.readPrimArray v (r - w + j)
                      let g = min p (min q s)
                      e <-
                        if k > 0 && l > 0
                          then do
                            t <- P.readPrimArray v ((k - 1) * w + l - 1)
                            return
                              (min g (t + (i - k - 1) + 1 + (j - l - 1)))
                          else return g
                      P.writePrimArray v (r + j) e
                      goj (j + 1) (if x == y then j else l)
              P.writePrimArray v r i
              goj 1 0
              when (x >= 0) $
                P.writePrimArray rows x i
              goi (i + 1) (na + da)
      gov 0
      goi 1 0
      ld <- P.readPrimArray v (lena * w + lenb)
      return (ld, lenm)
  where
    lena = T.length a
    lenb = T.length b
    lenm = max lena lenb
{-# INLINE unrestrictedDamerauLevenshtein_ #-}

-- | Return the indel distance between two 'Text' values, the minimal number
-- of insertions and deletions necessary to transform one string into
-- another. It is the sum of the lengths of the strings less twice the
-- length of their longest common subsequence.
--
-- See also: <https://en.wikipedia.org/wiki/Longest_common_subsequence>.
--
-- @since 1.0.0
indel :: Text -> Text -> Int
indel a b = fst (indel_ a b)

-- | Return the normalized indel similarity between two 'Text' values, 1
-- less 'indel' over the sum of their lengths, or twice the length of their
-- longest common subsequence over the sum of their lengths. 0 signifies no
-- similarity between the strings, while 1 means exact match.
--
-- See also: <https://en.wikipedia.org/wiki/Longest_common_subsequence>.
--
-- @since 1.0.0
indelNorm :: Text -> Text -> Ratio Int
indelNorm = norm indel_

-- | An internal helper, returns the indel distance as the first element of
-- the tuple and the sum of the lengths of the two inputs as the second
-- element of the tuple.
indel_ :: Text -> Text -> (Int, Int)
indel_ a b
  | T.null a = (lenb, lens)
  | T.null b = (lena, lens)
  | otherwise = runST $ do
      let v_len = lenb + 1
      v <- P.newPrimArray (v_len * 2)
      let gov !i =
            when (i < v_len) $ do
              P.writePrimArray v i i
              gov (i + 1)
          goi !i !na !v0 !v1 =
            when (i < lena) $ do
              let !(TU.Iter ai da) = TU.iter a na
                  goj !j !nb =
                    when (j < lenb) $ do
                      let !(TU.Iter bj db) = TU.iter b nb
                      if ai == bj
                        then do
                          z <- P.readPrimArray v (v0 + j)
                          P.writePrimArray v (v1 + j + 1) z
                          goj (j + 1) (nb + db)
                        else do
                          x <- P.readPrimArray v (v1 + j)
                          y <- P.readPrimArray v (v0 + j + 1)
                          P.writePrimArray v (v1 + j + 1) (1 + min x y)
                          goj (j + 1) (nb + db)
              P.writePrimArray v v1 (i + 1)
              goj 0 0
              goi (i + 1) (na + da) v1 v0
      gov 0
      goi 0 0 0 v_len
      ld <- P.readPrimArray v (lenb + if even lena then 0 else v_len)
      return (ld, lens)
  where
    lena = T.length a
    lenb = T.length b
    lens = lena + lenb
{-# INLINE indel_ #-}

----------------------------------------------------------------------------
-- Levenshtein variants with a cutoff

-- | Return the Levenshtein distance between two 'Text' values if it is at
-- most the given cutoff and 'Nothing' otherwise. Only the cells of the
-- table within the cutoff of its diagonal are computed, so this takes
-- /O(kn)/ time for the cutoff @k@, and the computation stops as soon as
-- the distance must exceed the cutoff.
--
-- @since 1.0.0
levenshteinWithin :: Int -> Text -> Text -> Maybe Int
levenshteinWithin k a b
  | k < 0 || abs (lena - lenb) > k = Nothing
  | T.null a = Just lenb
  | T.null b = Just lena
  | otherwise = runST $ do
      let c = min k (lena + lenb)
          v_len = lenb + 1
      v <- P.newPrimArray (v_len * 2)
      let gov !j =
            when (j <= min lenb c) $ do
              P.writePrimArray v j j
              gov (j + 1)
          goi !i !na !nbs !v0 !v1
            | i < lena = do
                let r = i + 1
                    lo = max 0 (r - c)
                    hi = min lenb (r + c)
                    !(TU.Iter ai da) = TU.iter a na
                    goj !j !nb !m
                      | j <= hi = do
                          let !(TU.Iter bj db) = TU.iter b nb
                          x <-
                            if ai == bj
                              then P.readPrimArray v (v0 + j - 1)
                              else do
                                x <- P.readPrimArray v (v1 + j - 1)
                                y <- P.readPrimArray v (v0 + j)
                                z <- P.readPrimArray v (v0 + j - 1)
                                return (1 + min x (min y z))
                          P.writePrimArray v (v1 + j) x
                          goj (j + 1) (nb + db) (min m x)
                      | otherwise = return m
                if lo == 0
                  then P.writePrimArray v v1 r
                  else P.writePrimArray v (v1 + lo - 1) (c + 1)
                m <- goj (max 1 lo) nbs (if lo == 0 then r else c + 1)
                when (hi < lenb) $
                  P.writePrimArray v (v1 + hi + 1) (c + 1)
                if m > c
                  then return Nothing
                  else
                    goi
                      (i + 1)
                      (na + da)
                      (if r > c then nbs + TU.iter_ b nbs else nbs)
                      v1
                      v0
            | otherwise = do
                d <- P.readPrimArray v (v0 + lenb)
                return (if d <= c then Just d else Nothing)
      gov 0
      when (c < lenb) $
        P.writePrimArray v (c + 1) (c + 1)
      goi 0 0 0 0 v_len
  where
    lena = T.length a
    lenb = T.length b

-- | Return the Damerau-Levenshtein distance between two 'Text' values, as
-- 'damerauLevenshtein' computes it, if it is at most the given cutoff and
-- 'Nothing' otherwise. Only the cells of the table within the cutoff of
-- its diagonal are computed, so this takes /O(kn)/ time for the cutoff
-- @k@, and the computation stops as soon as the distance must exceed the
-- cutoff.
--
-- @since 1.0.0
damerauLevenshteinWithin :: Int -> Text -> Text -> Maybe Int
damerauLevenshteinWithin k a b
  | k < 0 || abs (lena - lenb) > k = Nothing
  | T.null a = Just lenb
  | T.null b = Just lena
  | otherwise = runST $ do
      let c = min k (lena + lenb)
          v_len = lenb + 1
      v <- VUM.unsafeNew (v_len * 3)
      let gov !j =
            when (j <= min lenb c) $ do
              VUM.unsafeWrite v j j
              gov (j + 1)
          goi !i !na !ai_1 !nbs !bs_1 !pm !v0 !v1 !v2
            | i < lena = do
                let r = i + 1
                    lo = max 0 (r - c)
                    hi = min lenb (r + c)
                    !(TU.Iter ai da) = TU.iter a na
                    goj !j !nb !bj_1 !m
                      | j <= hi = do
                          let !(TU.Iter bj db) = TU.iter b nb
                              cost = if ai == bj then 0 else 1
                          x <- (+ 1) <$> VUM.unsafeRead v (v1 + j - 1)
                          y <- (+ 1) <$> VUM.unsafeRead v (v0 + j)
                          z <- (+ cost) <$> VUM.unsafeRead v (v0 + j - 1)
                          let g = min x (min y z)
                          e <-
                            if ai == bj_1 && ai_1 == bj && i > 0 && j > 1
                              then do
                                val <- VUM.unsafeRead v (v2 + j - 2)
                                return (min g (val + cost))
                              else return g
                          VUM.unsafeWrite v (v1 + j) e
                          goj (j + 1) (nb + db) bj (min m e)
                      | otherwise = return m
                if lo == 0
                  then VUM.unsafeWrite v v1 r
                  else VUM.unsafeWrite v (v1 + lo - 1) (c + 1)
                m <- goj (max 1 lo) nbs bs_1 (if lo == 0 then r else c + 1)
                when (hi < lenb) $
                  VUM.unsafeWrite v (v1 + hi + 1) (c + 1)
                if m > c && pm > c
                  then return Nothing
                  else
                    if r > c
                      then do
                        let !(TU.Iter bs dbs) = TU.iter b nbs
                        goi (i + 1) (na + da) ai (nbs + dbs) bs m v1 v2 v0
                      else goi (i + 1) (na + da) ai nbs bs_1 m v1 v2 v0
            | otherwise = do
                d <- VUM.unsafeRead v (v0 + lenb)
                return (if d <= c then Just d else Nothing)
      gov 0
      when (c < lenb) $
        VUM.unsafeWrite v (c + 1) (c + 1)
      goi 0 0 'a' 0 'a' 0 0 v_len (v_len * 2)
  where
    lena = T.length a
    lenb = T.length b

-- | Return the unrestricted Damerau-Levenshtein distance between two
-- 'Text' values if it is at most the given cutoff and 'Nothing' otherwise.
-- Only the cells of the table within the cutoff of its diagonal are
-- computed, so this takes /O(kn)/ time for the cutoff @k@, but still
-- /O(mn)/ memory.
--
-- @since 1.0.0
unrestrictedDamerauLevenshteinWithin :: Int -> Text -> Text -> Maybe Int
unrestrictedDamerauLevenshteinWithin k a b
  | k < 0 || abs (lena - lenb) > k = Nothing
  | T.null a = Just lenb
  | T.null b = Just lena
  | otherwise = runST $ do
      let c = min k (lena + lenb)
          w = lenb + 1
      ys <- P.newPrimArray lenb
      let goy !j !nb !alphabet
            | j < lenb = do
                let !(TU.Iter bj db) = TU.iter b nb
                case M.lookup bj alphabet of
                  Just y -> do
                    P.writePrimArray ys j y
                    goy (j + 1) (nb + db) alphabet
                  Nothing -> do
                    let y = M.size alphabet
                    P.writePrimArray ys j y
                    goy (j + 1) (nb + db) (M.insert bj y alphabet)
            | otherwise = return alphabet
      alphabet <- goy 0 0 M.empty
      rows <- P.newPrimArray (M.size alphabet)
      P.setPrimArray rows 0 (M.size alphabet) 0
      v <- P.newPrimArray ((lena + 1) * w)
      P.setPrimArray v 0 ((lena + 1) * w) (c + 1)
      let gov !j =
            when (j <= min lenb c) $ do
              P.writePrimArray v j j
              gov (j + 1)
          goi !i !na =
            when (i <= lena) $ do
              let !(TU.Iter ai da) = TU.iter a na
                  x = M.findWithDefault (-1) ai alphabet
                  r = i * w
                  lo = max 1 (i - c)
                  hi = min lenb (i + c)
                  goj !j !l =
                    when (j <= hi) $ do
                      y <- P.readPrimArray ys (j - 1)
                      k' <- P.readPrimArray rows y
                      let cost = if x == y then 0 else 1
                      p <- (+ cost) <$> P.readPrimArray v (r - w + j - 1)
                      q <- (+ 1) <$> P.readPrimArray v (r + j - 1)
                      s <- (+ 1) <$> P.readPrimArray v (r - w + j)
                      let g = min p (min q s)
                      e <-
                        if k' > 0 && l > 0
                          then do
                            t <- P.readPrimArray v ((k' - 1) * w + l - 1)
                            return
                              (min g (t + (i - k' - 1) + 1 + (j - l - 1)))
                          else return g
                      P.writePrimArray v (r + j) e
                      goj (j + 1) (if x == y then j else l)
              when (i <= c) $
                P.writePrimArray v r i
              goj lo 0
              when (x >= 0) $
                P.writePrimArray rows x i
              goi (i + 1) (na + da)
      gov 0
      goi 1 0
      d <- P.readPrimArray v (lena * w + lenb)
      return (if d <= c then Just d else Nothing)
  where
    lena = T.length a
    lenb = T.length b

-- | Return the indel distance between two 'Text' values if it is at most
-- the given cutoff and 'Nothing' otherwise. Only the cells of the table
-- within the cutoff of its diagonal are computed, so this takes /O(kn)/
-- time for the cutoff @k@, and the computation stops as soon as the
-- distance must exceed the cutoff.
--
-- @since 1.0.0
indelWithin :: Int -> Text -> Text -> Maybe Int
indelWithin k a b
  | k < 0 || abs (lena - lenb) > k = Nothing
  | T.null a = Just lenb
  | T.null b = Just lena
  | otherwise = runST $ do
      let c = min k (lena + lenb)
          v_len = lenb + 1
      v <- P.newPrimArray (v_len * 2)
      let gov !j =
            when (j <= min lenb c) $ do
              P.writePrimArray v j j
              gov (j + 1)
          goi !i !na !nbs !v0 !v1
            | i < lena = do
                let r = i + 1
                    lo = max 0 (r - c)
                    hi = min lenb (r + c)
                    !(TU.Iter ai da) = TU.iter a na
                    goj !j !nb !m
                      | j <= hi = do
                          let !(TU.Iter bj db) = TU.iter b nb
                          x <-
                            if ai == bj
                              then P.readPrimArray v (v0 + j - 1)
                              else do
                                x <- P.readPrimArray v (v1 + j - 1)
                                y <- P.readPrimArray v (v0 + j)
                                return (1 + min x y)
                          P.writePrimArray v (v1 + j) x
                          goj (j + 1) (nb + db) (min m x)
                      | otherwise = return m
                if lo == 0
                  then P.writePrimArray v v1 r
                  else P.writePrimArray v (v1 + lo - 1) (c + 1)
                m <- goj (max 1 lo) nbs (if lo == 0 then r else c + 1)
                when (hi < lenb) $
                  P.writePrimArray v (v1 + hi + 1) (c + 1)
                if m > c
                  then return Nothing
                  else
                    goi
                      (i + 1)
                      (na + da)
                      (if r > c then nbs + TU.iter_ b nbs else nbs)
                      v1
                      v0
            | otherwise = do
                d <- P.readPrimArray v (v0 + lenb)
                return (if d <= c then Just d else Nothing)
      gov 0
      when (c < lenb) $
        P.writePrimArray v (c + 1) (c + 1)
      goi 0 0 0 0 v_len
  where
    lena = T.length a
    lenb = T.length b

----------------------------------------------------------------------------
-- Treating inputs like sets

-- | Return the overlap coefficient for two 'Text' values, treated as
-- multisets of characters. Returned value is in the range from 0 (no
-- similarity) to 1 (exact match). Return 1 if either 'Text' value is empty.
--
-- See also: <https://en.wikipedia.org/wiki/Overlap_coefficient>.
--
-- @since 0.3.0
overlap :: Text -> Text -> Ratio Int
overlap a b =
  if d == 0
    then 1 % 1
    else intersectionSize (mkTextMap a) (mkTextMap b) % d
  where
    d = min (T.length a) (T.length b)

-- | Return the Jaccard similarity coefficient for two 'Text' values,
-- treated as multisets of characters. Returned value is in the range from 0
-- (no similarity) to 1 (exact match). Return 1 if both 'Text' values are
-- empty.
--
-- See also: <https://en.wikipedia.org/wiki/Jaccard_index>
--
-- @since 0.3.0
jaccard :: Text -> Text -> Ratio Int
jaccard a b =
  if d == 0
    then 1 % 1
    else intersectionSize ma mb % d
  where
    ma = mkTextMap a
    mb = mkTextMap b
    d = unionSize ma mb

-- | Return the Sørensen-Dice coefficient for two 'Text' values, treated as
-- multisets of characters, twice the size of their intersection over the
-- sum of their sizes. Returned value is in the range from 0 (no similarity)
-- to 1 (exact match). Return 1 if both 'Text' values are empty.
--
-- See also: <https://en.wikipedia.org/wiki/Dice-S%C3%B8rensen_coefficient>
--
-- @since 1.0.0
sorensenDice :: Text -> Text -> Ratio Int
sorensenDice a b =
  if d == 0
    then 1 % 1
    else 2 * intersectionSize (mkTextMap a) (mkTextMap b) % d
  where
    d = T.length a + T.length b

-- | Make a map from 'Char' to 'Int' representing how many times the 'Char'
-- appears in the input 'Text'.
mkTextMap :: Text -> Map Char Int
mkTextMap = T.foldl' f M.empty
  where
    f m ch = M.insertWith (+) ch 1 m
{-# INLINE mkTextMap #-}

-- | Return intersection size between two 'Text'-maps.
intersectionSize :: Ord k => Map k Int -> Map k Int -> Int
intersectionSize a b = M.foldl' (+) 0 (M.intersectionWith min a b)
{-# INLINE intersectionSize #-}

-- | Return union size between two 'Text'-maps.
unionSize :: Ord k => Map k Int -> Map k Int -> Int
unionSize a b = M.foldl' (+) 0 (M.unionWith max a b)
{-# INLINE unionSize #-}

----------------------------------------------------------------------------
-- Treating q-grams of inputs like sets

-- $qgrams
--
-- The q-grams of a 'Text' value are the runs of @q@ consecutive characters
-- of the value padded with @q - 1@ markers at both ends, so that every
-- character of a non-empty value is in @q@ of them, while the empty value
-- has none. A @q@ less than 1 is taken as 1, which makes the q-grams the
-- characters themselves.

-- | Return the overlap coefficient for the multisets of q-grams of two
-- 'Text' values, which 'overlap' is for @q = 1@. Returned value is in the
-- range from 0 (no similarity) to 1 (exact match). Return 1 if either
-- 'Text' value is empty.
--
-- See also: <https://en.wikipedia.org/wiki/Overlap_coefficient>.
--
-- @since 1.0.0
overlapGrams :: Int -> Text -> Text -> Ratio Int
overlapGrams q a b =
  if d == 0
    then 1 % 1
    else intersectionSize (mkGramMap q a) (mkGramMap q b) % d
  where
    d = min (gramCount q a) (gramCount q b)

-- | Return the Jaccard similarity coefficient for the multisets of
-- q-grams of two 'Text' values, which 'jaccard' is for @q = 1@. Returned
-- value is in the range from 0 (no similarity) to 1 (exact match). Return
-- 1 if both 'Text' values are empty.
--
-- See also: <https://en.wikipedia.org/wiki/Jaccard_index>
--
-- @since 1.0.0
jaccardGrams :: Int -> Text -> Text -> Ratio Int
jaccardGrams q a b =
  if d == 0
    then 1 % 1
    else intersectionSize ma mb % d
  where
    ma = mkGramMap q a
    mb = mkGramMap q b
    d = unionSize ma mb

-- | Return the Sørensen-Dice coefficient for the multisets of q-grams of
-- two 'Text' values, which 'sorensenDice' is for @q = 1@. Returned value is
-- in the range from 0 (no similarity) to 1 (exact match). Return 1 if both
-- 'Text' values are empty.
--
-- See also: <https://en.wikipedia.org/wiki/Dice-S%C3%B8rensen_coefficient>
--
-- @since 1.0.0
sorensenDiceGrams :: Int -> Text -> Text -> Ratio Int
sorensenDiceGrams q a b =
  if d == 0
    then 1 % 1
    else 2 * intersectionSize (mkGramMap q a) (mkGramMap q b) % d
  where
    d = gramCount q a + gramCount q b

-- | Make a map from the q-grams of a 'Text' value to how many times they
-- occur in it. A q-gram is represented by how many markers it starts
-- with, the characters of the value it holds, and how many markers it ends
-- with.
mkGramMap :: Int -> Text -> Map (Int, Text, Int) Int
mkGramMap q t@(T.Text arr off _)
  | n == 0 = M.empty
  | otherwise = go (1 - q') 0 (TU.iter_ t 0) M.empty
  where
    q' = max 1 q
    n = T.length t
    go !s !olo !ohi !m
      | s < n =
          let lo = max 0 s
              hi = min n (s + q')
              g = (lo - s, T.Text arr (off + olo) (ohi - olo), s + q' - hi)
           in go
                (s + 1)
                (if s >= 0 then olo + TU.iter_ t olo else olo)
                (if s + q' < n then ohi + TU.iter_ t ohi else ohi)
                (M.insertWith (+) g 1 m)
      | otherwise = m
{-# INLINE mkGramMap #-}

-- | Return the number of q-grams of a 'Text' value.
gramCount :: Int -> Text -> Int
gramCount q t = if T.null t then 0 else T.length t + max 1 q - 1
{-# INLINE gramCount #-}

----------------------------------------------------------------------------
-- Other

-- | /O(n)/ Return the Hamming distance between two 'Text' values. Hamming
-- distance is defined as the number of positions at which the corresponding
-- symbols are different. The input 'Text' values should be of equal length
-- or 'Nothing' will be returned.
--
-- See also: <https://en.wikipedia.org/wiki/Hamming_distance>.
--
-- __Heads up__, before version /0.3.0/ this function returned @'Maybe'
-- 'Numeric.Natural'@.
hamming :: Text -> Text -> Maybe Int
hamming a@(T.Text _ _ len) b =
  if T.length a == T.length b
    then Just (go 0 0 0)
    else Nothing
  where
    go !na !nb !r
      | na == len = r
      | otherwise =
          let !(TU.Iter cha da) = TU.iter a na
              !(TU.Iter chb db) = TU.iter b nb
           in if cha /= chb
                then go (na + da) (nb + db) (r + 1)
                else go (na + da) (nb + db) r

-- | Return the Jaro similarity between two 'Text' values. Returned value is
-- in the range from 0 (no similarity) to 1 (exact match). Return 1 if both
-- 'Text' values are empty.
--
-- The number of transpositions is half the number of matching characters
-- that are out of order, rounded down as in Winkler's @strcmp95@.
--
-- While the algorithm is pretty clear for artificial examples (like those
-- from the linked Wikipedia article), for /arbitrary/ strings, it may be
-- hard to decide which of two strings should be considered as one having
-- “reference” order of characters (order of matching characters is an
-- essential part of the definition of the algorithm). This makes us
-- consider the first string the “reference” string (with correct order of
-- characters). Thus generally,
--
-- > jaro a b ≠ jaro b a
--
-- This asymmetry can be found in all implementations of the algorithm on
-- the internet, AFAIK.
--
-- See also: <https://en.wikipedia.org/wiki/Jaro%E2%80%93Winkler_distance>
--
-- @since 0.2.0
--
-- __Heads up__, before version /0.3.0/ this function returned @'Ratio'
-- 'Numeric.Natural'@.
jaro :: Text -> Text -> Ratio Int
jaro a b
  | T.null a && T.null b = 1 % 1
  | T.null a || T.null b = 0 % 1
  | otherwise = runST $ do
      let lena = T.length a
          lenb = T.length b
          d = max 0 (max lena lenb `quot` 2 - 1)
      v <- VUM.replicate lenb (0 :: Int) -- ord + 1 of matched characters
      ms <- VUM.unsafeNew (min lena lenb)
      r <- VUM.replicate 2 (0 :: Int) -- matches, matches out of order
      let goi !i !na !fromb =
            when (i < lena && i < lenb + d) $ do
              let !(TU.Iter ai da) = TU.iter a na
                  (from, fromb') =
                    if i >= d
                      then (i - d, fromb + TU.iter_ b fromb)
                      else (0, 0)
                  to = min (i + d + 1) lenb
                  goj !j !nb =
                    when (j < to) $ do
                      let !(TU.Iter bj db) = TU.iter b nb
                      x <- VUM.unsafeRead v j
                      if x == 0 && ai == bj
                        then do
                          m <- VUM.unsafeRead r 0
                          VUM.unsafeWrite ms m ai
                          VUM.unsafeWrite v j (ord bj + 1)
                          VUM.unsafeWrite r 0 (m + 1)
                        else goj (j + 1) (nb + db)
              goj from fromb
              goi (i + 1) (na + da) fromb'
      goi 0 0 0
      m <- VUM.unsafeRead r 0
      let got !j !k =
            when (k < m) $ do
              x <- VUM.unsafeRead v j
              if x /= 0
                then do
                  ak <- VUM.unsafeRead ms k
                  when (ord ak + 1 /= x) $
                    VUM.unsafeModify r (+ 1) 1
                  got (j + 1) (k + 1)
                else got (j + 1) k
      got 0 0
      t <- VUM.unsafeRead r 1
      return $
        if m == 0
          then 0 % 1
          else ((m % lena) + (m % lenb) + ((m - t `quot` 2) % m)) / 3

-- | Return the Jaro-Winkler similarity between two 'Text' values. Returned
-- value is in range from 0 (no similarity) to 1 (exact match).
--
-- See also: <https://en.wikipedia.org/wiki/Jaro%E2%80%93Winkler_distance>
--
-- @since 0.2.0
--
-- __Heads up__, before version /0.3.0/ this function returned @'Ratio'
-- 'Numeric.Natural'@.
jaroWinkler :: Text -> Text -> Ratio Int
jaroWinkler a b = dj + (1 % 10) * l * (1 - dj)
  where
    dj = inline (jaro a b)
    l = fromIntegral (min 4 (commonPrefix a b))

-- | Return the length of the common prefix two 'Text' values have.
commonPrefix :: Text -> Text -> Int
commonPrefix a b = case T.commonPrefixes a b of
  Nothing -> 0
  Just (pref, _, _) -> T.length pref
{-# INLINE commonPrefix #-}

----------------------------------------------------------------------------
-- Helpers

norm :: (Text -> Text -> (Int, Int)) -> Text -> Text -> Ratio Int
norm f a b =
  let (r, l) = f a b
   in if r == 0
        then 1 % 1
        else 1 % 1 - r % l
{-# INLINE norm #-}
