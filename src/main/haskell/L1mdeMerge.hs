-- SPDX-License-Identifier: Apache-2.0
-- Copyright 2026 The SparkDensityTree Authors
{-
The L1-MDE Haskell reference, the merge (the twin of the refined code's
src/main/scala/l1mde/refined/MergeWalk.scala, checked against its MergeWalkSpec regression cases and laws). In the monograph's
labels:
  walk             Dfn-Walk W(delta) literally: the count #_W(A) by a scan of all atoms, the raising by its definition
                   (the least k >= delta such that e_j|_k contains no other emitted subtree). The streaming walk of
                   Lem-Merge (iii) is the Scala's; this is the specification it is tested against.
  driver           the driver walk W(0) on the collected outputs of all partitions, sorted, always (Lem-Merge (ii)); it
                   refuses a collection that is not an antichain, which is what an unsafe depth limit produces (the
                   sharp example after Cor-Safe).
  thresholdLeaves  the leaves of s* that hold points, read off the counts (Lem-Threshold: the internal nodes are those
                   holding more than cap points), the answer Lem-Merge (i) names.
Exact Integer counts; labels are heap codes, as in L1mdeCore.
-}
module L1mdeMerge
  ( Atom
  , meet
  , byLeftEnd
  , isAntichainSorted
  , WalkResult (..)
  , walk
  , driver
  , localThenDriver
  , thresholdLeaves
  ) where

import Data.List (find, nub, sortOn)
import qualified Data.Map.Strict as M
import L1mdeCore (lrKey, truncateTo)
import L1mdeT4 (Code, depth, isAncOrSelf)

-- | A stored label with its count.
type Atom = (Code, Integer)

-- | The deepest common ancestor (the Scala's and the Lean's join).
meet :: Code -> Code -> Code
meet a b = go (truncateTo d a) (truncateTo d b)
  where
    d = min (depth a) (depth b)
    go x y
      | x == y = x
      | otherwise = go (x `div` 2) (y `div` 2)

-- | Sort by the cell's left end, then by depth: a total order on all labels, the left-right order on an antichain.
byLeftEnd :: [Atom] -> [Atom]
byLeftEnd = sortOn (\(c, _) -> (lrKey c, depth c))

-- | A list sorted by byLeftEnd is an antichain exactly when no element contains the next one.
isAntichainSorted :: [Code] -> Bool
isAntichainSorted cs = not (or (zipWith isAncOrSelf cs (drop 1 cs)))

-- | The outputs (the raised subtrees with their counts) and the emitted subtrees (with theirs).
data WalkResult = WalkResult {wOutputs :: [Atom], wEmitted :: [Atom]}
  deriving (Eq, Show)

-- | Dfn-Walk W(delta), literally. Left on a list that is not an antichain in left-right order, a count below 1, or an
-- atom above the depth limit.
walk :: Integer -> Int -> [Atom] -> Either String WalkResult
walk cap delta atoms
  | delta < 0 = Left "a depth limit below 0"
  | any ((< 1) . snd) atoms = Left "an atom with count below 1"
  | any ((< delta) . depth . fst) atoms = Left "an atom above the depth limit"
  | not (inOrder (map fst atoms)) = Left "the atoms are not an antichain in left-right order"
  | null atoms = Right (WalkResult [] [])
  | otherwise = do
      outs <- mapM raiseAt (zip [0 :: Int ..] es)
      Right (WalkResult [(r, countW r) | r <- outs] [(e, countW e) | e <- es])
  where
    inOrder cs = and (zipWith (\p x -> not (isAncOrSelf p x) && not (isAncOrSelf x p) && lrKey p < lrKey x) cs (drop 1 cs))
    countW u = sum [k | (a, k) <- atoms, isAncOrSelf u a]
    es = go (fst (head atoms)) Nothing (map fst (tail atoms)) []
    go t _ [] acc = reverse (t : acc)
    go t eo (a : rest) acc =
      let big = meet t a
       in if depth big >= delta && countW big <= cap && not (maybe False (isAncOrSelf big) eo)
            then go big eo rest acc
            else go a (Just t) rest (t : acc)
    raiseAt (j, e) =
      let others = [o | (i, o) <- zip [0 :: Int ..] es, i /= j]
       in maybe
            (Left ("no raising for " ++ show e ++ " (the emitted subtrees are not disjoint)"))
            (\k -> Right (truncateTo k e))
            (find (\k -> not (any (isAncOrSelf (truncateTo k e)) others)) [delta .. depth e])

-- | The driver walk W(0) on the collected outputs, sorted, always. Left when they are not an antichain.
driver :: Integer -> [Atom] -> Either String [Atom]
driver cap collected
  | not (isAntichainSorted (map fst sorted)) = Left "the collected outputs are not an antichain (an unsafe depth limit)"
  | otherwise = wOutputs <$> walk cap 0 sorted
  where
    sorted = byLeftEnd collected

-- | The local walks W(delta) on each partition, then the driver walk on all their outputs.
localThenDriver :: Integer -> Int -> [[Atom]] -> Either String [Atom]
localThenDriver cap delta parts = do
  outs <- mapM (fmap wOutputs . walk cap delta) parts
  driver cap (concat outs)

-- | The leaves of s* that hold points, with their counts: the leaf holding an atom is its shallowest ancestor-or-self
-- holding at most cap points. Under (G) every atom qualifies; an over-full atom is returned as its own leaf.
thresholdLeaves :: Integer -> [Atom] -> [Atom]
thresholdLeaves cap atoms = byLeftEnd [(u, cnt M.! u) | u <- nub (map leafOf atoms)]
  where
    cnt = M.fromListWith (+) [(truncateTo h a, k) | (a, k) <- atoms, h <- [0 .. depth a]]
    leafOf (a, _) = maybe a id (find (\u -> cnt M.! u <= cap) [truncateTo h a | h <- [0 .. depth a]])
