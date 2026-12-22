-- SPDX-License-Identifier: Apache-2.0
-- Copyright 2026 The SparkDensityTree Authors
{-
The L1-MDE Haskell reference, Core: sparse pavings by their stored leaves, the left-right order, the sparse union and
the mapped regular paving arithmetic, checked against the vectors of SparkDensityTree's ArithmeticTests.scala at c0a1837.

A sparse paving is an antichain of stored leaves (the Scala Truncation). Its internal nodes I(T) are the strict
ancestors of its stored leaves (Lean: ThresholdPaving's AncClosed sets; SparseUnion's cl). The union of two is the
paving with internal nodes I(T1) u I(T2); its stored leaves are the leaves of that paving lying at or below a stored
leaf of T1 or of T2 (Prop-SparseUnion: the other leaves hold no value). The left-right order of an antichain is the
order of the cells' lower endpoints (Lem-Order (a), Labels.strictLeft_iff_block). An MRP is a sparse paving with a
value on each stored leaf; mrpOperate combines two on the union, each operand read at its stored leaf at or above the
union's leaf, or at the background value where it has none (Dfn-Operate).

Labels are heap codes (L1mdeT4.Code) rather than the design's deepest-first Label [Bool]; turns gives the root-first
list, so the design's Ord Label (the preorder order) is comparePre. L0's HeapCode (L1mdeNumbers, a newtype over
Natural) is the same label: codeOfHeap is total, heapOfCode refuses a code below 1, and Spec.hs checks that they are
inverse and that turns, depth and ancestry agree (one heap-code type across the levels; moving Core and Merge onto
HeapCode is planned future work). Antichains are built only by sortAntichain, which
refuses a nested pair (canary R2). A count table is a normalized finitely supported map (no zero entries, CountMap's
Finsupp): merge, relabel (the pushforward), coarsen, mass. A regular paving is its ancestor-closed set I of internal
nodes (PavingCount.toTree goes through I); its leaves are derived, and minimalCompletion adds a sparse truncation's gap
cells to give the covering antichain of the paving with the same I.
-}
module L1mdeCore
  ( lrKey
  , sortLR
  , strictAncestors
  , internalOf
  , rpUnion
  , rpUnionNested
  , valueAt
  , mrpOperate
  , turns
  , comparePre
  , codeOfHeap
  , heapOfCode
  , Antichain
  , antichainCells
  , sortAntichain
  , CountTable
  , countTable
  , countOf
  , emptyCT
  , merge
  , relabel
  , truncateTo
  , coarsen
  , mass
  , Paving
  , mkPaving
  , internalNodes
  , rootPaving
  , pavingOf
  , pavingLeaves
  , pavingUnion
  , minimalCompletion
  , refines
  ) where

import Data.List (sortBy, sortOn)
import qualified Data.Map.Strict as M
import Data.Ratio ((%))
import qualified Data.Set as S
import L1mdeNumbers (HeapCode, NumRefusal, heapCodeNatural, mkHeapCode)
import L1mdeT4 (Code, depth, isAncOrSelf)

-- | The lower endpoint of a node's cell in [0,1) (its block's start): the left-right key of an antichain.
lrKey :: Code -> Rational
lrKey c = (c - 2 ^ k) % (2 ^ k)
  where
    k = depth c

-- | An antichain in left-right order.
sortLR :: [Code] -> [Code]
sortLR = sortOn lrKey

-- | The strict ancestors of a node.
strictAncestors :: Code -> [Code]
strictAncestors c = takeWhile (>= 1) (tail (iterate (`div` 2) c))

-- | The internal nodes of the sparse paving with the given stored leaves.
internalOf :: [Code] -> S.Set Code
internalOf ls = S.fromList (concatMap strictAncestors ls)

-- | The sparse union (Scala rpUnion): the leaves of the paving with internal nodes I(T1) u I(T2) that lie at or
-- below a stored leaf of T1 or T2, in left-right order.
rpUnion :: [Code] -> [Code] -> [Code]
rpUnion t1 t2 =
  [l | l <- pavingLeaves (pavingUnion (pavingOf t1) (pavingOf t2)), any (`isAncOrSelf` l) (t1 ++ t2)]

-- | The nested union (Scala rpUnionNested, the finer operand first): for a finer and a coarser sparse paving it is the
-- sparse union, which is what the code computes when its guess of the finer operand is right (the collation condition
-- (X4); the code's swap defect is not reproduced).
rpUnionNested :: [Code] -> [Code] -> [Code]
rpUnionNested = rpUnion

-- | The value of an MRP (stored leaves with values) at a node: the value of its stored leaf at or above the node, if any.
valueAt :: [(Code, v)] -> Code -> Maybe v
valueAt m l = case [v | (s, v) <- m, isAncOrSelf s l] of
  (v : _) -> Just v
  [] -> Nothing

-- | Scala mrpOperate: the two MRPs combined leafwise on their sparse union, each read at the background value where it
-- has no stored leaf at or above the union's leaf.
mrpOperate :: (v -> v -> w) -> v -> [(Code, v)] -> [(Code, v)] -> [(Code, w)]
mrpOperate op base m1 m2 =
  [ (l, op (maybe base id (valueAt m1 l)) (maybe base id (valueAt m2 l)))
  | l <- rpUnion (map fst m1) (map fst m2)
  ]

-- | A node's turns from the root, False for left: the design's Label read root first.
turns :: Code -> [Bool]
turns = reverse . go
  where
    go c
      | c <= 1 = []
      | otherwise = odd c : go (c `div` 2)

-- | The preorder order (the design's Ord Label): lexicographic on the turns from the root, left before right. Every
-- ancestor comes before its descendants, and on an antichain it is the left-right order.
comparePre :: Code -> Code -> Ordering
comparePre a b = compare (turns a) (turns b)

-- | L0's heap code as a Code: the same label.
codeOfHeap :: HeapCode -> Code
codeOfHeap = toInteger . heapCodeNatural

-- | A Code as L0's heap code; refused (BadHeapCode) below 1, where no cell is.
heapOfCode :: Code -> Either NumRefusal HeapCode
heapOfCode = mkHeapCode

-- | An antichain of cells, in left-right order. Built only by sortAntichain.
newtype Antichain = Antichain [Code]
  deriving (Eq, Show)

antichainCells :: Antichain -> [Code]
antichainCells (Antichain cs) = cs

-- | Sort by the preorder order and refuse a nested pair (a repeated cell is nested in itself). In the preorder a
-- node's descendants follow it contiguously (Labels.subtree_contiguous), so adjacent pairs suffice.
sortAntichain :: [Code] -> Either (Code, Code) Antichain
sortAntichain cs = case [(a, b) | (a, b) <- zip s (drop 1 s), isAncOrSelf a b] of
  (p : _) -> Left p
  [] -> Right (Antichain s)
  where
    s = sortBy comparePre cs

-- | A count table: a finitely supported map from labels into a commutative monoid, normalized (no zero entries). Its
-- support may nest.
newtype CountTable m = CountTable (M.Map Code m)
  deriving (Eq, Show)

normalize :: (Eq m, Num m) => M.Map Code m -> CountTable m
normalize = CountTable . M.filter (/= 0)

countTable :: CountTable m -> [(Code, m)]
countTable (CountTable t) = M.toList t

emptyCT :: CountTable m
emptyCT = CountTable M.empty

-- | The count table of a list of labels (CountMap.countOf).
countOf :: [Code] -> CountTable Integer
countOf ls = normalize (M.fromListWith (+) [(l, 1) | l <- ls])

merge :: (Eq m, Num m) => CountTable m -> CountTable m -> CountTable m
merge (CountTable a) (CountTable b) = normalize (M.unionWith (+) a b)

-- | The pushforward along a relabelling, a monoid homomorphism (CountMap.relabel).
relabel :: (Eq m, Num m) => (Code -> Code) -> CountTable m -> CountTable m
relabel f (CountTable a) = normalize (M.fromListWith (+) [(f l, v) | (l, v) <- M.toList a])

-- | A node's ancestor-or-self at depth at most k.
truncateTo :: Int -> Code -> Code
truncateTo k c = let d = depth c in if d <= k then c else c `div` (2 ^ (d - k))

coarsen :: (Eq m, Num m) => Int -> CountTable m -> CountTable m
coarsen k = relabel (truncateTo k)

mass :: Num m => CountTable m -> m
mass (CountTable a) = sum (M.elems a)

-- | A regular paving by its ancestor-closed set I of internal nodes; the root alone is I = {}.
newtype Paving = Paving (S.Set Code)
  deriving (Eq, Show)

mkPaving :: S.Set Code -> Maybe Paving
mkPaving i
  | all ok (S.toList i) = Just (Paving i)
  | otherwise = Nothing
  where
    ok c = c == 1 || (c > 1 && S.member (c `div` 2) i)

internalNodes :: Paving -> S.Set Code
internalNodes (Paving i) = i

-- | s0, the root alone: the identity of the union of pavings.
rootPaving :: Paving
rootPaving = Paving S.empty

-- | The paving whose internal nodes are the strict ancestors of the given cells.
pavingOf :: [Code] -> Paving
pavingOf = Paving . internalOf

-- | The leaves of a paving, in left-right order: a covering antichain.
pavingLeaves :: Paving -> [Code]
pavingLeaves (Paving i)
  | S.null i = [1]
  | otherwise = sortLR [c | u <- S.toList i, c <- [2 * u, 2 * u + 1], not (S.member c i)]

-- | The union of pavings (Prop-Union): the union of the internal-node sets.
pavingUnion :: Paving -> Paving -> Paving
pavingUnion (Paving a) (Paving b) = Paving (S.union a b)

-- | A sparse truncation's covering antichain: its cells and the gap cells of the paving with the same internal nodes.
minimalCompletion :: Antichain -> Antichain
minimalCompletion (Antichain cs) = Antichain (pavingLeaves (pavingOf cs))

-- | The precondition of rpUnionNested: every cell of the finer antichain lies at or below a cell of the coarser.
refines :: [Code] -> [Code] -> Bool
refines finer coarser = all (\f -> any (`isAncOrSelf` f) coarser) finer
