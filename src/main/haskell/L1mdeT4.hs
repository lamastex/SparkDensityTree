-- SPDX-License-Identifier: Apache-2.0
-- Copyright 2026 The SparkDensityTree Authors
{-# LANGUAGE BangPatterns #-}
{-
The L1-MDE Haskell reference, the T4 core (the one-machine runs of the simulation reference). Statement sources:
the L1MDE monograph (Dfn-RP, the heap codes of sec-labels, Dfn-Threshold, Lem-Threshold, the backtrack of
sec-pipeline Phase 4, Lem-Arc (i), Thm-ArcPath, Ex-PathInflation) and the Haskell reference design note (rev 2).

Every object is the one the maths and the Lean twins use (IasCert.L1MDE.Labels, ThresholdPaving, CountMap):
- a node is its heap code: the root is 1, the children of u are 2u and 2u+1, the depth is the bit length minus
  one; on any root box under the regular scheme a node of depth k has volume 2^-k of the root's, so nothing
  below depends on the dimension;
- a density is a step density given by its coarsest constant paving pi_f: the leaves of pi_f with their masses
  (exact rationals);
- the sample is drawn label first: a leaf of pi_f by its mass, then a depth-D descendant uniformly, which is the
  depth-D label of a uniform point of the leaf's cell (the regular scheme's cells at depth D below a leaf are
  equal in volume);
- the threshold paving s* has the internal nodes {u : #(u) > cap, |u| < D} (Dfn-Threshold, truncated at D);
- the backtrack merges, from s*, one cherry at a time: under LeastCount the cherry of least #(u), under
  LeastDifference the cherry of least |#(uL) - #(uR)| (the arc length of the step times n', Lem-Arc (i)), ties
  by the smaller heap code (condition (T));
- the L1 error of a state is exact: on a leaf l of the state with count c the histogram is c/(n vol l), the
  density is constant on each leaf of pi_f, and every leaf of the state is nested with every leaf of pi_f.
The sampler is SplitMix64 (Steele, Lea and Flood 2014), written out so that a seed fixes the sample everywhere.
-}
module L1mdeT4
  ( Code
  , depth
  , isAncOrSelf
  , Density (..)
  , threeLeaf
  , uniformD
  , fiveStep
  , laterTie
  , threeLeaf2d
  , fiveLeaf2d
  , piFInternalMasses
  , countPathCase
  , SplitMix
  , mkSplitMix
  , nextWord64
  , uniformBits
  , uniformUnit
  , sampleCounts
  , nodeCounts
  , cnt
  , thresholdInternal
  , condG
  , leavesOf
  , Rule (..)
  , backtrackPath
  , contrib
  , PathResult (..)
  , capFor
  , runCell
  ) where

import Data.Bits (shiftL, shiftR, xor)
import Data.List (foldl')
import qualified Data.Map.Strict as M
import Data.Ratio ((%))
import qualified Data.Set as S
import Data.Word (Word64)

-- * Nodes

-- | A node of the infinite binary tree, as its heap code (root 1; children 2u, 2u+1).
type Code = Integer

-- | The depth: the bit length minus one.
depth :: Code -> Int
depth c0 = go c0 0
  where
    go :: Code -> Int -> Int
    go c !k = if c <= 1 then k else go (c `div` 2) (k + 1)

-- | @a@ is @x@ or an ancestor of @x@.
isAncOrSelf :: Code -> Code -> Bool
isAncOrSelf a x =
  let da = depth a
      dx = depth x
   in da <= dx && x `shiftR` (dx - da) == a

-- * Step densities

-- | A density constant on the leaves of its coarsest constant paving pi_f, given as those leaves with their
-- masses (which sum to 1).
data Density = Density {dName :: String, dLeaves :: [(Code, Rational)]}

-- | Ex-PathInflation's density on [0,1): masses 0.02, 0.03, 0.95 on [0,1/4), [1/4,1/2), [1/2,1).
threeLeaf :: Density
threeLeaf = Density "threeleaf" [(4, 1 % 50), (5, 3 % 100), (3, 19 % 20)]

-- | The uniform density: pi_f is the root.
uniformD :: Density
uniformD = Density "uniform" [(1, 1)]

-- | The five-piece step density of the T4 study: masses 0.05, 0.10, 0.15, 0.30, 0.40 on [0,1/8), [1/8,1/4),
-- [1/4,1/2), [1/2,3/4), [3/4,1).
fiveStep :: Density
fiveStep = Density "fivestep" [(8, 1 % 20), (9, 1 % 10), (5, 3 % 20), (6, 3 % 10), (7, 2 % 5)]

-- | The later-cross tie of Thm-ArcPath's marks: masses 1/2, 3/8, 1/8 on [0,1/2), [1/2,3/4), [3/4,1): the two
-- halves tie at the root, after pi_f.
laterTie :: Density
laterTie = Density "latertie" [(2, 1 % 2), (6, 3 % 8), (7, 1 % 8)]

-- | On the unit square under the first-widest scheme (x cut at odd depths, y at even ones; the left child is the
-- lower half): the left half 0.3, the right half cut in y into 0.5 below and 0.2 above. pi_f's internal nodes are
-- the root and rho R; Prop-CountPath's case (i), m^* = 0.5 < m_* = 0.7.
threeLeaf2d :: Density
threeLeaf2d = Density "threeleaf2d" [(2, 3 % 10), (6, 1 % 2), (7, 1 % 5)]

-- | On the unit square: the left quadrants 0.1 (below) and 0.2 (above), the bottom-right quadrant 0.3, the top-right
-- quadrant cut in x into 0.25 and 0.15. pi_f's internal nodes are the root, rho L, rho R and rho RR; Prop-CountPath's
-- tie, m^* = m_* = 0.3, with one pair in T (the bottom-right quadrant and rho L).
fiveLeaf2d :: Density
fiveLeaf2d = Density "fiveleaf2d" [(4, 1 % 10), (5, 1 % 5), (6, 3 % 10), (14, 1 % 4), (15, 3 % 20)]

-- | The internal nodes of pi_f (the strict ancestors of its leaves) with their masses.
piFInternalMasses :: Density -> [(Code, Rational)]
piFInternalMasses dens =
  M.toList (M.fromListWith (+) [(a, m) | (l, m) <- dLeaves dens, a <- strictAncestors l])
  where
    strictAncestors :: Code -> [Code]
    strictAncestors c = takeWhile (>= 1) (tail (iterate (`div` 2) c))

-- | Prop-CountPath's case: compare m^* (the largest leaf mass of pi_f) with m_* (the smallest mass of an internal
-- node of pi_f). LT is case (i), GT case (ii), EQ the tie (iii). Nothing for the root paving.
countPathCase :: Density -> Maybe Ordering
countPathCase dens = case piFInternalMasses dens of
  [] -> Nothing
  ims -> Just (compare (maximum (map snd (dLeaves dens))) (minimum (map snd ims)))

-- * The sampler: SplitMix64

newtype SplitMix = SplitMix Word64

mkSplitMix :: Word64 -> SplitMix
mkSplitMix = SplitMix

-- | One step of SplitMix64.
nextWord64 :: SplitMix -> (Word64, SplitMix)
nextWord64 (SplitMix s) = (mix s', SplitMix s')
  where
    s' = s + 0x9e3779b97f4a7c15
    mix :: Word64 -> Word64
    mix x0 =
      let x1 = (x0 `xor` (x0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
          x2 = (x1 `xor` (x1 `shiftR` 27)) * 0x94d049bb133111eb
       in x2 `xor` (x2 `shiftR` 31)

-- | A uniform integer in [0, 2^k), 0 <= k <= 64, from the top k bits of one word.
uniformBits :: Int -> SplitMix -> (Integer, SplitMix)
uniformBits k g
  | k <= 0 = (0, g)
  | otherwise = let (w, g') = nextWord64 g in (toInteger (w `shiftR` (64 - k)), g')

-- | A uniform rational in [0,1) on the grid 2^-53.
uniformUnit :: SplitMix -> (Rational, SplitMix)
uniformUnit g = let (w, g') = nextWord64 g in (toInteger (w `shiftR` 11) % (2 ^ (53 :: Int)), g')

-- | The count map of n points of the density, labelled at depth D (every leaf of pi_f no deeper than D).
sampleCounts :: Int -> Density -> Int -> SplitMix -> (M.Map Code Int, SplitMix)
sampleCounts dD dens n0 g0 = go n0 g0 M.empty
  where
    cumul :: [(Code, Rational)]
    cumul = scanl1 (\(_, a) (c, m) -> (c, a + m)) (dLeaves dens)
    pick :: Rational -> Code
    pick u = case dropWhile (\(_, a) -> a <= u) cumul of
      ((c, _) : _) -> c
      [] -> fst (last cumul)
    go :: Int -> SplitMix -> M.Map Code Int -> (M.Map Code Int, SplitMix)
    go k g !m
      | k <= 0 = (m, g)
      | otherwise =
          let (u, g1) = uniformUnit g
              leaf = pick u
              e = dD - depth leaf
              (b, g2) = uniformBits e g1
              lab = (leaf `shiftL` e) + b
           in go (k - 1) g2 (M.insertWith (+) lab 1 m)

-- | The counts #(u) of every node of depth at most D holding a point, from the depth-D count map (the
-- coarsenings of CountMap.coarsen, level by level).
nodeCounts :: Int -> M.Map Code Int -> M.Map Code Int
nodeCounts dD leafCounts = M.unions (levels dD leafCounts)
  where
    levels :: Int -> M.Map Code Int -> [M.Map Code Int]
    levels k m
      | k <= 0 = [m]
      | otherwise = m : levels (k - 1) (M.fromListWith (+) [(c `div` 2, v) | (c, v) <- M.toList m])

-- | #(u), 0 for a node holding no point.
cnt :: M.Map Code Int -> Code -> Int
cnt cs u = M.findWithDefault 0 u cs

-- * The threshold paving

-- | The internal nodes of s*: #(u) > cap and |u| < D.
thresholdInternal :: Int -> Int -> M.Map Code Int -> S.Set Code
thresholdInternal dD cap cs = S.fromList [u | (u, v) <- M.toList cs, v > cap, depth u < dD]

-- | Condition (G): every depth-D cell holds at most cap points.
condG :: Int -> M.Map Code Int -> Bool
condG cap leafCounts = all (<= cap) (M.elems leafCounts)

-- | The leaves of the paving with internal nodes i (ancestor-closed): the root alone, or the children of the
-- internal nodes that are not internal.
leavesOf :: S.Set Code -> S.Set Code
leavesOf i
  | S.null i = S.singleton 1
  | otherwise = S.fromList [c | u <- S.toList i, c <- [2 * u, 2 * u + 1], not (S.member c i)]

-- * The backtrack

-- | The backtrack rule of Phase 4.
data Rule = LeastCount | LeastDifference
  deriving (Eq, Show)

key :: Rule -> M.Map Code Int -> Code -> (Int, Code)
key LeastCount cs u = (cnt cs u, u)
key LeastDifference cs u = (abs (cnt cs (2 * u) - cnt cs (2 * u + 1)), u)

isCherry :: S.Set Code -> Code -> Bool
isCherry i u = S.member u i && not (S.member (2 * u) i) && not (S.member (2 * u + 1) i)

-- | The cherries the backtrack merges, in order, from the paving with internal nodes i0 to the root.
backtrackPath :: Rule -> M.Map Code Int -> S.Set Code -> [Code]
backtrackPath rule cs i0 = go i0 q0
  where
    q0 = S.fromList [key rule cs u | u <- S.toList i0, isCherry i0 u]
    go i q = case S.minView q of
      Nothing -> []
      Just ((_, u), q1) ->
        let i1 = S.delete u i
            p = u `div` 2
            q2 = if u > 1 && isCherry i1 p then S.insert (key rule cs p) q1 else q1
         in u : go i1 q2

-- * The exact L1 error

-- | The integral over the cell of l of |h - f|, h the histogram with count c on l (n points in all), f the
-- density with the leaves ps of pi_f. A leaf of a paving is nested with every leaf of pi_f.
contrib :: Int -> [(Code, Rational)] -> Code -> Int -> Rational
contrib n ps l c =
  case [(p, m) | (p, m) <- ps, isAncOrSelf p l] of
    ((p, m) : _) -> abs (fromIntegral c / nR - m * (1 % (2 ^ (depth l - depth p))))
    [] -> sum [abs (fromIntegral c * (1 % (2 ^ (depth p - depth l))) / nR - m) | (p, m) <- ps, isAncOrSelf l p]
  where
    nR = fromIntegral n :: Rational

-- * One cell of the study

data PathResult = PathResult
  { prCondG :: Bool
  , prSStar :: Int
  , prPathLength :: Int
  , prEndsAtRoot :: Bool
  , prPiFOnPath :: Bool
  , prMBest :: Int
  , prErrBest :: Rational
  , prErrPiF :: Maybe Rational
  }

-- | The count limit ceil(sqrt n).
capFor :: Int -> Int
capFor n = head [c | c <- [max 0 (r - 1) ..], c * c >= n]
  where
    r = floor (sqrt (fromIntegral n :: Double)) :: Int

-- | One run: n points of the density at depth D with the given seed, s* at cap, the backtrack path under the
-- rule, and every state's exact L1 error. The best state is the first of least error from s*, so the finest
-- of equal-error states.
runCell :: Int -> Density -> Rule -> Int -> Word64 -> PathResult
runCell dD dens rule n seed =
  PathResult
    { prCondG = condG cap lc
    , prSStar = S.size l0
    , prPathLength = length merges
    , prEndsAtRoot = fst (last states) == S.singleton 1
    , prPiFOnPath = not (null piFStates)
    , prMBest = S.size bestLs
    , prErrBest = bestE
    , prErrPiF = case piFStates of
        (e : _) -> Just e
        [] -> Nothing
    }
  where
    cap = capFor n
    (lc, _) = sampleCounts dD dens n (mkSplitMix seed)
    cs = nodeCounts dD lc
    i0 = thresholdInternal dD cap cs
    ps = dLeaves dens
    piF = S.fromList (map fst ps)
    l0 = leavesOf i0
    ctb u = contrib n ps u (cnt cs u)
    e0 = sum (map ctb (S.toList l0))
    merges = backtrackPath rule cs i0
    step (ls, e) u =
      ( S.insert u (S.delete (2 * u) (S.delete (2 * u + 1) ls))
      , e - ctb (2 * u) - ctb (2 * u + 1) + ctb u
      )
    states = scanl step (l0, e0) merges
    (bestLs, bestE) = foldl' (\a b -> if snd b < snd a then b else a) (head states) (tail states)
    piFStates = [e | (ls, e) <- states, S.size ls == S.size piF, ls == piF]
