-- SPDX-License-Identifier: Apache-2.0
-- Copyright 2026 The SparkDensityTree Authors
{-
The T4 core's test suite. Three kinds of check:
- laws on labels and on every run: (G) at D = 20, the path ends at the root, it merges each internal node of
  s* once (a tree with k internal nodes has k + 1 leaves), the best state is no worse than pi_f;
- an exact canary: for the uniform density both rules end at the root, which is pi_f, with L1 error exactly 0
  (Rational arithmetic);
- the laws of the T4 study, against the Spark replicates t4-reps (the T4 path study's design note,
  20 runs per cell, threeleaf/fivestep/latertie): the share of runs with pi_f on the path and the mean errors,
  compared as laws, never sample by sample (the samplers differ). Tolerances are wide enough for 20 runs.
Each cell prints one line "T4REF ..." so the run log is the witness record.
Core (L1mdeCore) is checked by the phase-0 vectors of ArithmeticTests.scala, the canaries R2 and wrong-rpUnion, and
its laws on random sparse truncations (seed 20261111): minimalCompletion, the paving union, rpUnion (associativity
tested as a property: the design calls it a conjecture), and the count tables.
-}
module Main (main) where

import Control.Monad (forM, forM_, unless, when)
import Data.Char (ord)
import Data.Either (isLeft, isRight)
import Data.List (foldl', sort, zip4, zip5)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust, isNothing)
import Data.Word (Word64, Word8)
import Data.Ratio (denominator, (%))
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import GHC.Float (castWord64ToDouble)
import L1mdeCore
import L1mdeMerge
import L1mdeNumbers
import L1mdeT4
import L1mdeVector
import Numeric.Natural (Natural)
import System.Exit (exitFailure)
import Text.Printf (printf)

dDepth :: Int
dDepth = 20

reps :: Int
reps = 20

-- | One seed per (density, n, replicate).
seedFor :: Int -> Int -> Int -> Word64
seedFor di n r = fromIntegral (20261111 + 1000003 * di + 31 * n + r)

coreLawTrials :: Int
coreLawTrials = 400

-- | The wrong-rpUnion canary: the paving union with its deepest internal node dropped (one refinement lost).
rpUnionDropOne :: [Code] -> [Code] -> [Code]
rpUnionDropOne t1 t2 = [l | l <- pavingLeaves p, any (`isAncOrSelf` l) (t1 ++ t2)]
  where
    i = internalNodes (pavingUnion (pavingOf t1) (pavingOf t2))
    p = case S.lookupMax i of
      Just u -> maybe rootPaving id (mkPaving (S.delete u i))
      Nothing -> rootPaving

-- | A random sparse truncation: a paving grown by splitting random leaves of depth < 8, each leaf then kept with
-- probability 1/2.
randomSparse :: SplitMix -> ([Code], SplitMix)
randomSparse g0 = keep leaves g1 []
  where
    (k, g') = uniformBits 4 g0
    (leaves, g1) = grow (fromInteger k) [1] g'
    grow :: Int -> [Code] -> SplitMix -> ([Code], SplitMix)
    grow 0 ls g = (ls, g)
    grow s ls g =
      let open = [l | l <- ls, depth l < 8]
       in if null open
            then (ls, g)
            else
              let (w, g2) = nextWord64 g
                  l = open !! fromIntegral (w `mod` fromIntegral (length open))
               in grow (s - 1) (concatMap (\x -> if x == l then [2 * x, 2 * x + 1] else [x]) ls) g2
    keep [] g acc = (reverse acc, g)
    keep (l : ls) g acc = let (b, g2) = uniformBits 1 g in keep ls g2 (if b == 1 then l : acc else acc)

-- | A random list of labels (depth 1 to 8, repeats likely) for the count-table laws.
randomLabels :: SplitMix -> ([Code], SplitMix)
randomLabels g0 = go (fromInteger n) g1 []
  where
    (n, g1) = uniformBits 5 g0
    go :: Int -> SplitMix -> [Code] -> ([Code], SplitMix)
    go 0 g acc = (acc, g)
    go s g acc =
      let (d, g2) = uniformBits 3 g
          (x, g3) = uniformBits (fromInteger d + 1) g2
       in go (s - 1) g3 ((2 ^ (d + 1)) + x : acc)

-- | The trials of the Core laws: three sparse truncations and two label lists each.
coreTrials :: SplitMix -> Int -> [([Code], [Code], [Code], [Code], [Code])]
coreTrials _ 0 = []
coreTrials g n =
  let (a, g1) = randomSparse g
      (b, g2) = randomSparse g1
      (c, g3) = randomSparse g2
      (xs, g4) = randomLabels g3
      (ys, g5) = randomLabels g4
   in (a, b, c, xs, ys) : coreTrials g5 (n - 1)

mergeLawTrials :: Int
mergeLawTrials = 600

-- | A draw in [0, m) for m >= 1.
uniformBelow :: Int -> SplitMix -> (Int, SplitMix)
uniformBelow m g = let (w, g') = nextWord64 g in (fromIntegral (w `mod` fromIntegral m), g')

-- | The merge trials, as MergeWalkSpec draws them: cap in [1, 30]; distinct depth-8 cells (1 to 60 of them) with
-- counts in [1, cap], the stored labels under (G), in left-right order; 1 to 6 runs cut at random places (empty runs
-- included); a depth limit in [0, 8]; an odd multiplier for the map of the depth-delta ancestor to a partition.
mergeTrials :: SplitMix -> Int -> [(Integer, [Atom], [Int], Int, Integer)]
mergeTrials _ 0 = []
mergeTrials g0 n =
  let (capI, g1) = uniformBelow 30 g0
      cap = toInteger capI + 1
      (mI, g2) = uniformBelow 60 g1
      (codes, g3) = draws (4 * (mI + 1)) g2 []
      cs = take (mI + 1) (nubOrd codes)
      (counts, g4) = countDraws cap (length cs) g3 []
      cells = byLeftEnd (zip cs counts)
      (pI, g5) = uniformBelow 6 g4
      (inner, g6) = cutDraws pI (length cells + 1) g5 []
      cuts = [0] ++ sort inner ++ [length cells]
      (delta, g7) = uniformBelow 9 g6
      (hI, g8) = uniformBelow 1000003 g7
   in (cap, cells, cuts, delta, 2 * toInteger hI + 1) : mergeTrials g8 (n - 1)
  where
    draws :: Int -> SplitMix -> [Code] -> ([Code], SplitMix)
    draws 0 g acc = (reverse acc, g)
    draws k g acc = let (x, g') = uniformBelow 256 g in draws (k - 1) g' (256 + toInteger x : acc)
    countDraws :: Integer -> Int -> SplitMix -> [Integer] -> ([Integer], SplitMix)
    countDraws _ 0 g acc = (reverse acc, g)
    countDraws cap k g acc = let (x, g') = uniformBelow (fromInteger cap) g in countDraws cap (k - 1) g' (toInteger x + 1 : acc)
    cutDraws :: Int -> Int -> SplitMix -> [Int] -> ([Int], SplitMix)
    cutDraws 0 _ g acc = (acc, g)
    cutDraws k m g acc = let (x, g') = uniformBelow m g in cutDraws (k - 1) m g' (x : acc)
    nubOrd = go S.empty
      where
        go _ [] = []
        go s (x : xs)
          | S.member x s = go s xs
          | otherwise = x : go (S.insert x s) xs

depthLawTrials :: Int
depthLawTrials = 300

-- | The finest depth M of the Lem-Depth trials.
finestDepth :: Int
finestDepth = 16

-- | The Lem-Depth trials, rebuilt from the monograph's description of the review's rev10_depth check: cap in [1, 10];
-- 1 to 200 points labelled at depth M; half the trials draw the points from a pool of 1 to 20 cells, so coincident
-- points are frequent.
depthTrials :: SplitMix -> Int -> [(Int, [Code])]
depthTrials _ 0 = []
depthTrials g0 k =
  let (capI, g1) = uniformBelow 10 g0
      (nI, g2) = uniformBelow 200 g1
      (coin, g3) = uniformBelow 2 g2
      (poolI, g4) = uniformBelow 20 g3
      (pool, g5) = drawCodes (poolI + 1) g4 []
      (pts, g6) = if coin == 1 then pickFrom pool (nI + 1) g5 [] else drawCodes (nI + 1) g5 []
   in (capI + 1, pts) : depthTrials g6 (k - 1)
  where
    drawCodes :: Int -> SplitMix -> [Code] -> ([Code], SplitMix)
    drawCodes 0 g acc = (acc, g)
    drawCodes m g acc = let (x, g') = uniformBits finestDepth g in drawCodes (m - 1) g' (2 ^ finestDepth + x : acc)
    pickFrom :: [Code] -> Int -> SplitMix -> [Code] -> ([Code], SplitMix)
    pickFrom pool m g acc
      | m == 0 = (acc, g)
      | otherwise = let (i, g') = uniformBelow (length pool) g in pickFrom pool (m - 1) g' (pool !! i : acc)

-- | k draws of a generator.
listOf :: Int -> (SplitMix -> (a, SplitMix)) -> SplitMix -> ([a], SplitMix)
listOf k f g
  | k <= 0 = ([], g)
  | otherwise = let (x, g1) = f g; (xs, g2) = listOf (k - 1) f g1 in (x : xs, g2)

-- | The characters of the generated strings: the two escaped ASCII ones, controls, DEL, non-ASCII in the BMP
-- (U+FFFF included) and one astral character (a surrogate pair when written).
textPool :: String
textPool = "az09 \"\\/" ++ ['\t', '\n', '\0', '\127', '\233', '\955', '\65535', '\119096']

randomText :: SplitMix -> (String, SplitMix)
randomText g = let (n, g1) = uniformBelow 7 g; (is, g2) = listOf n (uniformBelow (length textPool)) g1 in (map (textPool !!) is, g2)

-- | A random value of depth at most d: every constructor, integers over the whole safe range, keys deduplicated.
randomJValue :: Int -> SplitMix -> (JValue, SplitMix)
randomJValue d g0 =
  let (tag, g1) = uniformBelow (if d <= 0 then 4 else 6) g0
   in case tag of
        0 -> (JNull, g1)
        1 -> let (b, g2) = uniformBelow 2 g1 in (JBool (b == 1), g2)
        2 ->
          let (x, g2) = nextWord64 g1
              bound = 2 ^ (53 :: Int) - 1
              n = toInteger x `mod` (2 * bound + 1) - bound
           in (either (const JNull) JNum (mkSafeInt n), g2)
        3 -> let (s, g2) = randomText g1 in (either (const JNull) JStr (mkJText s), g2)
        4 -> let (k, g2) = uniformBelow 4 g1; (xs, g3) = listOf k (randomJValue (d - 1)) g2 in (JArr xs, g3)
        _ ->
          let (k, g2) = uniformBelow 4 g1
              pairOf g = let (s, ga) = randomText g; (v, gb) = randomJValue (d - 1) ga in ((s, v), gb)
              (kvs, g3) = listOf k pairOf g2
              firsts = M.toList (M.fromListWith (\_ old -> old) kvs)
           in (either (const JNull) JObj (mkFields [(t, v) | (s, v) <- firsts, Right t <- [mkJText s]]), g3)

jsonTrials :: SplitMix -> Int -> [JValue]
jsonTrials g n
  | n <= 0 = []
  | otherwise = let (v, g') = randomJValue 4 g in v : jsonTrials g' (n - 1)

-- | A dyadic m 2^k with |m| <= 2^20 and k in [-30, 10].
randomDyadic :: SplitMix -> (Dyadic, SplitMix)
randomDyadic g =
  let (m, g1) = uniformBelow (2 ^ (21 :: Int)) g
      (k, g2) = uniformBelow 41 g1
   in (mkDyadic (toInteger m - 2 ^ (20 :: Int)) (toInteger k - 30), g2)

-- | One L0 trial: four dyadics (two hulls, or points), a fraction r < 2^40, a depth in [0, 40], a p in [1, 70].
data L0Trial = L0Trial Dyadic Dyadic Dyadic Dyadic Integer Natural Natural

l0Trials :: SplitMix -> Int -> [L0Trial]
l0Trials g n
  | n <= 0 = []
  | otherwise =
      let (x, g1) = randomDyadic g
          (y, g2) = randomDyadic g1
          (z, g3) = randomDyadic g2
          (w, g4) = randomDyadic g3
          (r, g5) = uniformBits 40 g4
          (dd, g6) = uniformBelow 41 g5
          (pp, g7) = uniformBelow 70 g6
       in L0Trial x y z w r (fromIntegral dd) (fromIntegral pp + 1) : l0Trials g7 (n - 1)

-- | The heap code of x's depth-D cell by exact midpoint descent on the box's own intervals: an independent
-- reference for labelAt (no cell index, no exponent; the widest interval first, ties to the lowest axis).
descentLabel :: [(Dyadic, Dyadic)] -> Natural -> [Dyadic] -> Natural
descentLabel ivs0 d0 x = go ivs0 d0 1
  where
    go :: [(Dyadic, Dyadic)] -> Natural -> Natural -> Natural
    go _ 0 v = v
    go ivs d v =
      let widths = [subD hi lo | (lo, hi) <- ivs]
          j = snd (foldl1 (\b c -> if fst c > fst b then c else b) (zip widths [0 :: Int ..]))
          (lo, hi) = ivs !! j
          mid = mulPow2 (addD lo hi) (-1)
          right = (x !! j) >= mid
          ivs' = [if i == j then (if right then (mid, hi) else (lo, mid)) else iv | (i, iv) <- zip [0 ..] ivs]
       in go ivs' (d - 1) (2 * v + (if right then 1 else 0))

-- | The box's intervals [a_j, a_j + 2^(k_j)).
boxIntervals :: RootBox -> [(Dyadic, Dyadic)]
boxIntervals rb = zipWith (\a k -> (a, addD a (mkDyadic 1 k))) (rbCorners rb) (rbExponents rb)

-- | The closures of two boxes meet: on every axis a_j <= b_j + 2^(l_j) and b_j <= a_j + 2^(k_j), in exact dyadics.
closuresMeet :: RootBox -> RootBox -> Bool
closuresMeet b1 b2 =
  and
    [ a <= addD b (mkDyadic 1 l) && b <= addD a (mkDyadic 1 k)
    | ((a, k), (b, l)) <- zip (zip (rbCorners b1) (rbExponents b1)) (zip (rbCorners b2) (rbExponents b2))
    ]

-- | Lem-RootBoxC (iii): the label on C_(K+n) of the cell with label v of depth >= d on C_K: n rounds of d turns
-- inserted after v's first d turns, each toward the origin on its axis (left where the first round went right, the
-- cell at or above 0; right where it went left, the cell below 0).
insertRounds :: Int -> Int -> HeapCode -> HeapCode
insertRounds d n v = foldl' childCode rootCode (front ++ concat (replicate n (map not front)) ++ drop d ts)
  where
    ts = codeTurns v
    front = take d ts

-- | Every vector over vs with one coordinate per element of the second list, the first coordinate varying slowest.
vectorsOver :: [Integer] -> [a] -> [[Integer]]
vectorsOver _ [] = [[]]
vectorsOver vs (_ : rest) = [v : more | v <- vs, more <- vectorsOver vs rest]

-- | n_i(D) by the exact midpoint descent: how often each axis is halved in D steps, the widest interval first, ties
-- to the lowest axis. It reads the widths, not the exponents: an independent reference for axisCounts.
descentCounts :: [(Dyadic, Dyadic)] -> Natural -> [Natural]
descentCounts ivs0 = go [subD hi lo | (lo, hi) <- ivs0] (map (const 0) ivs0)
  where
    go :: [Dyadic] -> [Natural] -> Natural -> [Natural]
    go _ ns 0 = ns
    go ws ns d = case zip ws [0 :: Int ..] of
      [] -> ns
      z : zs ->
        let j = snd (foldl' (\b c -> if fst c > fst b then c else b) z zs)
         in go [if i == j then mulPow2 w (-1) else w | (i, w) <- zip [0 ..] ws] [if i == j then n + 1 else n | (i, n) <- zip [0 ..] ns] (d - 1)

-- | The least integer e with 2^e > w, for w > 0, by search on exact rationals (no bit length).
leastExpAbove :: Rational -> Integer
leastExpAbove w = go 0
  where
    go e
      | 2 ^^ e > w = if 2 ^^ (e - 1) > w then go (e - 1) else e
      | otherwise = go (e + 1)

-- | Dfn-RootBoxR read off the book on exact rationals, independently of rootBoxHull: e_j the least integer with
-- 2^(e_j) > w_j (by search), or on a zero width the exponent of the ulp of m_j (About R); for R+ (Rmk-Bursts)
-- max(e_j, 0); a_j = 2^(e_j) floor(m_j / 2^(e_j)); the side 2^(e_j), doubled exactly when M_j >= a_j + 2^(e_j). An
-- inverted hull is refused before any search.
dfnRootBoxR :: Bool -> [(Dyadic, Dyadic)] -> Either NumRefusal RootBox
dfnRootBoxR unitFloor hull = do
  axes <- traverse axis (zip [0 ..] hull)
  mkRootBox (map fst axes) (map snd axes)
  where
    q = dyadicToRational
    axis (j, (lo, hi)) = do
      e0 <-
        if q hi < q lo
          then Left (HullInverted j)
          else if hi == lo then ulpExp lo else Right (leastExpAbove (q hi - q lo))
      let e = if unitFloor then max e0 0 else e0
          a = mkDyadic (floor (q lo / 2 ^^ e)) e
      Right (a, if q hi >= q a + 2 ^^ e then e + 1 else e)

-- | Lem-RootBoxR (i), (ii) on one box: the hull inside R, a_j >= m_j - 2 w_j, a_j + s_j <= m_j + 4 w_j, a_j a multiple
-- of s_j / 2; a zero width: a_j = m_j, the side its ulp (About R).
lemRootBoxROk :: [(Dyadic, Dyadic)] -> RootBox -> Bool
lemRootBoxROk hulls rb =
  length hulls == length (rbCorners rb)
    && and
      [ if lo == hi
          then a == lo && Right k == ulpExp lo
          else lo >= a && hi < addD a side
            && q a >= q lo - 2 * q wd && q (addD a side) <= q lo + 4 * q wd
            && denominator (q a / q (mkDyadic 1 (k - 1))) == 1
      | ((lo, hi), a, k) <- zip3 hulls (rbCorners rb) (rbExponents rb)
      , let side = mkDyadic 1 k
      , let wd = subD hi lo
      ]
  where
    q = dyadicToRational

-- | R+ (Rmk-Bursts) against R: every exponent >= 0, the hull inside, equal to R on an axis where R's side is >= 2.
rPlusOk :: [(Dyadic, Dyadic)] -> RootBox -> RootBox -> Bool
rPlusOk hulls rb rp =
  and
    [ kp >= 0 && lo >= ap && hi < addD ap (mkDyadic 1 kp) && (k < 1 || (ap, kp) == (a, k))
    | ((lo, hi), a, k, ap, kp) <- zip5 hulls (rbCorners rb) (rbExponents rb) (rbCorners rp) (rbExponents rp)
    ]

-- | Hulls beside l0Hulls: subnormals, large and far coordinates, and three axes with one of zero width. The laws run on
-- them, and root-box.json carries them after its earlier cases (the Fable's finding 5 (iii)).
l0EdgeHulls :: [[(Dyadic, Dyadic)]]
l0EdgeHulls =
  [ [(d 1 (-1074), d 5 (-1074))] -- subnormals: w = 2^-1072
  , [(d 0 0, d 1 (-1074))] -- from 0 to the least subnormal
  , [(d 1 (-1074), d 1 (-1074))] -- a zero width at the least subnormal: the ulp 2^-1074
  , [(d 1 1000, d 3 1001)] -- large
  , [(d (-3) 900, d 1 (-20))] -- far below 0 to just above it
  , [(d 1 0, d 3 0), (d (-1) 2, d 0 0), (d 5 (-3), d 5 (-3))] -- three axes, the last of zero width
  ]
  where
    d = mkDyadic

-- | The vector files committed under vectors/ (vectors/README.md, its committed sets). The guard FAILs when one of
-- them is missing from the run (a run without the overlay, or from another working directory) instead of skipping it.
committedVectors :: [String]
committedVectors =
  ["L0/cell-index.json", "L0/cell.json", "L0/double.json", "L0/label.json", "L0/neighbour.json", "L0/numbers.json", "L0/root-box.json"]

-- | The guard's reading of one verdict: Nothing for a pass or a file not yet committed, else its FAIL line. The
-- Differs line keeps its text: the build tooling's regenerate path matches it.
guardFailure :: Bool -> String -> Verdict -> Maybe String
guardFailure committed path v = case v of
  Same -> Nothing
  Missing
    | committed -> Just ("the committed vector " ++ path ++ " is missing from the run: overlay vectors/ into the build directory (vectors/README.md)")
    | otherwise -> Nothing
  Unreadable why -> Just ("the vector " ++ path ++ " could not be read: " ++ why)
  Differs why -> Just ("the committed vector " ++ path ++ " equals the Haskell's: " ++ why)

-- | The vector files this suite writes; each is verified against its committed copy, then printed in the frame.
vectorFiles :: Either VecRefusal [VectorFile]
vectorFiles =
  sequence
    [ l0File
        "root-box"
        "Dfn-RootBoxR with About R (a zero width), R+ of Rmk-Bursts, Dfn-RootBoxC with the encoding's A (Rmk-RootChoice)"
        "L1mdeNumbers.rootBoxR, rootBoxRPlus, rootCentred"
        "ExactRootBox.rootOf (R, Rplus, centred: subBox(A), K, |A|)"
        [("hulls", l0VecSeed)]
        ["output.A", "output.K", "output.box", "output.cube", "refusal.kind"]
        rootBoxCases
    , l0File
        "cell-index"
        "Lem-CellIndex: the index floor((x - a) 2^(p - k)) and its display"
        "L1mdeNumbers.cellIndex, cellIndexMod"
        "L0Exact: L0.cellIndex, L0.cellIndexMod, over ExactLabeller's Dyadic.floorScaled (L0VectorsSpec reads this file)"
        [("hulls", l0VecSeed), ("fractions", l0VecSeed + 1), ("deep", l0VecSeed + 6)]
        ["output.display", "output.index", "refusal.kind"]
        cellIndexCases
    , l0File
        "label"
        "Lem-RootBoxR (iii), Lem-RootBoxC (ii), Lem-CellIndex: the heap code of a point's depth-D cell"
        "L1mdeNumbers.labelAt"
        "ExactRootBox.label / labeller, through L0.labelAt, which takes doubles only: every point here is a double (vectors/README.md, the domains)"
        [("hulls", l0VecSeed), ("fractions", l0VecSeed + 2), ("deep", l0VecSeed + 7)]
        ["output.label", "refusal.kind"]
        labelCases
    , l0File
        "numbers"
        "the dyadics m 2^k (one canonical form), the ulp of a double (About R), heap codes' common ancestor"
        "L1mdeNumbers.ulpExp, addD, subD, mulD, mulPow2, floorD, compare, rationalToDyadic, commonAncestor"
        "Dyadic (exact arithmetic), java.lang.Math.ulp, ExactRootBox.commonAncestor"
        [("dyadics", l0VecSeed + 4)]
        ["output.add", "output.ancestor", "output.cmp", "output.dyadic", "output.floorX", "output.mul", "output.mulPow2X3", "output.sub", "output.ulpExp", "refusal.kind"]
        numbersCases
    , l0File
        "neighbour"
        "Prop-NeighbourLabels (ii), (iii): the grid coordinates of a label, their inverse, the neighbour labels"
        "L1mdeNumbers.axisCounts, labelCoords, coordsLabel, neighbourLabels"
        "L0Exact: L0.axisCounts, labelCoords, coordsLabel, neighbourLabels (L0VectorsSpec reads this file)"
        [("hulls", l0VecSeed), ("labels", l0VecSeed + 5)]
        ["output.axisCounts", "output.coords", "output.label", "output.neighbours", "refusal.kind"]
        neighbourCases
    , l0File
        "double"
        "IEEE 754 binary64: a double's bit pattern as its dyadic (every finite double is one); an infinity or a NaN refused"
        "L1mdeNumbers.doubleFromBits"
        "L0Exact: L0.doubleFromBits (refusals BadBits, NotFinite), over ExactLabel's Dyadic.of on java.lang.Double.longBitsToDouble (L0VectorsSpec reads this file)"
        [("bits", l0VecSeed + 8)]
        ["output.dyadic", "refusal.kind"]
        doubleCases
    , l0File
        "cell"
        "the regular scheme on a root box: a cell's box, depth and turns; inRoot, half-open (an upper face outside); the ancestry of heap codes"
        "L1mdeNumbers.cellBox, codeDepth, codeTurns, inRoot, isAncestorOrSelf"
        "ExactRootBox.subBox (cellBox); L0Exact: Heap.depth (codeDepth), L0.codeTurns, L0.inRoot, L0.isAncestorOrSelf (L0VectorsSpec reads this file)"
        [("hulls", l0VecSeed), ("labels", l0VecSeed + 9)]
        ["output.ancestorOrSelf", "output.cell", "output.depth", "output.inRoot", "output.turns"]
        cellCases
    ]

-- L0's shared vectors (leg 3) -----------------------------------------------------------

l0VecSeed :: Integer
l0VecSeed = 20261208

strJ :: String -> Either VecRefusal JValue
strJ s = JStr <$> mkJText s

numJ :: Integer -> Either VecRefusal JValue
numJ n = JNum <$> mkSafeInt n

-- | A refusal as an output: its constructor and its rendering.
refusalJ :: NumRefusal -> Either VecRefusal JValue
refusalJ r = objJ [("detail", strJ (renderNumRefusal r)), ("kind", strJ (takeWhile (/= ' ') (show r)))]

-- | One case: its id, its input, and its output or its refusal.
caseJ :: String -> Either VecRefusal JValue -> Either NumRefusal (Either VecRefusal JValue) -> Either VecRefusal JValue
caseJ cid input result = objJ (("id", strJ cid) : ("input", input) : outcome)
  where
    outcome = case result of
      Left r -> [("refusal", refusalJ r)]
      Right out -> [("output", out)]

-- | A vector file of level L0 (vectors/README.md). Its provenance names every seed its cases were drawn from (seed,
-- the hulls' one, is kept beside them for the readers of the first files).
l0File :: String -> String -> String -> String -> [(String, Integer)] -> [String] -> [Either VecRefusal JValue] -> Either VecRefusal VectorFile
l0File name maths haskell scala seeds exact cases = do
  path <- mkRelPath ("L0/" ++ name ++ ".json")
  v <-
    objJ
      [ ("cases", JArr <$> sequence cases)
      , ("close", Right (JArr []))
      , ("exact", JArr <$> traverse strJ exact)
      , ("format", strJ "l1mde-vectors/1")
      , ("level", strJ "L0")
      , ("name", strJ name)
      , ( "provenance"
        , objJ
            [ ("generator", strJ "SplitMix64 (L1mdeT4.mkSplitMix): Spec.hs randomDyadic, uniformBits 40")
            , ("seed", numJ l0VecSeed)
            , ("seeds", objJ [(k, numJ s) | (k, s) <- seeds])
            ]
        )
      , ("reference", objJ [("haskell", strJ haskell), ("maths", strJ maths), ("scala", strJ scala)])
      ]
  Right (VectorFile path v)

hullJ :: [(Dyadic, Dyadic)] -> Either VecRefusal JValue
hullJ h = JArr <$> traverse (\(lo, hi) -> JArr <$> traverse dyadicJ [lo, hi]) h

pointJ :: [Dyadic] -> Either VecRefusal JValue
pointJ pt = JArr <$> traverse dyadicJ pt

-- | Every coordinate is a finite double (the Scala reads doubles).
allDoubles :: [Dyadic] -> Bool
allDoubles = all (isRight . ulpExp)

-- | The hulls of L0's vectors: edge cases first, then generated ones with two axes.
l0Hulls :: [[(Dyadic, Dyadic)]]
l0Hulls = edge ++ gen (mkSplitMix (fromInteger l0VecSeed)) 12
  where
    d = mkDyadic
    edge =
      [ [(d 0 0, d 0 0)] -- a zero width at 0: the ulp 2^-1074
      , [(d 1 0, d 1 0), (d (-3) (-2), d 5 1)] -- a zero width at 1: the ulp 2^-52
      , [(d (-1) 0, d (-1) (-60))] -- About R's example: m = -1, M = -2^-60
      , [(d (-5) 0, d 7 0), (d 3 (-4), d 3 (-3))] -- across 0, and a narrow axis
      , [(d 1 60, d 3 60), (d (-1) 61, d 1 59)] -- far from 0
      , [(d 1 (-1), d 3 (-2))] -- a width below the unit
      ]
    gen g n
      | n <= (0 :: Int) = []
      | otherwise =
          let (x, g1) = randomDyadic g
              (y, g2) = randomDyadic g1
              (z, g3) = randomDyadic g2
              (w, g4) = randomDyadic g3
           in [(min x y, max x y), (min z w, max z w)] : gen g4 (n - 1)

-- | 40-bit fractions, from the seed after l0VecSeed.
fracStream :: Integer -> [Integer]
fracStream s = go (mkSplitMix (fromInteger s))
  where
    go g = let (r, g') = uniformBits 40 g in r : go g'

-- | The three root rules on every hull, then the refused ones: an inverted hull, no axis, and a zero width at a
-- number that is no double (no ulp: NotADouble for R and R+). Then, appended so the earlier ids stay: the hull
-- [(2^53 + 1, 2^53 + 3)] of nonzero width and no double (R and R+ refuse it, as the Scala does; the centred root
-- answers on both sides: vectors/README.md, the domains), and l0EdgeHulls.
rootBoxCases :: [Either VecRefusal JValue]
rootBoxCases =
  [ caseJ (kind ++ "-" ++ show i) (objJ [("hull", hullJ h), ("kind", strJ kind)]) (out h)
  | (i, h) <-
      zip
        [0 :: Int ..]
        ( l0Hulls
            ++ [[(mkDyadic 1 0, mkDyadic 0 0)], [], [(notADouble, notADouble)]]
            ++ [[(notADouble, mkDyadic (2 ^ (53 :: Int) + 3) 0)]]
            ++ l0EdgeHulls
        )
  , (kind, out) <- [("R", boxOut . rootBoxR), ("Rplus", boxOut . rootBoxRPlus), ("centred", centOut . rootCentred)]
  ]
  where
    boxOut = fmap (\rb -> objJ [("box", rootBoxJ rb)])
    centOut = fmap (\(kK, ck, a, ab) -> objJ [("A", heapCodeJ a), ("K", integerJ kK), ("box", rootBoxJ ab), ("cube", rootBoxJ ck)])
    notADouble = mkDyadic (2 ^ (53 :: Int) + 1) 0 -- 54 significant bits

-- | Lem-CellIndex on each axis of each R and R+ box: a point inside at four bisection counts (p <= 62, the Scala's
-- 64-bit bound) and the excluded upper end a + 2^k (refused); points that are no double are left out. Then, appended
-- so the earlier ids stay: x = a on every axis (the zero widths' only double inside), and on the first three axes
-- p = 0 (NeedOneBisection) and a corner a + 2^(k - 8) off the grid of 2^(k - 7) (UnalignedCorner). Then, past the
-- Scala's 64-bit route (its BigInt one): on the first eight axes a point inside at p = 63, 64 and 100 (seed
-- l0VecSeed + 6). Then cellIndex ALONE (input only = "index", output {index}) at p = 0, x = a, on the first three
-- axes: the combined cases refuse at p = 0 through cellIndexMod, which left cellIndex's own p = 0 answer
-- unpinned.
cellIndexCases :: [Either VecRefusal JValue]
cellIndexCases =
  [ caseJ ("ci-" ++ show i) (objJ [("a", dyadicJ a), ("k", integerJ k), ("p", numJ (toInteger p)), ("x", dyadicJ x)]) (out a k p x)
  | (i, (a, k, p, x)) <- zip [0 :: Int ..] combined
  ]
    ++ [ caseJ ("ci-" ++ show i) (objJ [("a", dyadicJ a), ("k", integerJ k), ("only", strJ "index"), ("p", numJ 0), ("x", dyadicJ a)]) (indexOnly a k)
       | (i, (a, k)) <- zip [length combined ..] [ax | ax@(a, _) <- take 3 axes, allDoubles [a]]
       ]
  where
    combined = inputs ++ edges ++ deep
    indexOnly a k = (\i -> objJ [("index", integerJ i)]) <$> cellIndex a k 0 a
    axes = [(a, k) | h <- l0Hulls, Right rb <- [rootBoxR h, rootBoxRPlus h], (a, k) <- zip (rbCorners rb) (rbExponents rb)]
    inputs =
      [ c
      | ((a, k), r) <- zip axes (fracStream (l0VecSeed + 1))
      , c@(_, _, _, x) <- [(a, k, p, addD a (mkDyadic r (k - 40))) | p <- [1, 7, 30, 62]] ++ [(a, k, 5, addD a (mkDyadic 1 k))]
      , allDoubles [x]
      ]
    edges =
      [c | (a, k) <- axes, c@(_, _, _, x) <- [(a, k, 7, a)], allDoubles [x]]
        ++ [ c
           | (a, k) <- take 3 axes
           , let off = addD a (mkDyadic 1 (k - 8))
           , c@(a', _, _, x) <- [(a, k, 0, a), (off, k, 7, off)]
           , allDoubles [a', x]
           ]
    deep =
      [ c
      | ((a, k), r) <- zip (take 8 axes) (fracStream (l0VecSeed + 6))
      , c@(_, _, _, x) <- [(a, k, p, addD a (mkDyadic r (k - 40))) | p <- [63, 64, 100]]
      , allDoubles [x]
      ]
    out a k p x = do
      i <- cellIndex a k p x
      dsp <- cellIndexMod a k p x
      Right (objJ [("display", integerJ dsp), ("index", integerJ i)])

-- | labelAt on each R, R+ and centred root (A's box): a point inside at depths 0, 9 and 40, and the excluded upper
-- corner (refused); points that are no double are left out. Then, appended so the earlier ids stay: the lower corner
-- at depth 9 (the zero widths' only double inside), and on the first three boxes a point with an axis missing
-- (AxesMismatch). Then, past 64 bits: on the first eight boxes a point inside at depth 100 (seed l0VecSeed + 7).
labelCases :: [Either VecRefusal JValue]
labelCases =
  [ caseJ ("lab-" ++ show i) (objJ [("box", rootBoxJ rb), ("depth", numJ (toInteger dD)), ("point", pointJ pt)]) (out rb dD pt)
  | (i, (rb, dD, pt)) <- zip [0 :: Int ..] (inputs ++ edges ++ deep)
  ]
  where
    boxes = [rb | h <- l0Hulls, Right rb <- [rootBoxR h, rootBoxRPlus h, (\(_, _, _, ab) -> ab) <$> rootCentred h]]
    inside rb rs = [addD a (mkDyadic r (k - 40)) | (a, k, r) <- zip3 (rbCorners rb) (rbExponents rb) rs]
    upper rb = [addD a (mkDyadic 1 k) | (a, k) <- zip (rbCorners rb) (rbExponents rb)]
    slices xs = take 2 xs : slices (drop 2 xs)
    inputs =
      [ c
      | (rb, rs) <- zip boxes (slices (fracStream (l0VecSeed + 2)))
      , c@(_, _, pt) <- [(rb, dD, inside rb rs) | dD <- [0, 9, 40]] ++ [(rb, 3, upper rb)]
      , allDoubles pt
      ]
    edges =
      [(rb, 9, rbCorners rb) | rb <- boxes, allDoubles (rbCorners rb)]
        ++ [(rb, 3, drop 1 (rbCorners rb)) | rb <- take 3 boxes]
    deep = [(rb, 100, pt) | (rb, rs) <- zip (take 8 boxes) (slices (fracStream (l0VecSeed + 7))), let pt = inside rb rs, allDoubles pt]
    out rb dD pt = (\v -> objJ [("label", heapCodeJ v)]) <$> labelAt rb dD pt

-- | The dyadics of a seed's stream (randomDyadic).
dyadicStream :: Integer -> [Dyadic]
dyadicStream s = go (mkSplitMix (fromInteger s))
  where
    go g = let (x, g') = randomDyadic g in x : go g'

-- | ulpExp, the dyadic operations, rationalToDyadic and commonAncestor, on edge values and 24 generated dyadics (seed
-- l0VecSeed + 4); refusals as outputs (NotADouble, DepthMismatch; a rational that is no dyadic gives null).
numbersCases :: [Either VecRefusal JValue]
numbersCases = ulps ++ ariths ++ rats ++ ancs
  where
    d = mkDyadic
    gen = take 24 (dyadicStream (l0VecSeed + 4))
    edgeUlps =
      [ d 0 0, d 1 (-1074), d 1 (-1022), d (2 ^ (52 :: Int) - 1) (-1074), d 1 0, d 3 0, d (2 ^ (53 :: Int) - 1) 971
      , d (-5) (-3), d 1 (-1075), d 1 1024, d (2 ^ (53 :: Int) + 1) 0
      ]
    ulps =
      [ caseJ ("ulp-" ++ show i) (objJ [("x", dyadicJ x)]) ((\e -> objJ [("ulpExp", integerJ e)]) <$> ulpExp x)
      | (i, x) <- zip [0 :: Int ..] (edgeUlps ++ gen)
      ]
    ariths =
      [ caseJ
          ("arith-" ++ show i)
          (objJ [("x", dyadicJ x), ("y", dyadicJ y)])
          ( Right
              ( objJ
                  [ ("add", dyadicJ (addD x y))
                  , ("cmp", strJ (show (compare x y)))
                  , ("floorX", integerJ (floorD x))
                  , ("mul", dyadicJ (mulD x y))
                  , ("mulPow2X3", dyadicJ (mulPow2 x 3))
                  , ("sub", dyadicJ (subD x y))
                  ]
              )
          )
      | (i, (x, y)) <- zip [0 :: Int ..] ([(d 0 0, d 0 0), (d (-3) (-1), d 3 (-1)), (d 7 (-2), d (-1) 0)] ++ zip gen (drop 1 gen ++ take 1 gen))
      ]
    rats =
      [ caseJ
          ("rat-" ++ show i)
          (objJ [("den", integerJ den), ("num", integerJ num)])
          (Right (objJ [("dyadic", maybe (Right JNull) dyadicJ (rationalToDyadic (num % den)))]))
      | (i, (num, den)) <- zip [0 :: Int ..] [(3, 8), (-5, 1), (0, 1), (1, 3), (7, 12), (-9, 1024), (2 ^ (70 :: Int) + 1, 2 ^ (65 :: Int))]
      ]
    ancs =
      [ caseJ ("anc-" ++ show i) (objJ [("a", heapCodeJ a), ("b", heapCodeJ b)]) ((\c -> objJ [("ancestor", heapCodeJ c)]) <$> commonAncestor a b)
      | (i, (a, b)) <-
          zip
            [0 :: Int ..]
            [ (u, v)
            | (m, n) <- [(8, 15), (9, 9), (1, 1), (40, 47), (1024, 1535), (5, 12), (2 ^ (40 :: Int), 2 ^ (41 :: Int) - 1)]
            , Right u <- [mkHeapCode m]
            , Right v <- [mkHeapCode n]
            ]
      ]

-- | Prop-NeighbourLabels (ii), (iii) on R of four generated hulls and on two cubes C_K (two and three axes): for a label
-- at depths 3, 6 and 9 (drawn from seed l0VecSeed + 5), its axisCounts, grid coordinates and neighbour labels (in
-- the order of e); and coordsLabel back, with a coordinate off the grid (OffGrid) and an axis missing (AxesMismatch).
neighbourCases :: [Either VecRefusal JValue]
neighbourCases = forward ++ backward
  where
    d = mkDyadic
    cubePts =
      [ [[d (-3) 0, d 5 (-1)], [d 2 0, d (-1) 0]]
      , [[d 1 0, d (-2) 0, d 3 (-2)], [d (-1) 1, d 0 0, d 1 1]]
      ]
    boxes = take 4 [rb | h <- drop 6 l0Hulls, Right rb <- [rootBoxR h]] ++ [ck | pts <- cubePts, Right (_, ck) <- [rootBoxC pts]]
    chunks xs = take 3 xs : chunks (drop 3 xs)
    picks =
      [ (b, v)
      | (b, rs) <- zip boxes (chunks (fracStream (l0VecSeed + 5)))
      , (j, r) <- zip [3, 6, 9 :: Natural] rs
      , Right v <- [mkHeapCode (2 ^ j + r `mod` 2 ^ j)]
      ]
    forward =
      [ caseJ
          ("nb-" ++ show i)
          (objJ [("box", rootBoxJ b), ("label", heapCodeJ v)])
          ( Right
              ( objJ
                  [ ("axisCounts", JArr <$> traverse (integerJ . toInteger) (axisCounts b (codeDepth v)))
                  , ("coords", JArr <$> traverse integerJ (labelCoords b v))
                  , ("neighbours", JArr <$> traverse heapCodeJ (neighbourLabels b v))
                  ]
              )
          )
      | (i, (b, v)) <- zip [0 :: Int ..] picks
      ]
    backward =
      [ caseJ
          ("cl-" ++ show i)
          (objJ [("box", rootBoxJ b), ("coords", JArr <$> traverse integerJ cs), ("depth", numJ (toInteger j))])
          ((\u -> objJ [("label", heapCodeJ u)]) <$> coordsLabel b j cs)
      | (i, (b, j, cs)) <-
          zip
            [0 :: Int ..]
            ( concat
                [ [(b, j, labelCoords b v), (b, j, [2 ^ n | n <- axisCounts b j]), (b, j, drop 1 (labelCoords b v))]
                | (b, v) <- take 6 picks
                , let j = codeDepth v
                ]
            )
      ]

-- | A 64-bit word with its exponent field (bits 52-62) as drawn (0), set to 0 (1: zero or a subnormal) or set to 2047
-- (2: an infinity or a NaN).
bitsWithField :: Int -> Word64 -> Natural
bitsWithField v w = case v of
  0 -> n
  1 -> cleared
  _ -> cleared + 2047 * 2 ^ (52 :: Int)
  where
    n = fromIntegral w :: Natural
    cleared = n - ((n `div` 2 ^ (52 :: Int)) `mod` 2048) * 2 ^ (52 :: Int)

-- | doubleFromBits on edge patterns (both zeros, the least and the largest subnormal, the least normal, 1, -1, 0.1, the
-- largest double and its negative, both infinities, three NaNs, and 2^64, which is no pattern), then 18 words drawn
-- from seed l0VecSeed + 8, in turn with the exponent field as drawn, 0 and 2047.
doubleCases :: [Either VecRefusal JValue]
doubleCases =
  [ caseJ ("dbl-" ++ show i) (objJ [("bits", integerJ (toInteger b))]) ((\x -> objJ [("dyadic", dyadicJ x)]) <$> doubleFromBits b)
  | (i, b) <- zip [0 :: Int ..] (edges ++ gen)
  ]
  where
    edges :: [Natural]
    edges =
      [ 0, 0x8000000000000000, 1, 0x000FFFFFFFFFFFFF, 0x0010000000000000, 0x3FF0000000000000, 0xBFF0000000000000
      , 0x3FB999999999999A, 0x7FEFFFFFFFFFFFFF, 0xFFEFFFFFFFFFFFFF, 0x7FF0000000000000, 0xFFF0000000000000
      , 0x7FF8000000000000, 0x7FF0000000000001, 0xFFFFFFFFFFFFFFFF, 2 ^ (64 :: Int)
      ]
    gen = zipWith (\i w -> bitsWithField (i `mod` 3) w) [0 :: Int ..] (fst (listOf 18 nextWord64 (mkSplitMix (fromInteger (l0VecSeed + 8)))))

-- | The regular scheme's cells on R, R+ and A's box of two generated hulls (seed l0VecSeed) and on one cube C_K: a
-- label at depths 0, 1, 4 and 9 (seed l0VecSeed + 9) with its cell's box, depth and turns. inRoot, half-open, on each
-- box and each depth-4 cell: the lower corner (inside), the upper corner (outside: the top face), the upper face of
-- the first axis only (outside), a point 2^(k - 60) below the upper corner (inside), a point with an axis missing
-- (outside). The ancestry of heap-code pairs: fixed ones, then on four depth-9 labels their ancestors at 0, 1 and 3
-- turns up (yes), their sibling and their parent below them (no).
cellCases :: [Either VecRefusal JValue]
cellCases = boxCases ++ inCases ++ ancCases
  where
    d = mkDyadic
    boxes =
      [rb | h <- take 2 (drop 6 l0Hulls), Right rb <- [rootBoxR h, rootBoxRPlus h, (\(_, _, _, ab) -> ab) <$> rootCentred h]]
        ++ [ck | Right (_, ck) <- [rootBoxC [[d (-3) 0, d 5 (-1)], [d 2 0, d (-1) 0]]]]
    chunks xs = take 4 xs : chunks (drop 4 xs)
    picks =
      [ (b, v)
      | (b, rs) <- zip boxes (chunks (fracStream (l0VecSeed + 9)))
      , (j, r) <- zip [0, 1, 4, 9 :: Natural] rs
      , Right v <- [mkHeapCode (2 ^ j + r `mod` 2 ^ j)]
      ]
    boxCases =
      [ caseJ
          ("box-" ++ show i)
          (objJ [("box", rootBoxJ b), ("label", heapCodeJ v)])
          ( Right
              ( objJ
                  [ ("cell", rootBoxJ (cellBox b v))
                  , ("depth", integerJ (toInteger (codeDepth v)))
                  , ("turns", Right (JArr (map JBool (codeTurns v))))
                  ]
              )
          )
      | (i, (b, v)) <- zip [0 :: Int ..] picks
      ]
    upperOf b = [addD a (d 1 k) | (a, k) <- zip (rbCorners b) (rbExponents b)]
    probes b =
      let lo = rbCorners b
          up = upperOf b
       in [lo, up, take 1 up ++ drop 1 lo, [subD u (d 1 (k - 60)) | (u, k) <- zip up (rbExponents b)], drop 1 lo]
    inCases =
      [ caseJ ("in-" ++ show i) (objJ [("box", rootBoxJ b), ("point", pointJ pt)]) (Right (objJ [("inRoot", Right (JBool (inRoot b pt)))]))
      | (i, (b, pt)) <- zip [0 :: Int ..] [(b, pt) | b <- boxes ++ [cellBox bx v | (bx, v) <- picks, codeDepth v == 4], pt <- probes b]
      ]
    deepCodes = [toInteger (heapCodeNatural v) | (_, v) <- picks, codeDepth v == 9]
    pairs =
      [(1, 1), (1, 5), (2, 5), (3, 5), (5, 2), (5, 5), (6, 13), (7, 13), (2 ^ (40 :: Int), 2 ^ (41 :: Int)), (2 ^ (40 :: Int), 2 ^ (41 :: Int) - 1)]
        ++ concat [[(v `div` 2 ^ s, v) | s <- [0, 1, 3 :: Int]] ++ [(v + 1 - 2 * (v `mod` 2), v), (v, v `div` 2)] | v <- take 4 deepCodes]
    ancCases =
      [ caseJ ("anc-" ++ show i) (objJ [("a", heapCodeJ a), ("b", heapCodeJ b)]) (Right (objJ [("ancestorOrSelf", Right (JBool (isAncestorOrSelf a b)))]))
      | (i, (a, b)) <- zip [0 :: Int ..] [(a, b) | (m, n) <- pairs, Right a <- [mkHeapCode m], Right b <- [mkHeapCode n]]
      ]

main :: IO ()
main = do
  failures <- newIORef (0 :: Int)
  let check name ok = unless ok $ do
        putStrLn ("FAIL " ++ name)
        modifyIORef' failures (+ 1)

  -- Laws on labels.
  check "the root has depth 0" (depth 1 == 0)
  check "13 has depth 3" (depth 13 == 3)
  check "6 lies below 3 and not below 2" (isAncOrSelf 3 6 && not (isAncOrSelf 2 6))
  check "a node is its own ancestor-or-self" (isAncOrSelf 5 5)
  check "the count limit is ceil(sqrt n)" (map capFor [1000, 3000, 10000, 30000, 100000, 1000000] == [32, 55, 100, 174, 317, 1000])

  -- Phase 0: the vectors of SparkDensityTree's ArithmeticTests.scala at c0a1837, on Core.
  let avg x y = (x + y) / 2 :: Rational
  check "rpUnion: only the leaves of the unioned tree (ArithmeticTests.scala:42)"
    (rpUnion [8, 9, 5, 3] [4, 10, 11, 3] == [8, 9, 10, 11, 3])
  check "rpUnion: several levels of ancestry (:52)" (rpUnion [1] [5, 6] == [4, 5, 6, 7])
  check "rpUnion: sparse trees (:60)" (rpUnion [4, 5] [16, 6, 15] == [16, 17, 9, 5, 6, 15])
  check "rpUnionNested: root and its children (:68)" (rpUnionNested [2, 3] [1] == [2, 3])
  check "rpUnionNested: a left grandchild (:76)" (rpUnionNested [8] [2] == [8, 9, 5])
  check "rpUnionNested: a right grandchild (:84)" (rpUnionNested [15] [3] == [6, 14, 15])
  check "rpUnionNested: every other depth-4 node (:92)" (rpUnionNested [16, 18 .. 30] [1] == [16 .. 31])
  check "rpUnionNested: a coarser tree with more leaves (:102)"
    (rpUnionNested [93, 98, 117, 122] [11, 12, 13, 14, 15]
      == [22, 92, 93, 47, 48, 98, 99, 25, 13, 28, 116, 117, 59, 60, 122, 123, 31])
  check "rpUnionNested: a forced leaf at the end (:152)" (rpUnionNested [8 .. 13] [4, 5, 6, 7] == [8, 9, 10, 11, 12, 13, 7])
  let m1 = [(8, 1 % 10), (9, 2 % 10), (5, 3 % 10), (3, 4 % 10)]
      m2 = [(4, 4 % 10), (10, 3 % 10), (11, 2 % 10), (3, 1 % 10)]
  check "mrpOperate: the tree and the values (:174)"
    (mrpOperate avg 0 m1 m2 == zip [8, 9, 10, 11, 3] [1 % 4, 3 % 10, 3 % 10, 1 % 4, 1 % 4])
  check "mrpOperate: symmetric for a symmetric op (:192)" (mrpOperate avg 0 m1 m2 == mrpOperate avg 0 m2 m1)
  check "mrpOperate: several levels of ancestry (:198)"
    (mrpOperate (+) (0 :: Integer) [(1, 1)] [(5, 1), (6, 2)] == [(4, 1), (5, 2), (6, 3), (7, 1)])
  check "mrpOperate: sparse trees, with the background value (:215)"
    (mrpOperate avg 0 [(16, 1 % 10), (3, 3 % 10)] [(4, 4 % 10), (11, 2 % 10), (3, 1 % 10)]
      == zip [16, 17, 9, 11, 3] [1 % 4, 1 % 5, 1 % 5, 1 % 10, 1 % 5])

  -- Canaries R2 and wrong-rpUnion: each passes only if the violation is caught.
  check "canary R2: sortAntichain refuses a nested pair" (sortAntichain [4, 2] == Left (2, 4))
  check "canary R2: sortAntichain refuses a repeated cell" (sortAntichain [5, 3, 5] == Left (5, 5))
  check "canary: an rpUnion with one refinement dropped fails a phase-0 vector"
    ( rpUnionDropOne [8, 9, 5, 3] [4, 10, 11, 3] /= [8, 9, 10, 11, 3]
        || rpUnionDropOne [4, 5] [16, 6, 15] /= [16, 17, 9, 5, 6, 15]
    )

  -- Core laws on random sparse truncations (depth <= 8; each cell kept with probability 1/2).
  let trials = coreTrials (mkSplitMix 20261111) coreLawTrials
  forM_ (zip [1 :: Int ..] trials) $ \(t, (a, b, c, xs, ys)) -> do
    let at s = s ++ " (trial " ++ show t ++ ")"
        cover cs = sum [1 % (2 ^ depth x) | x <- cs] :: Rational
        below cs x = sum [1 % (2 ^ depth y) | y <- cs, isAncOrSelf x y] :: Rational
        ab = rpUnion a b
    check (at "sortAntichain accepts a sparse truncation, in left-right order")
      (fmap antichainCells (sortAntichain a) == Right (sortLR a))
    let ma = either (const []) (antichainCells . minimalCompletion) (sortAntichain a)
    check (at "minimalCompletion: an antichain holding every cell, covering [0,1)")
      (fmap antichainCells (sortAntichain ma) == Right ma && all (`elem` ma) a && cover ma == 1)
    check (at "minimalCompletion: the same internal nodes, k + 1 leaves")
      (pavingOf ma == pavingOf a && length ma == S.size (internalNodes (pavingOf a)) + 1)
    check (at "a paving's internal nodes are ancestor-closed")
      (mkPaving (internalNodes (pavingOf a)) == Just (pavingOf a))
    check (at "rpUnion: commutative") (ab == rpUnion b a)
    check (at "rpUnion: idempotent, identity []") (rpUnion a a == sortLR a && rpUnion a [] == sortLR a)
    check (at "rpUnion: associative (the conjecture, as a property)")
      (rpUnion ab c == rpUnion a (rpUnion b c))
    check (at "rpUnion: its internal nodes are I(A) u I(B)")
      (pavingOf ab == pavingUnion (pavingOf a) (pavingOf b))
    check (at "rpUnion: each operand cell keeps its volume")
      (all (\x -> below ab x == 1 % (2 ^ depth x)) (a ++ b))
    check (at "rpUnion refines its operands and absorbs them; rpUnionNested is rpUnion where it refines")
      ( refines ab (a ++ b)
          && rpUnion ab a == ab
          && (not (refines ab a) || rpUnionNested ab a == rpUnion ab a)
      )
    let pa = pavingOf a
        pb = pavingOf b
        pc = pavingOf c
    check (at "union of pavings: a commutative, associative, idempotent monoid with identity s0")
      ( pavingUnion pa pb == pavingUnion pb pa
          && pavingUnion (pavingUnion pa pb) pc == pavingUnion pa (pavingUnion pb pc)
          && pavingUnion pa pa == pa
          && pavingUnion pa rootPaving == pa
      )
    let ta = countOf xs
        tb = countOf ys
    check (at "countOf: a monoid homomorphism, independent of order")
      (countOf (xs ++ ys) == merge ta tb && countOf (reverse xs) == ta && merge ta emptyCT == ta)
    check (at "merge: commutative and associative")
      (merge ta tb == merge tb ta && merge (merge ta tb) (countOf a) == merge ta (merge tb (countOf a)))
    check (at "relabel: a monoid homomorphism")
      (relabel (truncateTo 3) (merge ta tb) == merge (relabel (truncateTo 3) ta) (relabel (truncateTo 3) tb))
    check (at "coarsen: keeps the mass; coarsen j . coarsen k = coarsen (min j k)")
      ( mass (coarsen 2 ta) == toInteger (length xs)
          && coarsen 2 (coarsen 5 ta) == coarsen 2 ta
          && coarsen 5 (coarsen 2 ta) == coarsen 2 ta
      )
  printf "CORE laws: %d trials, 15 laws each\n" (length trials)

  -- The merge: MergeWalkSpec's regression cases (src/test/scala/l1mde/refined/MergeWalkSpec.scala), then its laws.
  let ones = map (\c -> (c, 1))
      four = ones [4, 5, 6, 7]
  check "merge fixture, sec-pipeline's four cells: each half emits its parent with count 2 (MergeWalkSpec:119)"
    ( fmap wOutputs (walk 10 1 (take 2 four)) == Right [(2, 2)]
        && fmap wOutputs (walk 10 1 (drop 2 four)) == Right [(3, 2)]
    )
  check "merge fixture, sec-pipeline's four cells: the driver returns the root with 4, as s* does"
    (localThenDriver 10 1 [take 2 four, drop 2 four] == Right [(1, 4)] && thresholdLeaves 10 four == [(1, 4)])
  let eight = ones [8 .. 15]
      firstRun = fmap wOutputs (walk 1 2 (take 3 eight))
      secondRun = fmap wOutputs (walk 1 2 (drop 3 eight))
  check "merge fixture, Cor-Safe's sharp example: 10 join 11 = 5 (MergeWalkSpec:128)" (meet 10 11 == 5)
  check "merge fixture, Cor-Safe's sharp example: at delta = |c| = 2 both runs raise to rho LR = 5"
    (fmap last firstRun == Right (5, 1) && fmap (take 1) secondRun == Right [(5, 1)])
  check "merge fixture, Cor-Safe's sharp example: the driver refuses the non-antichain at delta = 2"
    (either (const True) (const False) (localThenDriver 1 2 [take 3 eight, drop 3 eight]))
  check "merge fixture, Cor-Safe's sharp example: at 1 + |c| = 3 the merge returns s*"
    (localThenDriver 1 3 [take 3 eight, drop 3 eight] == Right eight && thresholdLeaves 1 eight == eight)
  let mtrials = mergeTrials (mkSplitMix 20261112) mergeLawTrials
  forM_ (zip [1 :: Int ..] mtrials) $ \(t, (cap, cells, cuts, delta, h)) -> do
    let at s = s ++ " (merge trial " ++ show t ++ ")"
        sStar = thresholdLeaves cap cells
        runs = zipWith (\a b -> take (b - a) (drop a cells)) cuts (drop 1 cuts)
        nonEmpty = filter (not . null) runs
        bounds = zipWith (\x y -> meet (fst (last x)) (fst (head y))) nonEmpty (drop 1 nonEmpty)
        rangeDelta = if null bounds then 0 else 1 + maximum (map depth bounds)
        p = length runs
        byAnc = [[a | a <- cells, (truncateTo delta (fst a) * h) `mod` toInteger p == toInteger i] | i <- [0 .. p - 1]]
        outs = either (const []) wOutputs (walk cap 0 cells)
    check (at "Lem-Merge (i): W(0) on the stored labels under (G) returns the leaves of s* that hold points")
      (outs == sStar && driver cap (reverse cells) == Right sStar)
    check (at "Lem-Merge (ii), Cor-Safe (b): range partitioning at delta = 1 + max |c_i|, empty runs included")
      (localThenDriver cap rangeDelta runs == Right sStar)
    check (at "Lem-Merge (ii), Cor-Safe (a): partitioning by a map of the depth-delta ancestor")
      (localThenDriver cap delta byAnc == Right sStar)
    check (at "Lem-CountWalk (a), (c): outputs a sorted antichain of depth >= delta holding their emitted counts")
      ( case walk cap delta cells of
          Left _ -> False
          Right (WalkResult os es) ->
            isAntichainSorted (map fst os)
              && byLeftEnd os == os
              && all ((>= delta) . depth . fst) os
              && map snd os == map snd es
              && and (zipWith (\(o, _) (e, _) -> isAncOrSelf o e) os es)
              && sum (map snd os) == sum (map snd cells)
              && (delta == 0 || notElem 1 (map fst os))
      )
  printf "MERGE laws: %d trials, 4 laws each; 6 regression fixtures\n" (length mtrials)

  -- Lem-Depth, the review's rev10_depth rebuilt: (G) at D exactly when D >= D^G; s*_D constant for D >= D^G, its
  -- deepest leaves at depth D^G; the merged histogram the same at every such D; (iv)'s coarse D^G against the direct
  -- search over all nodes; and, where (G) fails at the finest depth (coincident points), it fails at every depth.
  let dtrials = depthTrials (mkSplitMix 20261113) depthLawTrials
      countsAt pts d = M.fromListWith (+) [(truncateTo d x, 1 :: Int) | x <- pts]
      gHolds (cap, pts) = condG cap (countsAt pts finestDepth)
  forM_ (zip [1 :: Int ..] dtrials) $ \(t, (cap, pts)) -> do
    let at s = s ++ " (depth trial " ++ show t ++ ")"
        heavyBelow d0 = [depth u | (u, v) <- M.toList (nodeCounts d0 (countsAt pts d0)), v > cap, depth u < d0]
        dG = 1 + maximum ((-1) : [depth u | (u, v) <- M.toList (nodeCounts finestDepth (countsAt pts finestDepth)), v > cap])
        distinct = S.size (S.fromList pts) == length pts
        sStar d = leavesOf (thresholdInternal d cap (nodeCounts d (countsAt pts d)))
        merged d = thresholdLeaves (toInteger cap) [(u, toInteger v) | (u, v) <- M.toList (countsAt pts d)]
        deep = [dG .. finestDepth]
        allDepths = [0 .. finestDepth]
    check (at "Lem-Depth (i): distinct points and cap >= 1 give (G) at the finest depth") (not distinct || gHolds (cap, pts))
    if gHolds (cap, pts)
      then do
        check (at "Lem-Depth (i): (G) at D exactly when D >= D^G")
          (and [condG cap (countsAt pts d) == (d >= dG) | d <- allDepths])
        check (at "Lem-Depth (ii): s*_D the same for every D >= D^G, its deepest leaves at depth D^G")
          (all ((== sStar finestDepth) . sStar) deep && S.findMax (S.map depth (sStar dG)) == dG)
        check (at "Lem-Depth (iii): the merged histogram the same at every D >= D^G")
          (all ((== merged finestDepth) . merged) deep)
        check (at "Lem-Depth (iv): D^G from the depth-D0 count map equals the direct search, every D0 >= D^G")
          (all (\d0 -> 1 + maximum ((-1) : heavyBelow d0) == dG) deep)
      else
        check (at "Lem-Depth: (G) failing at the finest depth fails at every depth")
          (not (or [condG cap (countsAt pts d) | d <- allDepths]))
  printf "DEPTH laws: %d trials (%d with (G) at depth %d), 5 laws\n"
    (length dtrials) (length (filter gHolds dtrials)) finestDepth

  -- Prop-CountPath's case of each density, exactly (m^* against m_*).
  check "threeleaf is Prop-CountPath's case (ii)" (countPathCase threeLeaf == Just GT)
  check "fivestep is Prop-CountPath's case (ii)" (countPathCase fiveStep == Just GT)
  check "latertie is Prop-CountPath's tie" (countPathCase laterTie == Just EQ)
  check "threeleaf2d is Prop-CountPath's case (i)" (countPathCase threeLeaf2d == Just LT)
  check "fiveleaf2d is Prop-CountPath's tie" (countPathCase fiveLeaf2d == Just EQ)
  check "the uniform density has no internal node" (countPathCase uniformD == Nothing)

  -- The exact canary.
  forM_ [LeastCount, LeastDifference] $ \rule -> do
    let r = runCell dDepth uniformD rule 1000 (seedFor 0 1000 0)
    check ("uniform: pi_f (the root) is on the path, " ++ show rule) (prPiFOnPath r)
    check ("uniform: the best state is the root with error exactly 0, " ++ show rule) (prMBest r == 1 && prErrBest r == 0)

  -- The replicates.
  let cells =
        [ (di, d, n, rule)
        | (di, d) <- [(1 :: Int, threeLeaf), (2, fiveStep), (3, laterTie), (4, threeLeaf2d), (5, fiveLeaf2d)]
        , n <- [3000, 10000, 30000]
        , rule <- [LeastCount, LeastDifference]
        ]
  rows <- forM cells $ \(di, d, n, rule) -> do
    let rs = [runCell dDepth d rule n (seedFor di n r) | r <- [0 .. reps - 1]]
    forM_ rs $ \r -> do
      check (dName d ++ ": (G) holds at D = 20") (prCondG r)
      check (dName d ++ ": the path ends at the root") (prEndsAtRoot r)
      check (dName d ++ ": the path merges each internal node of s* once") (prPathLength r == prSStar r - 1)
      check (dName d ++ ": the best state is no worse than pi_f") (maybe True (prErrBest r <=) (prErrPiF r))
    let share = fromIntegral (length (filter prPiFOnPath rs)) / fromIntegral reps :: Double
        mMean = fromIntegral (sum (map prMBest rs)) / fromIntegral reps :: Double
        eMean = fromRational (sum (map prErrBest rs)) / fromIntegral reps :: Double
    printf "T4REF %-9s n=%-6d %-15s R=%d piF=%.2f m=%.1f err=%.3e\n" (dName d) n (show rule) reps share mMean eMean
    return ((dName d, n, rule), (share, eMean))

  let shareOf k = maybe (-1) fst (lookup k rows)
      errOf k = maybe 0 snd (lookup k rows)

  -- Ex-PathInflation: the least-count path misses pi_f for threeleaf (Spark: 0 of 20 in every cell); and for
  -- fivestep (Spark: 0 of 20).
  forM_ [3000, 10000, 30000] $ \n -> do
    check ("threeleaf n=" ++ show n ++ ": least count rarely holds pi_f") (shareOf ("threeleaf", n, LeastCount) <= 0.10)
    check ("fivestep n=" ++ show n ++ ": least count rarely holds pi_f") (shareOf ("fivestep", n, LeastCount) <= 0.10)
  -- Thm-ArcPath: the arc-length path holds pi_f above the onset n' ~ mu/gamma^2 (threeleaf ~ 9500; fivestep ~ 400;
  -- latertie ~ 16). Spark: threeleaf 0.15, 0.50, 0.95; fivestep and latertie 1.00.
  check "threeleaf n=3000: arc rule below the onset" (shareOf ("threeleaf", 3000, LeastDifference) <= 0.50)
  check "threeleaf n=30000: arc rule above the onset" (shareOf ("threeleaf", 30000, LeastDifference) >= 0.75)
  forM_ [3000, 10000, 30000] $ \n -> do
    check ("fivestep n=" ++ show n ++ ": arc rule holds pi_f") (shareOf ("fivestep", n, LeastDifference) >= 0.90)
    check ("latertie n=" ++ show n ++ ": arc rule holds pi_f, the later tie notwithstanding") (shareOf ("latertie", n, LeastDifference) >= 0.90)
  -- The arc rule's mean error is the smaller (Spark: in every cell, by 1.05 to 5.5).
  check "threeleaf n=30000: arc rule's mean error is the smaller" (errOf ("threeleaf", 30000, LeastDifference) < errOf ("threeleaf", 30000, LeastCount))
  forM_ [3000, 10000, 30000] $ \n ->
    check ("fivestep n=" ++ show n ++ ": arc rule's mean error is the smaller") (errOf ("fivestep", n, LeastDifference) < errOf ("fivestep", n, LeastCount))

  -- Thm-ArcPath in d = 2 (Spark t4-2d: 1.00 in every cell).
  forM_ [3000, 10000, 30000] $ \n -> do
    check ("threeleaf2d n=" ++ show n ++ ": arc rule holds pi_f") (shareOf ("threeleaf2d", n, LeastDifference) >= 0.90)
    check ("fiveleaf2d n=" ++ show n ++ ": arc rule holds pi_f") (shareOf ("fiveleaf2d", n, LeastDifference) >= 0.90)
  -- Prop-CountPath: case (i) gives share -> 1 (threeleaf2d; Spark 1.00); the tie with one pair in T gives 1/2
  -- (latertie and fiveleaf2d; Spark 41/80 and 35/80), checked on the 60 runs pooled over n.
  forM_ [3000, 10000, 30000] $ \n ->
    check ("threeleaf2d n=" ++ show n ++ ": least count holds pi_f (case (i))") (shareOf ("threeleaf2d", n, LeastCount) >= 0.90)
  let pooled name = sum [shareOf (name, n, LeastCount) | n <- [3000, 10000, 30000]] / 3
  check "latertie: least count's pooled share near 1/2 (the tie)" (abs (pooled "latertie" - 0.5) <= 0.2)
  check "fiveleaf2d: least count's pooled share near 1/2 (the tie)" (abs (pooled "fiveleaf2d" - 0.5) <= 0.2)

  -- The shared vector format (leg 1; L1mdeVector).
  let ascii :: String -> [Word8]
      ascii = map (fromIntegral . ord)
  check "sha256: the empty message (FIPS 180-4)"
    (sha256Hex [] == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
  check "sha256: abc, one block (FIPS 180-4)"
    (sha256Hex (ascii "abc") == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  check "sha256: the 448-bit message, two blocks (FIPS 180-4)"
    ( sha256Hex (ascii "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")
        == "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
    )
  check "sha256: the 896-bit message (FIPS 180-4)"
    ( sha256Hex (ascii "abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu")
        == "cf5b16a778af8380036ce59e7b0492370b249b11e8f07a51afac45037afee9d1"
    )
  check "mkSafeInt: +-(2^53 - 1) in, 2^53 out"
    (isRight (mkSafeInt (2 ^ (53 :: Int) - 1)) && isRight (mkSafeInt (1 - 2 ^ (53 :: Int))) && isLeft (mkSafeInt (2 ^ (53 :: Int))))
  check "mkJText refuses a surrogate code point" (isLeft (mkJText "a\55296b"))
  check "mkRelPath accepts a level file and refuses '..', '/x', '//', '.', a space and a non-json file"
    ( isRight (mkRelPath "L0/dyadic.json")
        && all (isLeft . mkRelPath) ["../x.json", "/x.json", "L0//x.json", "L0/./x.json", "L0/x y.json", "L0/x.txt", ""]
    )
  let canonicalTexts =
        [ "{}\n", "[]\n", "0\n", "-9007199254740991\n"
        , "{\"a\":[1,-2,true,false,null],\"b\":\"x\\u000ay\\\"\\\\\"}\n"
        , "\"\\u00e9\\ud835\\udd38\"\n"
        ]
  check "parseFile then renderFile is the identity on canonical text"
    (all (\t -> fmap renderFile (parseFile t) == Right t) canonicalTexts)
  check "parseFile refuses non-canonical text (whitespace, no newline, unsorted or repeated keys, -0, 01, an escaped printable, a lone surrogate, uppercase hex, 2^53, a raw non-ASCII byte)"
    ( all (isLeft . parseFile)
        [ " {}\n", "{}", "{\"b\":1,\"a\":2}\n", "{\"a\":1,\"a\":2}\n", "-0\n", "01\n", "\"\\u0041\"\n", "\"\\ud800\"\n"
        , "\"\\u000A\"\n", "[1, 2]\n", "9007199254740992\n", "\"\233\"\n"
        ]
    )
  let jtrials = jsonTrials (mkSplitMix 20261208) 500
  forM_ (zip [1 :: Int ..] jtrials) $ \(t, v) -> do
    let txt = renderFile v
    check ("the round trip: parseFile (renderFile v) == v, and the text is ASCII (json trial " ++ show t ++ ")")
      (parseFile txt == Right v && isRight (asciiBytes txt))
  printf "VECTOR laws: %d json trials, 1 law each; 4 FIPS 180-4 digests\n" (length jtrials)
  case mkRelPath "format/canary.json" of
    Left r -> check ("the canary path: " ++ renderRefusal r) False
    Right rp -> do
      let vf = VectorFile rp (JArr [JNull, JBool True])
          bs = fileBytes vf
      check "the frame: VECTOR-BEGIN <relpath> <bytes> <sha256>, the file's bytes, VECTOR-END"
        ( frame vf
            == "VECTOR-BEGIN format/canary.json " ++ show (length bs) ++ " " ++ sha256Hex bs ++ "\n[null,true]\nVECTOR-END\n"
        )
      missing <- verifyCommitted "no-such-vectors-dir" vf
      check "the guard: a file that is not committed is Missing, never a pass" (missing == Missing)

  -- L0, numbers and addresses (leg 2; L1mdeNumbers): the book's Dfn-RootBoxR, Lem-RootBoxR,
  -- Dfn-RootBoxC, Lem-RootBoxC (i)-(iii), Lem-CellIndex and Prop-NeighbourLabels (ii)-(iv), on generated dyadics,
  -- against exact rationals, an independent midpoint descent and a brute-force search over the cells.
  check "mkDyadic: one canonical form (m odd, or zero as (0, 0))"
    (mkDyadic 4 0 == mkDyadic 1 2 && dyadicParts (mkDyadic 0 7) == (0, 0) && dyadicParts (mkDyadic (-12) 1) == (-3, 3))
  check "ulpExp: 0 and the least subnormal -1074, 1 -52, the largest double 971; none beyond the doubles"
    ( ulpExp (mkDyadic 0 0) == Right (-1074) && ulpExp (mkDyadic 1 (-1074)) == Right (-1074)
        && ulpExp (mkDyadic 1 0) == Right (-52) && ulpExp (mkDyadic (2 ^ (53 :: Int) - 1) 971) == Right 971
        && ulpExp (mkDyadic (2 ^ (52 :: Int) + 1) (-1074)) == Right (-1074)
        && isLeft (ulpExp (mkDyadic 1 (-1075))) && isLeft (ulpExp (mkDyadic 1 1024))
        && isLeft (ulpExp (mkDyadic (2 ^ (53 :: Int) + 1) 0))
    )
  let l0 = l0Trials (mkSplitMix 20261209) 400
      q = dyadicToRational
      -- Prop-NeighbourLabels (ii)-(iv) on the box b at depth j, about the point x0 inside it: (iii) against every
      -- cell of depth min(j, 8) for x0's cell, and for EVERY cell of depth min(j, 4); (iv) at the radius h_j, the
      -- smallest side at depth j. n_i(j) comes from the exact midpoint descent (descentCounts), not from splitAxes.
      neighbourLaws :: (String -> String) -> Integer -> String -> RootBox -> Natural -> [Dyadic] -> IO ()
      neighbourLaws at r boxName b j x0 = do
          let on s = at (s ++ ", on " ++ boxName)
              ns = descentCounts (boxIntervals b) j
              jS = min j 8
              jE = min j 4
              brute v0 jv =
                S.fromList
                  [v | m <- [2 ^ jv .. 2 ^ (jv + 1) - 1], Right v <- [mkHeapCode m], v /= v0, closuresMeet (cellBox b v) (cellBox b v0)]
          case (labelAt b j x0, labelAt b jS x0) of
            (Right u, Right uS) -> do
              let cs = labelCoords b u
                  idx = sequence [cellIndex a k n xi | (a, k, n, xi) <- zip4 (rbCorners b) (rbExponents b) ns x0]
                  inGrid = [(r `div` (2 ^ s)) `mod` (2 ^ n) | (s, n) <- zip [0 :: Integer, 17 ..] ns]
                  offGridRefused bad = case coordsLabel b j bad of
                    Left (OffGrid _ _ _) -> True
                    _ -> False
              check (on "Prop-NeighbourLabels (ii): coordsLabel inverts labelCoords, and c_i(u) is the point's cell index on axis i after its n_i(D) bisections")
                (coordsLabel b j cs == Right u && idx == Right cs && axisCounts b j == ns)
              check (on "Prop-NeighbourLabels (ii): labelCoords inverts coordsLabel on the grid at depth D; a coordinate off the grid, or a missing axis, is refused")
                ( fmap (labelCoords b) (coordsLabel b j inGrid) == Right inGrid
                    && fmap codeDepth (coordsLabel b j inGrid) == Right j
                    && offGridRefused [2 ^ n | n <- ns]
                    && offGridRefused (map (const (-1)) ns)
                    && coordsLabel b j (drop 1 cs) == Left AxesMismatch
                )
              let nbs = neighbourLabels b uS
                  near = brute uS jS
                  cellsE = [v | m <- [2 ^ jE .. 2 ^ (jE + 1) - 1], Right v <- [mkHeapCode m]]
              check (on "Prop-NeighbourLabels (iii): the neighbour labels are the cells of depth min(D, 8) whose closures meet the closure of the point's cell (all 2^j cells searched), none repeated, at most 3^d - 1")
                (S.fromList nbs == near && length nbs == S.size near && length nbs <= 3 ^ length ns - 1)
              check (on "Prop-NeighbourLabels (iii) on every cell of depth min(D, 4): its neighbour labels are the cells whose closures meet its closure, none repeated")
                (and [S.fromList (neighbourLabels b v) == brute v jE && length (neighbourLabels b v) == S.size (brute v jE) | v <- cellsE])
              case [k - toInteger n | (k, n) <- zip (rbExponents b) ns] of
                [] -> check (on "the box has an axis") False
                e0 : eRest -> do
                  let rad = mkDyadic 1 (foldl' min e0 eRest) -- h_j = min_i h_(j,i), h_(j,i) = 2^(k_i - n_i(j))
                      fracs = [mkDyadic ((r `div` (2 ^ s)) `mod` (2 ^ (20 :: Integer))) (-20) | s <- [0 :: Integer, 20 ..]]
                      toward e f xi = addD xi (mulD (mkDyadic e 0) (mulD f rad))
                      ys =
                        [zipWith (\e xi -> toward e (mkDyadic 1 0) xi) es x0 | es <- vectorsOver [-1, 0, 1] x0, any (/= 0) es]
                          ++ [zipWith3 toward es fracs x0 | es <- vectorsOver [-1, 1] x0]
                      allowed = S.fromList (u : neighbourLabels b u)
                  check (on "Prop-NeighbourLabels (iv): every y in the root box with |y_i - x_i| <= h_j on every axis has its depth-D label among the point's label and its neighbour labels")
                    (all (\yv -> not (inRoot b yv) || either (const False) (`S.member` allowed) (labelAt b j yv)) ys)
            (Left e, _) -> check (on ("labelAt: " ++ renderNumRefusal e)) False
            (_, Left e) -> check (on ("labelAt: " ++ renderNumRefusal e)) False
      -- Dfn-RootBoxR and R+ against their definitions on exact rationals, Lem-RootBoxR (i), (ii), and R+ against R.
      hullLaws :: (String -> String) -> [(Dyadic, Dyadic)] -> IO ()
      hullLaws at hulls = case (rootBoxR hulls, rootBoxRPlus hulls) of
        (Right rb, Right rp) -> do
          check (at "Dfn-RootBoxR: rootBoxR is the definition on exact rationals (2^(e-1) <= w < 2^e by search, a = 2^e floor(m / 2^e), the side doubled iff M >= a + 2^e; a zero width: its ulp)")
            (dfnRootBoxR False hulls == Right rb)
          check (at "R+ (Rmk-Bursts): rootBoxRPlus is the definition with max(e, 0)") (dfnRootBoxR True hulls == Right rp)
          check (at "Lem-RootBoxR (i), (ii): the hull inside R, a_j >= m_j - 2 w_j, a_j + s_j <= m_j + 4 w_j, a_j a multiple of s_j / 2; a zero width: a_j = m_j, the side its ulp (About R)")
            (lemRootBoxROk hulls rb)
          check (at "R+ (Rmk-Bursts): every exponent >= 0, the hull inside, equal to R on an axis where R's side is >= 2") (rPlusOk hulls rb rp)
          check (at "cellBox of the root is the root box") (cellBox rb rootCode == rb)
          -- The Fable's finding 2: the spines' boxes are half-open, and no data point reaches a closed top face.
          let upperOf b = [addD a (mkDyadic 1 k) | (a, k) <- zip (rbCorners b) (rbExponents b)]
              centred = either (const []) (\(_, ck, _, ab) -> [ck, ab]) (rootCentred hulls)
          check (at "half-open: the hull's closed box lies in R, R+, C_K and A's box (both its corners inside), and each box's upper corner lies outside it: no data point on a closed top face")
            ( length centred == 2
                && and [inRoot b (map fst hulls) && inRoot b (map snd hulls) && not (inRoot b (upperOf b)) | b <- rb : rp : centred]
            )
        (Left e, _) -> check (at ("rootBoxR: " ++ renderNumRefusal e)) False
        (_, Left e) -> check (at ("rootBoxRPlus: " ++ renderNumRefusal e)) False
      -- The laws on R and R+ at points built inside them from the 40-bit fraction r: Lem-CellIndex, labelAt against the
      -- descent, its ancestors and cell boxes, and Prop-NeighbourLabels.
      rBoxLaws :: (String -> String) -> Integer -> Natural -> Natural -> [(Dyadic, Dyadic)] -> IO ()
      rBoxLaws at r dD p hulls = case (rootBoxR hulls, rootBoxRPlus hulls) of
        (Right rb, Right rp) -> do
          let inside b = [addD a (mkDyadic r (k - 40)) | (a, k) <- zip (rbCorners b) (rbExponents b)]
              pt = inside rb
          check (at "Lem-CellIndex holds for R+")
            (and [cellIndexMod a k p xj == cellIndex a k p xj | (a, k, xj) <- zip3 (rbCorners rp) (rbExponents rp) (inside rp)])
          check (at "a point built inside R is in R") (inRoot rb pt)
          check (at "labelAt refuses a point of another arity as AxesMismatch")
            (labelAt rb dD (drop 1 pt) == Left AxesMismatch && labelAt rb dD (pt ++ pt) == Left AxesMismatch)
          let idxOk = and
                [ cellIndexMod a k p xj == cellIndex a k p xj && either (const False) (\i -> i >= 0 && i < 2 ^ p) (cellIndex a k p xj)
                | (a, k, xj) <- zip3 (rbCorners rb) (rbExponents rb) pt
                ]
          check (at "Lem-CellIndex: the display (floor(x 2^(p-k)) - a 2^(p-k)) mod 2^p is the index, in [0, 2^p)") idxOk
          case (labelAt rb dD pt, labelAt rb (dD `div` 2) pt) of
            (Right lab, Right half) -> do
              check (at "labelAt equals the exact midpoint descent, widest side first")
                (heapCodeNatural lab == descentLabel (boxIntervals rb) dD pt)
              check (at "labelAt: the label at a smaller depth is an ancestor") (isAncestorOrSelf half lab && codeDepth lab == dD)
              check (at "cellBox: the point lies in the box of its label, and of the label's ancestor")
                (inRoot (cellBox rb lab) pt && inRoot (cellBox rb half) pt)
            (Left e, _) -> check (at ("labelAt: " ++ renderNumRefusal e)) False
            (_, Left e) -> check (at ("labelAt: " ++ renderNumRefusal e)) False
          neighbourLaws at r "R" rb dD pt
        (Left e, _) -> check (at ("rootBoxR: " ++ renderNumRefusal e)) False
        (_, Left e) -> check (at ("rootBoxRPlus: " ++ renderNumRefusal e)) False
      -- Lem-RootBoxC (i)-(iii) on d axes for the points pts, with the labels of the point y0 (one of pts).
      cubeLaws :: (String -> String) -> Integer -> Int -> [[Dyadic]] -> [Dyadic] -> Natural -> IO ()
      cubeLaws at r d pts y0 dD = case rootBoxC pts of
        Left e -> check (at ("rootBoxC: " ++ renderNumRefusal e)) False
        Right (kK, ck) -> do
          let smaller =
                if kK == 0
                  then Nothing
                  else either (const Nothing) Just (mkRootBox (replicate d (negD (mkDyadic 1 (kK - 1)))) (replicate d kK))
          check (at "Lem-RootBoxC (i): every point in C_K, and K the least such")
            (all (inRoot ck) pts && maybe True (\c -> not (all (inRoot c) pts)) smaller)
          check (at "Lem-RootBoxC (ii): the scheme on C_K bisects the axes in turn")
            (splitAxes ck (fromIntegral (3 * d)) == map fromIntegral (concat (replicate 3 [0 .. d - 1])))
          check (at "labelAt on C_K equals the exact midpoint descent")
            (either (const False) (\lab -> heapCodeNatural lab == descentLabel (boxIntervals ck) dD y0) (labelAt ck dD y0))
          neighbourLaws at r ("C_K, d = " ++ show d) ck dD y0
          let hC = max (fromIntegral d) dD -- a depth h >= d
          forM_ [1, 2 :: Integer] $ \dk -> do
            let grown = mkRootBox (replicate d (negD (mkDyadic 1 (kK + dk)))) (replicate d (kK + dk + 1))
                moved = insertRounds d (fromInteger dk)
                rounds = fromIntegral d * fromInteger dk :: Natural
            case (labelAt ck hC y0, grown) of
              (Right v, Right big) ->
                check (at ("Lem-RootBoxC (iii): on C_(K+" ++ show dk ++ ") the point's label at depth h + " ++ show rounds ++ " is its depth-h label on C_K with " ++ show dk ++ " rounds of turns toward the origin inserted after the first round; the same cell, the same children"))
                  ( labelAt big (hC + rounds) y0 == Right (moved v)
                      && cellBox big (moved v) == cellBox ck v
                      && and [cellBox big (childCode (moved v) s) == cellBox ck (childCode v s) | s <- [False, True]]
                  )
              (Left e, _) -> check (at ("labelAt on C_K: " ++ renderNumRefusal e)) False
              (_, Left e) -> check (at ("C_(K+" ++ show dk ++ "): " ++ renderNumRefusal e)) False
  -- The canaries of the L0-H review (2026-12-09): each passes only if the wrong answer is caught.
  let hull58 = [(mkDyadic 5 0, mkDyadic 8 0)]
      hull03 = [(mkDyadic 0 0, mkDyadic 3 0)]
      box1 a k = mkRootBox [mkDyadic a 0] [k]
      weakOk h = either (const False) (lemRootBoxROk h)
  check "canary: the review's two wrong rules pass Lem-RootBoxR (i), (ii) (e one too large: [0, 16) for the hull [5, 8]; the side always doubled: [0, 8) for [0, 3]) and Dfn-RootBoxR's law refuses both; the right boxes [4, 12) and [0, 4) pass it"
    ( weakOk hull58 (box1 0 4) && weakOk hull03 (box1 0 3)
        && dfnRootBoxR False hull58 /= box1 0 4 && dfnRootBoxR False hull03 /= box1 0 3
        && dfnRootBoxR False hull58 == box1 4 3 && rootBoxR hull58 == box1 4 3
        && dfnRootBoxR False hull03 == box1 0 2 && rootBoxR hull03 == box1 0 2
    )
  check "canary: Lem-CellIndex's display refuses the review's two cases (x = 3/2 outside [0, 1), where it answered 1; the corner 1/4 off the grid of 2^-1, where it answered 1 and the index is 0)"
    ( cellIndexMod (mkDyadic 0 0) 0 1 (mkDyadic 3 (-1)) == Left NotInRoot
        && cellIndexMod (mkDyadic 1 (-2)) 0 1 (mkDyadic 1 (-1)) == Left UnalignedCorner
        && cellIndex (mkDyadic 1 (-2)) 0 1 (mkDyadic 1 (-1)) == Right 0
    )
  forM_ (zip [1 :: Int ..] l0) $ \(t, L0Trial x y z w r dD p) -> do
    let at s = s ++ " (L0 trial " ++ show t ++ ")"
    check (at "dyadics: +, -, *, compare, floor and the round trip agree with exact rationals")
      ( q (addD x y) == q x + q y && q (subD x y) == q x - q y && q (mulD x y) == q x * q y
          && compare x y == compare (q x) (q y) && floorD x == floor (q x)
          && rationalToDyadic (q x) == Just x && mulPow2 x 3 == mulD x (mkDyadic 8 0)
      )
    let hulls = [(min x y, max x y), (min z w, max z w)]
    hullLaws at hulls
    rBoxLaws at r dD p hulls
    cubeLaws at r 2 [[x, y], [z, w], [y, z]] [y, z] dD
    -- Lem-CellIndex's display at ANY corner (the review's SHOULD 3): x, z as corners (rarely on the grid), and x's
    -- corner moved onto the grid of 2^(k - p); the exponent k in [-20, 20].
    let ka = toInteger dD - 20
        s = toInteger p - ka
        insideA = addD x (mkDyadic r (ka - 40))
        onGrid = mulPow2 (mkDyadic (floorD (mulPow2 x s)) 0) (negate s)
        aligned a = denominator (q (mulPow2 a s)) == 1
        displayOk a xx = case cellIndexMod a ka p xx of
          Right dsp -> cellIndex a ka p xx == Right dsp
          Left NotInRoot -> isLeft (cellIndex a ka p xx)
          Left UnalignedCorner -> isRight (cellIndex a ka p xx) && not (aligned a)
          Left _ -> False
        answersOnGrid a xx = isLeft (cellIndex a ka p xx) || not (aligned a) || isRight (cellIndexMod a ka p xx)
    check (at "Lem-CellIndex's display at any corner: it answers only under the lemma's hypotheses (x in [a, a + 2^k), a 2^(p - k) an integer), then it is the index and it does answer; NotInRoot exactly where the index refuses, UnalignedCorner only off the grid")
      (and [displayOk a xx && answersOnGrid a xx | (a, xx) <- [(x, y), (x, insideA), (z, w), (onGrid, insideA), (onGrid, x)]])
    let chull = [(min x y, max x y), (min z w, max z w)]
    case rootCentred chull of
      Left e -> check (at ("rootCentred: " ++ renderNumRefusal e)) False
      Right (kK, ck, a, ab) -> do
        let corners = [map fst chull, map snd chull]
            kids = [childCode a False, childCode a True]
            unitDepth = 2 * fromInteger (kK + 1)
        check (at "rootCentred: K and C_K are rootBoxC's on the hull's corners") (rootBoxC corners == Right (kK, ck))
        check (at "rootCentred: A's box is cellBox of C_K at A and holds both corners") (ab == cellBox ck a && all (inRoot ab) corners)
        check (at "rootCentred: A is the deepest such cell (no child of A holds both corners, or A is a unit cube)")
          (codeDepth a == unitDepth || not (any (\c -> all (inRoot (cellBox ck c)) corners) kids))
    let u = ulpExp x
    check (at "ulpExp: x is a multiple of 2^u, and 2^(u+52) <= |x| < 2^(u+53) for a normal x")
      ( case u of
          Left _ -> False
          Right e ->
            q x == 0 && e == -1074
              || denominator (q x / q (mkDyadic 1 e)) == 1
                && (e == -1074 || (q (mkDyadic 1 (e + 52)) <= abs (q x) && abs (q x) < q (mkDyadic 1 (e + 53))))
      )
    let er = exactFromRational (q x / 3)
        nested n =
          let (lo, hi) = approx er n
              (lo', hi') = approx er (n + 1)
           in q lo <= q x / 3 && q x / 3 < q hi && q hi - q lo == 1 % (2 ^ n) && lo <= lo' && hi' <= hi
    check (at "exact reals: nested intervals of width 2^-n holding the number") (all nested [0 .. 20])
  printf "L0 laws: %d trials (dyadics, ulps, R, R+, C_K and A, Lem-CellIndex, labels against the descent, cell boxes, exact reals)\n" (length l0)
  printf "L0 neighbour laws: %d trials, on R and on C_K (Prop-NeighbourLabels (ii)-(iv), Lem-RootBoxC (iii) at K + 1 and K + 2)\n" (length l0)

  -- The review's SHOULD 2: the laws also on the vectors' own hulls (zero widths, far, below the unit) and on the
  -- test-only edges (subnormals, large, three axes), at each box's corner; and on three axes (3^3 - 1 neighbours).
  forM_ (zip [1 :: Int ..] (l0Hulls ++ l0EdgeHulls)) $ \(t, h) -> do
    let at s = s ++ " (L0 hull " ++ show t ++ ")"
    hullLaws at h
    case rootBoxR h of
      Left e -> check (at ("rootBoxR: " ++ renderNumRefusal e)) False
      Right rb -> do
        let corner = rbCorners rb
        check (at "the box's corner lies in it; its depth-9 label is the descent's; Lem-CellIndex and its display give 0 there")
          ( inRoot rb corner
              && fmap heapCodeNatural (labelAt rb 9 corner) == Right (descentLabel (boxIntervals rb) 9 corner)
              && and [cellIndex a k 7 a == Right 0 && cellIndexMod a k 7 a == Right 0 | (a, k) <- zip (rbCorners rb) (rbExponents rb)]
          )
  let pairsOf (a : b : rest) = (a, b) : pairsOf rest
      pairsOf _ = []
      d3 = pairsOf (l0Trials (mkSplitMix 20261211) 200)
  forM_ (zip [1 :: Int ..] d3) $ \(t, (L0Trial x y z w r dD p, L0Trial x2 y2 z2 _ _ _ _)) -> do
    let at s = s ++ " (L0 d = 3 trial " ++ show t ++ ")"
        hulls = [(min x y, max x y), (min z w, max z w), (min x2 y2, max x2 y2)]
    hullLaws at hulls
    rBoxLaws at r dD p hulls
    cubeLaws at r 3 [[x, y, z], [w, x2, y2], [y, z2, x2]] [y, z2, x2] dD
  printf "L0 hull laws: %d hulls (the vectors' %d, %d edges); d = 3: %d trials (R, R+, C_K, Prop-NeighbourLabels, Lem-RootBoxC (iii))\n"
    (length l0Hulls + length l0EdgeHulls) (length l0Hulls) (length l0EdgeHulls) (length d3)

  -- The Fable's finding 3: a hull is the data's, so R and R+ refuse a coordinate that is no double at any width, axis
  -- by axis as the Scala's L0.rootBoxHull (an inverted axis first, then the minimum, then the maximum).
  let nd = mkDyadic (2 ^ (53 :: Int) + 1) 0
      nd3 = mkDyadic (2 ^ (53 :: Int) + 3) 0
      one = mkDyadic 1 0
  check "rootBoxR and R+ refuse a hull coordinate that is no double, of any width, in the Scala's order"
    ( rootBoxR [(nd, nd3)] == Left (NotADouble nd) && rootBoxRPlus [(one, nd3)] == Left (NotADouble nd3)
        && rootBoxR [(one, one), (nd3, nd)] == Left (HullInverted 1) && rootBoxR [(one, one), (nd, nd3)] == Left (NotADouble nd)
        && isRight (rootCentred [(nd, nd3)])
    )

  -- The Fable's finding 5 (i): doubleFromBits against GHC's own reading of the bits (castWord64ToDouble, then
  -- toRational, exact on a finite double), on drawn words with the exponent field as drawn, 0 and 2047.
  let bitWords = fst (listOf 3000 nextWord64 (mkSplitMix 20261212))
  forM_ (zip [1 :: Int ..] bitWords) $ \(t, w) ->
    forM_ [0, 1, 2] $ \v -> do
      let b = bitsWithField v w
          x = castWord64ToDouble (fromIntegral b)
          finite = not (isNaN x || isInfinite x)
      check ("doubleFromBits: a finite pattern is GHC's double exactly, and a double to ulpExp; an infinity or a NaN is NotFinite (bits trial " ++ show t ++ ")")
        ( case doubleFromBits b of
            Right dy -> finite && dyadicToRational dy == toRational x && isRight (ulpExp dy)
            Left (NotFinite _) -> not finite
            Left _ -> False
        )
  check "doubleFromBits: -0.0 is (0, 0), as the Scala's Dyadic.of reads it; 2^64 is no pattern"
    (doubleFromBits 0x8000000000000000 == Right (mkDyadic 0 0) && doubleFromBits (2 ^ (64 :: Int)) == Left (BadBits (2 ^ (64 :: Int))))
  printf "DOUBLE laws: %d words, 3 exponent fields each\n" (length bitWords)

  -- The Fable's finding 6: one heap-code type across the levels; L1mdeT4's Code and L0's HeapCode are one label.
  let codes = [1 .. 4096] ++ [2 ^ (70 :: Int) + 12345, 2 ^ (100 :: Int) - 1]
  check "codeOfHeap and heapOfCode are inverse on the codes >= 1, and a code below 1 is refused"
    (all (\c -> fmap codeOfHeap (heapOfCode c) == Right c) codes && all (isLeft . heapOfCode) [0, -1, -7])
  check "turns, depth and ancestry agree on Code (L1mdeCore, L1mdeT4) and HeapCode (L1mdeNumbers)"
    ( and [turns c == codeTurns h && depth c == fromIntegral (codeDepth h) | c <- codes, Right h <- [heapOfCode c]]
        && and [isAncOrSelf a b == isAncestorOrSelf ha hb | a <- [1 .. 64], b <- [1 .. 512], Right ha <- [heapOfCode a], Right hb <- [heapOfCode b]]
    )

  -- The guard, then the frame: every vector file against its committed copy (vectors/, overlaid into the clone).
  vfs <- case vectorFiles of
    Left e -> do
      check ("the vector files build: " ++ renderRefusal e) False
      pure []
    Right fs -> pure fs
  let paths = map (relPathString . vfPath) vfs
  check "the guard: every committed vector is one this suite writes" (all (`elem` paths) committedVectors)
  check "the guard: a committed file that is missing FAILs, a file not yet committed is VECTOR-NEW, an unreadable one FAILs"
    ( isJust (guardFailure True "L0/x.json" Missing) && isNothing (guardFailure False "L0/x.json" Missing)
        && isJust (guardFailure False "L0/x.json" (Unreadable "e")) && isNothing (guardFailure True "L0/x.json" Same)
    )
  forM_ vfs $ \vf -> do
    let path = relPathString (vfPath vf)
    case parseFile (fileText vf) of
      Left pe -> check ("the vector " ++ path ++ " parses back to its value: " ++ show pe) False
      Right v -> check ("the vector " ++ path ++ " parses back to its value") (v == vfValue vf)
    verdict <- verifyCommitted "vectors" vf
    case guardFailure (path `elem` committedVectors) path verdict of
      Just why -> check why False
      Nothing -> when (verdict == Missing) (putStrLn ("VECTOR-NEW " ++ path))
  emitVectors vfs

  k <- readIORef failures
  if k == 0
    then putStrLn "T4REF all checks passed"
    else do
      printf "T4REF %d checks failed\n" k
      exitFailure
