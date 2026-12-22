-- SPDX-License-Identifier: Apache-2.0
-- Copyright 2026 The SparkDensityTree Authors
{-# LANGUAGE StrictData #-}
{-# OPTIONS_GHC -Wall -Werror=incomplete-patterns -Werror=incomplete-record-updates #-}
{-
L0 of the L1MDE spines, NUMBERS AND ADDRESSES (leg 2; the book's Dfn-RootBoxR, Lem-RootBoxR, Dfn-RootBoxC,
Lem-RootBoxC, Lem-CellIndex). Written near-bijectively, so its Lean twin (layer C) is mechanical: Integer and Natural
only, plain data, structural recursion, no type classes of our own.

- Dyadic m 2^k in ONE canonical form: m odd, or (m, k) = (0, 0) (vectors/README.md). Every finite double is one;
  doubleFromBits reads a double's IEEE 754 bit pattern as its dyadic, the one place a float enters (the Scala's
  Dyadic.of), and refuses an infinity or a NaN.
- HeapCode: a cell's label, root 1, children 2v and 2v + 1 (the cross-spine label; S5).
- RootBox: a half-open box prod_j [a_j, a_j + 2^(k_j)) as (corners, exponents). rootBoxR is Dfn-RootBoxR from the box
  hull, rootBoxRPlus its R+ (Rmk-Bursts). A hull is the data's hull, so its coordinates are doubles: one that is no
  double is refused (NotADouble), axis by axis, as the Scala's L0.rootBoxHull refuses; on a zero width e_j is the
  exponent of the ulp of m_j (About R), ulpExp. rootBoxC is Dfn-RootBoxC (the centred cube C_K) from the points;
  rootCentred adds the encoding's A (Rmk-RootChoice) and A's box, cellBox: the root the Scala's rootOf "centred" uses.
- HALF-OPEN: every box of the spines (a root R, R+ or C_K, A's box, a cell's box) is prod_j [a_j, a_j + 2^(k_j)):
  inRoot, cellIndex and labelAt refuse a point on an upper face. A box closed on its upper face (Lean F's
  Locate.bookCell, closed at the root box's top face) never meets the data: Dfn-RootBoxR and R+ give
  M_j < a_j + 2^(k_j) (Lem-RootBoxR (i), the doubling rule), Dfn-RootBoxC gives x_j < 2^K (Lem-RootBoxC (i)), and
  A's box holds the hull's corners; so the closed and the half-open readings agree on every data point (Spec.hs, the
  half-open law; vectors/L0/cell.json, inRoot on the upper faces).
- cellIndex is Lem-CellIndex's definition floor((x - a) 2^(p - k)), exact; cellIndexMod is its display, the
  integer form the Scala computes in 64 bits; Spec.hs checks that they agree (the lemma, on generated points).
- splitAxes is the regular scheme's order, first widest side, ties to the lowest axis; labelAt reads the heap code
  of a point's depth-D cell from its integer cell indices, with no midpoint (Lem-RootBoxR (iii)). It takes any dyadic
  point (geometry, not data: L1 labels points that are no double); the Scala's labelAt takes doubles only
  (vectors/README.md, the domains).
- Prop-NeighbourLabels on the labels alone, no geometry: axisCounts is n_i(j), labelCoords is (ii)'s grid coordinates
  c(u) of a label, coordsLabel its inverse (the digits interleaved along the split axes; a coordinate off the grid
  refused), neighbourLabels is (iii), the labels of c(u) + e, e in { -1, 0, 1 }^d minus 0, inside the grid.
- ExactReal: a function from n to a nested dyadic interval of width 2^-n. It has no order: an exact real is refined,
  never decided on (R8); every decision is on Integer, Rational or Dyadic.
-}
module L1mdeNumbers
  ( -- * Dyadic numbers
    Dyadic
  , mkDyadic
  , dyadicParts
  , dyadicToRational
  , rationalToDyadic
  , addD
  , subD
  , negD
  , mulD
  , mulPow2
  , floorD
  , doubleFromBits
    -- * Heap codes
  , HeapCode
  , mkHeapCode
  , heapCodeNatural
  , rootCode
  , childCode
  , codeDepth
  , codeTurns
  , isAncestorOrSelf
  , commonAncestor
    -- * Root boxes
  , RootBox
  , mkRootBox
  , rbCorners
  , rbExponents
  , ulpExp
  , rootBoxR
  , rootBoxRPlus
  , rootBoxC
  , rootCentred
  , cellBox
  , inRoot
    -- * Cell indices and labels
  , cellIndex
  , cellIndexMod
  , splitAxes
  , labelAt
    -- * Neighbour labels
  , axisCounts
  , labelCoords
  , coordsLabel
  , neighbourLabels
    -- * Exact reals
  , ExactReal
  , exactFromRational
  , approx
    -- * Refusals and JSON
  , NumRefusal (..)
  , renderNumRefusal
  , objJ
  , dyadicJ
  , heapCodeJ
  , rootBoxJ
  , integerJ
  ) where

import Data.List (foldl', transpose)
import qualified Data.Map.Strict as M
import Data.Ratio (denominator, numerator, (%))
import L1mdeVector (JValue (..), VecRefusal, mkFields, mkJText)
import Numeric.Natural (Natural)

-- Dyadic numbers -------------------------------------------------------------------------------------

-- | m 2^k, canonical: m odd, or m = 0 and k = 0.
data Dyadic = Dyadic Integer Integer
  deriving (Eq, Show)

-- | Any (m, k) to its canonical form.
mkDyadic :: Integer -> Integer -> Dyadic
mkDyadic m k
  | m == 0 = Dyadic 0 0
  | even m = mkDyadic (m `quot` 2) (k + 1)
  | otherwise = Dyadic m k

dyadicParts :: Dyadic -> (Integer, Integer)
dyadicParts (Dyadic m k) = (m, k)

dyadicToRational :: Dyadic -> Rational
dyadicToRational (Dyadic m k)
  | k >= 0 = fromInteger (m * 2 ^ k)
  | otherwise = m % (2 ^ negate k)

-- | A rational whose denominator is a power of two, as a dyadic.
rationalToDyadic :: Rational -> Maybe Dyadic
rationalToDyadic r = case log2Exact (denominator r) of
  Just e -> Just (mkDyadic (numerator r) (negate e))
  Nothing -> Nothing

log2Exact :: Integer -> Maybe Integer
log2Exact n
  | n == 1 = Just 0
  | n > 1 && even n = (+ 1) <$> log2Exact (n `quot` 2)
  | otherwise = Nothing

instance Ord Dyadic where
  compare a b = compare (dyadicToRational a) (dyadicToRational b)

addD :: Dyadic -> Dyadic -> Dyadic
addD (Dyadic m1 k1) (Dyadic m2 k2) = mkDyadic (m1 * 2 ^ (k1 - k) + m2 * 2 ^ (k2 - k)) k
  where
    k = min k1 k2

negD :: Dyadic -> Dyadic
negD (Dyadic m k) = Dyadic (negate m) k

subD :: Dyadic -> Dyadic -> Dyadic
subD a b = addD a (negD b)

mulD :: Dyadic -> Dyadic -> Dyadic
mulD (Dyadic m1 k1) (Dyadic m2 k2) = mkDyadic (m1 * m2) (k1 + k2)

-- | x 2^e.
mulPow2 :: Dyadic -> Integer -> Dyadic
mulPow2 (Dyadic m k) e = mkDyadic m (k + e)

-- | The greatest integer at most x.
floorD :: Dyadic -> Integer
floorD (Dyadic m k)
  | k >= 0 = m * 2 ^ k
  | otherwise = m `div` (2 ^ negate k)

-- | The finite double whose IEEE 754 binary64 bit pattern is b (the sign bit, 11 exponent bits, 52 fraction bits f),
-- as a dyadic: f 2^-1074 for the exponent field 0 (zero and the subnormals), (2^52 + f) 2^(E - 1075) for a normal
-- field E; both zeros are (0, 0), as the Scala's Dyadic.of reads -0.0. Refused: a pattern outside [0, 2^64), and the
-- field 2047 (an infinity or a NaN, no finite double).
doubleFromBits :: Natural -> Either NumRefusal Dyadic
doubleFromBits b
  | b >= 2 ^ (64 :: Int) = Left (BadBits b)
  | field == 2047 = Left (NotFinite b)
  | otherwise = Right (mkDyadic (if b >= 2 ^ (63 :: Int) then negate m else m) k)
  where
    field = toInteger ((b `div` 2 ^ (52 :: Int)) `mod` 2048)
    frac = toInteger (b `mod` 2 ^ (52 :: Int))
    (m, k) = if field == 0 then (frac, -1074) else (frac + 2 ^ (52 :: Int), field - 1075)

-- | The integer 2^e as a dyadic.
pow2D :: Integer -> Dyadic
pow2D = Dyadic 1

-- | x is an integer: in the canonical form, k >= 0 (zero is (0, 0)).
isIntegralD :: Dyadic -> Bool
isIntegralD (Dyadic _ k) = k >= 0

-- | The bits of a positive integer: 2^(b-1) <= n < 2^b.
bitLength :: Integer -> Integer
bitLength n
  | n <= 0 = 0
  | otherwise = 1 + bitLength (n `quot` 2)

-- Heap codes -----------------------------------------------------------------------------------------

-- | A cell's label: root 1, children 2v (left, the lower half) and 2v + 1 (right).
newtype HeapCode = HeapCode Natural
  deriving (Eq, Ord, Show)

mkHeapCode :: Integer -> Either NumRefusal HeapCode
mkHeapCode n
  | n >= 1 = Right (HeapCode (fromInteger n))
  | otherwise = Left (BadHeapCode n)

heapCodeNatural :: HeapCode -> Natural
heapCodeNatural (HeapCode v) = v

rootCode :: HeapCode
rootCode = HeapCode 1

-- | The left (False) or right (True) child.
childCode :: HeapCode -> Bool -> HeapCode
childCode (HeapCode v) right = HeapCode (2 * v + (if right then 1 else 0))

codeDepth :: HeapCode -> Natural
codeDepth (HeapCode v) = go v
  where
    go x
      | x <= 1 = 0
      | otherwise = 1 + go (x `quot` 2)

-- | v's turns from the root, the first turn first (True: right, the upper half).
codeTurns :: HeapCode -> [Bool]
codeTurns (HeapCode v0) = go v0 []
  where
    go v acc
      | v <= 1 = acc
      | otherwise = go (v `quot` 2) (odd v : acc)

-- | a is b or one of its ancestors.
isAncestorOrSelf :: HeapCode -> HeapCode -> Bool
isAncestorOrSelf a@(HeapCode va) b@(HeapCode vb) =
  codeDepth b >= codeDepth a && vb `quot` (2 ^ (codeDepth b - codeDepth a)) == va

-- | The deepest common ancestor of two cells of one depth: their common prefix (the Scala's
-- ExactRootBox.commonAncestor).
commonAncestor :: HeapCode -> HeapCode -> Either NumRefusal HeapCode
commonAncestor a@(HeapCode va) b@(HeapCode vb)
  | codeDepth a /= codeDepth b = Left DepthMismatch
  | otherwise = Right (go va vb)
  where
    go x y = if x == y then HeapCode x else go (x `quot` 2) (y `quot` 2)

-- Root boxes -----------------------------------------------------------------------------------------

-- | prod_j [a_j, a_j + 2^(k_j)): corners and exponents, one per axis, d >= 1.
data RootBox = RootBox [Dyadic] [Integer]
  deriving (Eq, Show)

mkRootBox :: [Dyadic] -> [Integer] -> Either NumRefusal RootBox
mkRootBox as ks
  | null as = Left NoAxes
  | length as /= length ks = Left AxesMismatch
  | otherwise = Right (RootBox as ks)

rbCorners :: RootBox -> [Dyadic]
rbCorners (RootBox as _) = as

rbExponents :: RootBox -> [Integer]
rbExponents (RootBox _ ks) = ks

-- | The exponent of the unit in the last place of the finite double whose value is d (Java's Math.ulp): E - 52 for
-- a normal double with 2^E <= |d| < 2^(E+1), and -1074 for zero and the subnormals. Refused when d is no double.
ulpExp :: Dyadic -> Either NumRefusal Integer
ulpExp d@(Dyadic m k)
  | m == 0 = Right (-1074)
  | b > 53 || k < -1074 || e > 1023 = Left (NotADouble d)
  | e < -1022 = Right (-1074)
  | k < e - 52 = Left (NotADouble d)
  | otherwise = Right (e - 52)
  where
    b = bitLength (abs m)
    e = k + b - 1

-- | Dfn-RootBoxR from the box hull, one (m_j, M_j) per axis: e_j the least integer with 2^(e_j) > w_j,
-- a_j = 2^(e_j) floor(m_j / 2^(e_j)), the side 2^(e_j), doubled once if M_j >= a_j + 2^(e_j). On an axis of zero
-- width e_j is the exponent of the ulp of m_j, the data's resolution there (the book's "About R"; the Scala's
-- ExactRootBox.fromHull). The hull is the data's, so its coordinates are doubles on every axis, of any width.
rootBoxR :: [(Dyadic, Dyadic)] -> Either NumRefusal RootBox
rootBoxR = rootBoxHull False

-- | R+ of Rmk-Bursts: Dfn-RootBoxR with each e_j replaced by max(e_j, 0) (the Scala's fromHull with unitFloor).
rootBoxRPlus :: [(Dyadic, Dyadic)] -> Either NumRefusal RootBox
rootBoxRPlus = rootBoxHull True

-- | Refused axis by axis in order, as the Scala's L0.rootBoxHull: an inverted axis, then a minimum, then a maximum that
-- is no double; then no axis.
rootBoxHull :: Bool -> [(Dyadic, Dyadic)] -> Either NumRefusal RootBox
rootBoxHull unitFloor hull = do
  axes <- traverse axis (zip [0 ..] hull)
  mkRootBox (map fst axes) (map snd axes)
  where
    axis :: (Natural, (Dyadic, Dyadic)) -> Either NumRefusal (Dyadic, Integer)
    axis (j, (lo, hi))
      | hi < lo = Left (HullInverted j)
      | otherwise = do
          _ <- ulpExp lo
          _ <- ulpExp hi
          e0 <-
            if hi == lo
              then ulpExp lo
              else let (wm, wk) = dyadicParts (subD hi lo) in Right (wk + bitLength wm) -- 2^(e-1) <= w < 2^e
          let e = if unitFloor then max e0 0 else e0
              a = mkDyadic (floorD (mulPow2 lo (negate e))) e
              k = if hi >= addD a (pow2D e) then e + 1 else e
          Right (a, k)

-- | Dfn-RootBoxC from the points: k_j = floor(x_j) the unit cube's coordinate, K the least K >= 0 with
-- 2^K >= max_j max(kmax_j + 1, -kmin_j); the cube C_K = [-2^K, 2^K)^d, corners -2^K and exponents K + 1.
rootBoxC :: [[Dyadic]] -> Either NumRefusal (Integer, RootBox)
rootBoxC [] = Left NoPoints
rootBoxC pts@(p0 : _)
  | null p0 = Left NoAxes
  | any ((/= length p0) . length) pts = Left AxesMismatch
  | otherwise = do
      let cols = [axisRange u us | u : us <- transpose (map (map floorD) pts)]
          t = maximum (0 : [max (hi + 1) (negate lo) | UnitRange lo hi <- cols])
          kK = leastPow t 0
      rb <- mkRootBox (map (const (negD (pow2D kK))) p0) (map (const (kK + 1)) p0)
      Right (kK, rb)
  where
    leastPow t k = if 2 ^ k >= t then k else leastPow t (k + 1)

-- | One axis's least and greatest unit coordinate (strict fields: a fold over a large sample builds no thunks).
data UnitRange = UnitRange Integer Integer

axisRange :: Integer -> [Integer] -> UnitRange
axisRange u0 = foldl' (\(UnitRange lo hi) u -> UnitRange (min lo u) (max hi u)) (UnitRange u0 u0)

-- | The pipeline's centred root (Rmk-RootChoice, the encoding; the Scala's ExactRootBox.rootOf "centred"): K and C_K
-- of Dfn-RootBoxC from the hull's two corners, A the deepest cell of C_K's scheme that holds the unit cubes of both
-- corners (so of every point of the hull), and A's box.
rootCentred :: [(Dyadic, Dyadic)] -> Either NumRefusal (Integer, RootBox, HeapCode, RootBox)
rootCentred hull = case [j | (j, (lo, hi)) <- zip [0 ..] hull, hi < lo] of
  (j : _) -> Left (HullInverted j)
  [] -> do
    let mins = map fst hull
        maxs = map snd hull
    (kK, ck) <- rootBoxC [mins, maxs]
    let unitDepth = fromInteger (toInteger (length hull) * (kK + 1)) -- L_n = d (K + 1), Lem-RootBoxC (v)
    lo <- labelAt ck unitDepth mins
    hi <- labelAt ck unitDepth maxs
    a <- commonAncestor lo hi
    Right (kK, ck, a, cellBox ck a)

-- | The box of node v of the regular scheme on rb (the Scala's ExactRootBox.subBox): each of v's turns halves its
-- axis, a right turn moving the corner up by the new side. Axis by axis, over that axis's turns in order, with a
-- strict accumulator.
cellBox :: RootBox -> HeapCode -> RootBox
cellBox rb@(RootBox as0 ks0) v = RootBox [a | AxisSide a _ <- sides] [k | AxisSide _ k <- sides]
  where
    steps = zip (splitAxes rb (codeDepth v)) (codeTurns v)
    sides = [foldl' halve (AxisSide a k) [right | (j, right) <- steps, j == i] | (i, a, k) <- zip3 [0 ..] as0 ks0]
    halve (AxisSide a k) right = AxisSide (if right then addD a (pow2D (k - 1)) else a) (k - 1)

-- | One axis of a cell's box: its corner and exponent (strict fields).
data AxisSide = AxisSide Dyadic Integer

-- | x lies in the box: a_j <= x_j < a_j + 2^(k_j) on every axis.
inRoot :: RootBox -> [Dyadic] -> Bool
inRoot (RootBox as ks) x =
  length x == length as && and (zipWith3 (\a k xj -> a <= xj && xj < addD a (pow2D k)) as ks x)

-- Cell indices and labels ----------------------------------------------------------------------------

-- | Lem-CellIndex's definition on one axis: after p bisections the index floor((x - a) 2^(p - k)), for
-- a <= x < a + 2^k.
cellIndex :: Dyadic -> Integer -> Natural -> Dyadic -> Either NumRefusal Integer
cellIndex a k p x
  | x < a || x >= addD a (pow2D k) = Left NotInRoot
  | otherwise = Right (floorD (mulPow2 (subD x a) (toInteger p - k)))

-- | Lem-CellIndex's display: (floor(x 2^(p - k)) - a 2^(p - k)) mod 2^p, p >= 1; the integer form the Scala computes.
-- No subtraction x - a. Answered only under the lemma's hypotheses, refused as cellIndex refuses otherwise: x in
-- [a, a + 2^k), and a 2^(p - k) an integer (the lemma says it is one for the boxes of Dfn-RootBoxR and Dfn-RootBoxC).
cellIndexMod :: Dyadic -> Integer -> Natural -> Dyadic -> Either NumRefusal Integer
cellIndexMod a k p x
  | p < 1 = Left NeedOneBisection
  | x < a || x >= addD a (pow2D k) = Left NotInRoot
  | not (isIntegralD (mulPow2 a s)) = Left UnalignedCorner
  | otherwise = Right ((floorD (mulPow2 x s) - floorD (mulPow2 a s)) `mod` (2 ^ p))
  where
    s = toInteger p - k

-- | The first n axes the regular scheme bisects: the first widest side (the largest current exponent), ties to
-- the lowest axis; each bisection lowers that axis's exponent by one.
splitAxes :: RootBox -> Natural -> [Natural]
splitAxes (RootBox _ ks0) n0 = go n0 ks0
  where
    go :: Natural -> [Integer] -> [Natural]
    go 0 _ = []
    go n ks = case widest ks of
      Nothing -> []
      Just j -> j : go (n - 1) [if i == j then k - 1 else k | (i, k) <- zip [0 ..] ks]
    widest :: [Integer] -> Maybe Natural
    widest ks = case zip [0 ..] ks of
      [] -> Nothing
      z : zs -> Just (fst (foldl' (\b c -> if snd c > snd b then c else b) z zs))

-- | The heap code of x's cell at depth D: the bits, in the scheme's order, are the last bits of the axis's cell
-- index after its c-th bisection (left, 0, is the lower half). Refused for a point of another arity, and outside the
-- box.
labelAt :: RootBox -> Natural -> [Dyadic] -> Either NumRefusal HeapCode
labelAt rb@(RootBox as ks) depth x
  | length x /= length as = Left AxesMismatch
  | not (inRoot rb x) = Left NotInRoot
  | otherwise = do
      let axisData = M.fromList (zip [0 ..] (zip3 as ks x))
          axes = splitAxes rb depth
      bits <- traverse (bitAt axisData) (zip axes (runningCounts axes))
      Right (HeapCode (foldl' (\v b -> 2 * v + b) 1 bits))
  where
    bitAt axisData (j, c) = case M.lookup j axisData of
      Nothing -> Left AxesMismatch
      Just (a, k, xj) -> fromInteger . (`mod` 2) <$> cellIndex a k c xj

-- | For each position, how many times its axis has occurred so far, itself included.
runningCounts :: [Natural] -> [Natural]
runningCounts = go M.empty
  where
    go _ [] = []
    go m (j : js) = let c = M.findWithDefault 0 j m + 1 in c : go (M.insert j c m) js

-- Neighbour labels -----------------------------------------------------------------------------------

-- | n_i(j) of Prop-NeighbourLabels, one per axis i: how many of the first j split axes are i, so that the cells of
-- depth j have the side 2^(k_i - n_i(j)) on axis i and the grid of (i) has 2^(n_i(j)) of them along it.
axisCounts :: RootBox -> Natural -> [Natural]
axisCounts rb j = [foldl' (\n a -> if a == i then n + 1 else n) 0 axes | (i, _) <- zip [0 ..] (rbExponents rb)]
  where
    axes = splitAxes rb j

-- | Prop-NeighbourLabels (ii): the grid coordinates c(u) of the node u, one per axis; c_i(u) is the integer whose
-- binary digits, most significant first, are u's turns b_t with iota_t = i, in the order of t (right is 1).
labelCoords :: RootBox -> HeapCode -> [Integer]
labelCoords rb u = [digits [b | (a, b) <- steps, a == i] | (i, _) <- zip [0 ..] (rbExponents rb)]
  where
    steps = zip (splitAxes rb (codeDepth u)) (codeTurns u)
    digits :: [Bool] -> Integer
    digits = foldl' (\acc bit -> 2 * acc + (if bit then 1 else 0)) 0

-- | Prop-NeighbourLabels (ii), the inverse: the node of depth j, the length of axes (iota_1, ..., iota_j), whose turns
-- interleave the digits of c_1, ..., c_d along the axes, each c_i most significant first; the last digit of c_i falls
-- on the last t with iota_t = i. No range check here: coordsLabel refuses a coordinate off the grid.
interleaveCoords :: [Natural] -> [Integer] -> HeapCode
interleaveCoords axes cs = HeapCode (2 ^ j + sum [spread (reverse (positions i)) c | (i, c) <- zip [0 ..] cs])
  where
    j = fromIntegral (length axes) :: Natural
    positions :: Natural -> [Natural]
    positions i = [t | (t, a) <- zip [1 ..] axes, a == i]
    -- the positions last first, each taking the next least significant digit of c, at the bit j - t of the code
    spread :: [Natural] -> Integer -> Natural
    spread [] _ = 0
    spread (t : ts) c = fromInteger (c `mod` 2) * 2 ^ (j - t) + spread ts (c `div` 2)

-- | Prop-NeighbourLabels (ii): the node of depth j whose grid coordinates are cs. Refused unless cs has one
-- coordinate per axis, each in [0, 2^(n_i(j))).
coordsLabel :: RootBox -> Natural -> [Integer] -> Either NumRefusal HeapCode
coordsLabel rb j cs
  | length cs /= length ns = Left AxesMismatch
  | otherwise = case [(i, c, n) | (i, c, n) <- zip3 [0 ..] cs ns, c < 0 || c >= 2 ^ n] of
      (i, c, n) : _ -> Left (OffGrid i c n)
      [] -> Right (interleaveCoords (splitAxes rb j) cs)
  where
    ns = axisCounts rb j

-- | Prop-NeighbourLabels (iii): the labels of the cells whose closures meet the closure of u's cell, those of
-- c(u) + e for e in { -1, 0, 1 }^d minus 0 with c(u) + e in the grid, at most 3^d - 1; computed from the label alone.
-- In the order of e: the first axis varying slowest, -1 before 0 before 1.
neighbourLabels :: RootBox -> HeapCode -> [HeapCode]
neighbourLabels rb u = [interleaveCoords axes v | v <- gridAround c (axisCounts rb j), v /= c]
  where
    j = codeDepth u
    axes = splitAxes rb j
    c = labelCoords rb u

-- | The vectors c + e, e in { -1, 0, 1 }^d, with 0 <= c_i + e_i < 2^(n_i) on every axis, the first axis varying slowest.
gridAround :: [Integer] -> [Natural] -> [[Integer]]
gridAround (c : cs) (n : ns) = [x : xs | x <- [c - 1, c, c + 1], 0 <= x, x < 2 ^ n, xs <- gridAround cs ns]
gridAround _ _ = [[]]

-- Exact reals ----------------------------------------------------------------------------------------

-- | n to a dyadic interval [lo, hi] of width 2^-n, nested in n. No Ord: refined, never decided on (R8).
newtype ExactReal = ExactReal (Natural -> (Dyadic, Dyadic))

-- | A rational's binary intervals: lo_n = floor(r 2^n) / 2^n, hi_n = lo_n + 2^-n.
exactFromRational :: Rational -> ExactReal
exactFromRational r = ExactReal $ \n ->
  let lo = floor (r * fromInteger (2 ^ n)) :: Integer
   in (mkDyadic lo (negate (toInteger n)), mkDyadic (lo + 1) (negate (toInteger n)))

approx :: ExactReal -> Natural -> (Dyadic, Dyadic)
approx (ExactReal f) = f

-- Refusals and JSON ----------------------------------------------------------------------------------

data NumRefusal
  = BadHeapCode Integer
  | NoAxes
  | NoPoints
  | AxesMismatch
  | HullInverted Natural
  | NotADouble Dyadic
  | DepthMismatch
  | NotInRoot
  | NeedOneBisection
  | UnalignedCorner
  | OffGrid Natural Integer Natural
  | BadBits Natural
  | NotFinite Natural
  deriving (Eq, Show)

renderNumRefusal :: NumRefusal -> String
renderNumRefusal r = case r of
  BadHeapCode n -> "a heap code is at least 1, got " ++ show n
  NoAxes -> "a box needs at least one axis"
  NoPoints -> "the centred cube needs at least one point"
  AxesMismatch -> "the axes disagree in number"
  HullInverted j -> "axis " ++ show j ++ ": the hull's maximum is below its minimum"
  NotADouble (Dyadic m k) -> show m ++ " 2^" ++ show k ++ " is no finite double (a zero width takes its ulp)"
  DepthMismatch -> "a common ancestor needs two cells of one depth"
  NotInRoot -> "the point lies outside the root box"
  NeedOneBisection -> "Lem-CellIndex's display needs p >= 1"
  UnalignedCorner -> "Lem-CellIndex's display needs a 2^(p - k) to be an integer (the corner on the grid of 2^(k - p))"
  OffGrid i c n -> "axis " ++ show i ++ ": the grid coordinate " ++ show c ++ " lies outside [0, 2^" ++ show n ++ ")"
  BadBits b -> "a double's bit pattern lies in [0, 2^64), got " ++ show b
  NotFinite b -> "the bit pattern " ++ show b ++ " is an infinity or a NaN, no finite double"

integerJ :: Integer -> Either VecRefusal JValue
integerJ n = JStr <$> mkJText (show n)

-- | An object from its fields (keys sorted by the writer).
objJ :: [(String, Either VecRefusal JValue)] -> Either VecRefusal JValue
objJ kvs = do
  fs <- traverse (\(k, ev) -> (,) <$> mkJText k <*> ev) kvs
  JObj <$> mkFields fs

-- | {"k": "<decimal>", "m": "<decimal>"} (vectors/README.md).
dyadicJ :: Dyadic -> Either VecRefusal JValue
dyadicJ (Dyadic m k) = objJ [("k", integerJ k), ("m", integerJ m)]

heapCodeJ :: HeapCode -> Either VecRefusal JValue
heapCodeJ (HeapCode v) = integerJ (toInteger v)

-- | {"corners": [dyadic...], "exponents": ["<decimal>"...]}.
rootBoxJ :: RootBox -> Either VecRefusal JValue
rootBoxJ (RootBox as ks) =
  objJ [("corners", JArr <$> traverse dyadicJ as), ("exponents", JArr <$> traverse integerJ ks)]
