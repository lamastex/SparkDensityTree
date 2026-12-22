-- SPDX-License-Identifier: Apache-2.0
-- Copyright 2026 The SparkDensityTree Authors
{-# LANGUAGE StrictData #-}
{-# OPTIONS_GHC -Wall -Werror=incomplete-patterns -Werror=incomplete-record-updates #-}
{-
The shared vector format of the L1MDE spines and its writer (leg 1; the format is documented in
vectors/README.md). The Haskell writes one JSON vector set per level; the Scala specs and Lean #eval read it.

CANONICAL JSON. One byte string per value, so a vector file's bytes and sha256 are a function of its value:
no whitespace; object keys sorted by code point and unique; integers as JSON numbers only in the range where
every reader holds them exactly, |n| <= 2^53 - 1 (larger integers, heap codes and dyadic mantissas are
strings, by the format's own fields); strings in ASCII, every character outside 0x20-0x7E written as
\u followed by four lowercase hex digits (a surrogate pair above 0xFFFF), and only '"' and '\' as two-character
escapes. A file is the value followed by one newline. parseFile accepts exactly that form and refuses
anything else loudly, so render and parse are inverse on canonical bytes (the round-trip law in Spec.hs).

THE FRAME (the transport agreed between the Haskell writer and its readers): the
haskell build returns only its log, so the test suite prints each vector file as
  VECTOR-BEGIN <relpath> <bytes> <sha256>
  <the file's bytes>
  VECTOR-END
and, after the last file, VECTORS-DONE <count>. The build tooling that reads this frame writes the files and
refuses a broken frame.
THE GUARD: verifyCommitted compares a committed file (overlaid into the build's clone) byte for byte with
what the Haskell writes, so git and the Haskell cannot drift.

SHA-256 is written here over base (FIPS 180-4), checked in Spec.hs against the standard's test vectors.
-}
module L1mdeVector
  ( -- * Values
    JValue (..)
  , SafeInt
  , mkSafeInt
  , safeIntValue
  , JText
  , mkJText
  , jTextString
  , Fields
  , mkFields
  , fieldsList
  , VecRefusal (..)
  , renderRefusal
    -- * Canonical bytes
  , render
  , renderFile
  , ParseError (..)
  , parseFile
    -- * Files and the frame
  , RelPath
  , mkRelPath
  , relPathString
  , VectorFile (..)
  , fileText
  , fileBytes
  , frame
  , framesDone
  , emitVectors
  , Verdict (..)
  , verifyCommitted
    -- * SHA-256
  , sha256
  , sha256Hex
  , asciiBytes
  ) where

import Control.Exception (IOException, try)
import Data.Bits (complement, rotateR, shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as B
import Data.Char (chr, isDigit, ord)
import Data.List (foldl', zipWith4)
import qualified Data.Map.Strict as M
import Data.Word (Word32, Word8)
import System.IO (hFlush, stdout)
import System.IO.Error (isDoesNotExistError)

-- | An integer every reader holds exactly: |n| <= 2^53 - 1.
newtype SafeInt = SafeInt Integer
  deriving (Eq, Ord, Show)

safeBound :: Integer
safeBound = 2 ^ (53 :: Int) - 1

mkSafeInt :: Integer -> Either VecRefusal SafeInt
mkSafeInt n
  | abs n <= safeBound = Right (SafeInt n)
  | otherwise = Left (IntOutOfRange n)

safeIntValue :: SafeInt -> Integer
safeIntValue (SafeInt n) = n

-- | A string of Unicode scalar values (no surrogate code points), so its escaped form parses back to it.
newtype JText = JText String
  deriving (Eq, Ord, Show)

mkJText :: String -> Either VecRefusal JText
mkJText s = case [c | c <- s, isSurrogate (ord c)] of
  (c : _) -> Left (SurrogateInText (ord c))
  [] -> Right (JText s)

jTextString :: JText -> String
jTextString (JText s) = s

isSurrogate :: Int -> Bool
isSurrogate o = o >= 0xD800 && o <= 0xDFFF

-- | An object's fields: unique keys, held sorted (the Map's order on JText is the code-point order).
newtype Fields = Fields (M.Map JText JValue)
  deriving (Eq, Show)

mkFields :: [(JText, JValue)] -> Either VecRefusal Fields
mkFields kvs = go M.empty kvs
  where
    go m [] = Right (Fields m)
    go m ((k, v) : rest)
      | M.member k m = Left (DuplicateKey (jTextString k))
      | otherwise = go (M.insert k v m) rest

fieldsList :: Fields -> [(JText, JValue)]
fieldsList (Fields m) = M.toAscList m

-- | A JSON value whose invariants (safe integers, scalar-value strings, unique keys) sit in its field types.
data JValue
  = JNull
  | JBool Bool
  | JNum SafeInt
  | JStr JText
  | JArr [JValue]
  | JObj Fields
  deriving (Eq, Show)

-- | Why a value, a path or a file is refused.
data VecRefusal
  = IntOutOfRange Integer
  | SurrogateInText Int
  | DuplicateKey String
  | BadRelPath String String
  deriving (Eq, Show)

renderRefusal :: VecRefusal -> String
renderRefusal r = case r of
  IntOutOfRange n -> "integer " ++ show n ++ " is outside +-(2^53 - 1): write it as a string field"
  SurrogateInText o -> "surrogate code point " ++ show o ++ " in a string"
  DuplicateKey k -> "duplicate object key " ++ show k
  BadRelPath p why -> "vector path " ++ show p ++ ": " ++ why

-- Canonical rendering --------------------------------------------------------------------------------

-- | The canonical text of a value (ASCII, no whitespace).
render :: JValue -> String
render v = renderS v ""

-- | A vector file's text: the canonical value and one newline.
renderFile :: JValue -> String
renderFile v = renderS v "\n"

renderS :: JValue -> ShowS
renderS v = case v of
  JNull -> showString "null"
  JBool b -> showString (if b then "true" else "false")
  JNum (SafeInt n) -> shows n
  JStr t -> renderText t
  JArr xs -> showChar '[' . commaSep (map renderS xs) . showChar ']'
  JObj fs ->
    showChar '{'
      . commaSep [renderText k . showChar ':' . renderS x | (k, x) <- fieldsList fs]
      . showChar '}'

commaSep :: [ShowS] -> ShowS
commaSep [] = id
commaSep (x : xs) = x . foldr (\y acc -> showChar ',' . y . acc) id xs

renderText :: JText -> ShowS
renderText (JText s) = showChar '"' . foldr (\c acc -> escapeChar c . acc) id s . showChar '"'

escapeChar :: Char -> ShowS
escapeChar c
  | c == '"' = showString "\\\""
  | c == '\\' = showString "\\\\"
  | o >= 0x20 && o <= 0x7E = showChar c
  | o <= 0xFFFF = u4 o
  | otherwise = let o' = o - 0x10000 in u4 (0xD800 + o' `div` 0x400) . u4 (0xDC00 + o' `mod` 0x400)
  where
    o = ord c

u4 :: Int -> ShowS
u4 n = showString "\\u" . showString [hexDigit ((n `shiftR` s) .&. 15) | s <- [12, 8, 4, 0]]

hexDigit :: Int -> Char
hexDigit n
  | n < 10 = chr (ord '0' + n)
  | otherwise = chr (ord 'a' + n - 10)

-- Canonical parsing ----------------------------------------------------------------------------------

-- | Where the input left the canonical form, and what was expected there.
data ParseError = ParseError {peOffset :: Int, peExpected :: String}
  deriving (Eq, Show)

-- | A vector file's text back to its value: exactly one canonical value followed by one newline.
parseFile :: String -> Either ParseError JValue
parseFile s = do
  (v, i, rest) <- pValue 0 s
  case rest of
    "\n" -> Right v
    _ -> Left (ParseError i "one newline and the end of the file")

type Parsed a = Either ParseError (a, Int, String)

pValue :: Int -> String -> Parsed JValue
pValue i s = case s of
  'n' : 'u' : 'l' : 'l' : r -> Right (JNull, i + 4, r)
  't' : 'r' : 'u' : 'e' : r -> Right (JBool True, i + 4, r)
  'f' : 'a' : 'l' : 's' : 'e' : r -> Right (JBool False, i + 5, r)
  '"' : r -> do
    (t, i', r') <- pString (i + 1) r
    Right (JStr t, i', r')
  '[' : r -> pArray (i + 1) r
  '{' : r -> pObject (i + 1) r
  c : _ | c == '-' || isDigit c -> pNumber i s
  _ -> Left (ParseError i "a value")

pNumber :: Int -> String -> Parsed JValue
pNumber i s = do
  let (neg, s1, i1) = case s of
        '-' : r -> (True, r, i + 1)
        _ -> (False, s, i)
      (ds, rest) = span isDigit s1
  digitsOk <- case ds of
    [] -> Left (ParseError i1 "a digit")
    "0" | neg -> Left (ParseError i "no negative zero")
    "0" -> Right ds
    '0' : _ -> Left (ParseError i1 "no leading zero")
    _ -> Right ds
  let magnitude = foldl' (\acc d -> 10 * acc + toInteger (ord d - ord '0')) 0 digitsOk
      n = if neg then negate magnitude else magnitude
  case mkSafeInt n of
    Left _ -> Left (ParseError i "an integer within +-(2^53 - 1)")
    Right si -> Right (JNum si, i1 + length ds, rest)

-- | A string's body after its opening quote, up to and including the closing quote.
pString :: Int -> String -> Parsed JText
pString i0 s0 = go i0 s0 []
  where
    go i s acc = case s of
      '"' : r -> Right (JText (reverse acc), i + 1, r)
      '\\' : '"' : r -> go (i + 2) r ('"' : acc)
      '\\' : '\\' : r -> go (i + 2) r ('\\' : acc)
      '\\' : 'u' : r -> do
        (o, r') <- hex4 (i + 2) r
        if isSurrogate o
          then
            if o >= 0xDC00
              then Left (ParseError i "no lone low surrogate")
              else case r' of
                '\\' : 'u' : r2 -> do
                  (lo, r3) <- hex4 (i + 8) r2
                  if lo >= 0xDC00 && lo <= 0xDFFF
                    then go (i + 12) r3 (chr (0x10000 + (o - 0xD800) * 0x400 + (lo - 0xDC00)) : acc)
                    else Left (ParseError (i + 6) "a low surrogate after a high one")
                _ -> Left (ParseError (i + 6) "a low surrogate after a high one")
          else
            if o >= 0x20 && o <= 0x7E
              then Left (ParseError i "a printable ASCII character written as itself")
              else go (i + 6) r' (chr o : acc)
      c : r
        | ord c >= 0x20 && ord c <= 0x7E && c /= '\\' -> go (i + 1) r (c : acc)
      _ -> Left (ParseError i "a printable ASCII character, an escape or the closing quote")

-- | Four lowercase hex digits.
hex4 :: Int -> String -> Either ParseError (Int, String)
hex4 i s = case s of
  a : b : c : d : r -> do
    ds <- traverse hexVal (zip [i ..] [a, b, c, d])
    Right (foldl' (\acc x -> 16 * acc + x) 0 ds, r)
  _ -> Left (ParseError i "four lowercase hex digits")
  where
    hexVal (j, ch)
      | isDigit ch = Right (ord ch - ord '0')
      | ch >= 'a' && ch <= 'f' = Right (ord ch - ord 'a' + 10)
      | otherwise = Left (ParseError j "a lowercase hex digit")

pArray :: Int -> String -> Parsed JValue
pArray i s = case s of
  ']' : r -> Right (JArr [], i + 1, r)
  _ -> go i s []
  where
    go j t acc = do
      (v, j', r) <- pValue j t
      case r of
        ',' : r' -> go (j' + 1) r' (v : acc)
        ']' : r' -> Right (JArr (reverse (v : acc)), j' + 1, r')
        _ -> Left (ParseError j' "',' or ']'")

pObject :: Int -> String -> Parsed JValue
pObject i s = case s of
  '}' : r -> Right (JObj (Fields M.empty), i + 1, r)
  _ -> go i s Nothing []
  where
    go j t prev acc = case t of
      '"' : t1 -> do
        (k, j1, r1) <- pString (j + 1) t1
        case prev of
          Just p | k <= p -> Left (ParseError j "keys in strictly increasing order")
          _ -> Right ()
        case r1 of
          ':' : r2 -> do
            (v, j2, r3) <- pValue (j1 + 1) r2
            case r3 of
              ',' : r4 -> go (j2 + 1) r4 (Just k) ((k, v) : acc)
              '}' : r4 -> Right (JObj (Fields (M.fromDistinctAscList (reverse ((k, v) : acc)))), j2 + 1, r4)
              _ -> Left (ParseError j2 "',' or '}'")
          _ -> Left (ParseError j1 "':'")
      _ -> Left (ParseError j "a key")

-- Files and the frame --------------------------------------------------------------------------------

-- | A vector file's path relative to vectors/: segments of [A-Za-z0-9._-], none '.' or '..', ending .json.
newtype RelPath = RelPath String
  deriving (Eq, Ord, Show)

mkRelPath :: String -> Either VecRefusal RelPath
mkRelPath p
  | null p = Left (BadRelPath p "empty")
  | any (not . okChar) p = Left (BadRelPath p "a character outside [A-Za-z0-9._-/]")
  | any null segs = Left (BadRelPath p "an empty segment (a leading, trailing or doubled '/')")
  | any (`elem` [".", ".."]) segs = Left (BadRelPath p "a '.' or '..' segment")
  | reverse (take 5 (reverse p)) /= ".json" = Left (BadRelPath p "not a .json file")
  | otherwise = Right (RelPath p)
  where
    okChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || isDigit c || c `elem` "._-/"
    segs = splitOn '/' p

splitOn :: Char -> String -> [String]
splitOn sep s = case break (== sep) s of
  (a, []) -> [a]
  (a, _ : rest) -> a : splitOn sep rest

relPathString :: RelPath -> String
relPathString (RelPath p) = p

data VectorFile = VectorFile {vfPath :: RelPath, vfValue :: JValue}
  deriving (Eq, Show)

fileText :: VectorFile -> String
fileText = renderFile . vfValue

-- | The file's bytes: its text is ASCII by construction, one byte per character.
fileBytes :: VectorFile -> [Word8]
fileBytes vf = [fromIntegral (ord c) | c <- fileText vf]

frame :: VectorFile -> String
frame vf =
  "VECTOR-BEGIN " ++ relPathString (vfPath vf) ++ " " ++ show (length bs) ++ " " ++ sha256Hex bs ++ "\n"
    ++ fileText vf
    ++ "VECTOR-END\n"
  where
    bs = fileBytes vf

framesDone :: Int -> String
framesDone n = "VECTORS-DONE " ++ show n ++ "\n"

-- | Print every file framed, then the run's count line.
emitVectors :: [VectorFile] -> IO ()
emitVectors vfs = do
  mapM_ (putStr . frame) vfs
  putStr (framesDone (length vfs))
  hFlush stdout

-- | The guard's verdict on one committed file.
data Verdict
  = Same
  | Missing
  | Unreadable String
  | Differs String
  deriving (Eq, Show)

-- | Compare the committed file at <root>/<relpath> byte for byte with what the Haskell writes. Missing only when the
-- file does not exist (a file not yet committed, or a run without the overlay: the caller FAILs the latter for the
-- committed paths); any other read error is Unreadable, never a pass.
verifyCommitted :: FilePath -> VectorFile -> IO Verdict
verifyCommitted root vf = do
  r <- try (B.readFile (root ++ "/" ++ relPathString (vfPath vf))) :: IO (Either IOException B.ByteString)
  pure $ case r of
    Left e
      | isDoesNotExistError e -> Missing
      | otherwise -> Unreadable (show e)
    Right bs ->
      let committed = B.unpack bs
          ours = fileBytes vf
       in if committed == ours
            then Same
            else
              Differs
                ( "committed sha256 " ++ sha256Hex committed ++ " (" ++ show (length committed) ++ " bytes), the Haskell's "
                    ++ sha256Hex ours ++ " (" ++ show (length ours) ++ " bytes)"
                )

-- | A text's bytes when it is ASCII, else the offset of the first other character.
asciiBytes :: String -> Either Int [Word8]
asciiBytes s = case [i | (i, c) <- zip [0 ..] s, ord c > 0x7F] of
  (i : _) -> Left i
  [] -> Right [fromIntegral (ord c) | c <- s]

-- SHA-256 (FIPS 180-4) -------------------------------------------------------------------------------

-- | The eight working variables.
data H8 = H8 Word32 Word32 Word32 Word32 Word32 Word32 Word32 Word32

sha256 :: [Word8] -> [Word8]
sha256 msg = concatMap be32 (h8List (foldl' compress h0 (blocks (toWords (pad msg)))))

sha256Hex :: [Word8] -> String
sha256Hex = concatMap hexByte . sha256
  where
    hexByte b = [hexDigit (fromIntegral (b `shiftR` 4)), hexDigit (fromIntegral (b .&. 15))]

h0 :: H8
h0 = H8 0x6a09e667 0xbb67ae85 0x3c6ef372 0xa54ff53a 0x510e527f 0x9b05688c 0x1f83d9ab 0x5be0cd19

h8List :: H8 -> [Word32]
h8List (H8 a b c d e f g h) = [a, b, c, d, e, f, g, h]

-- | The message, a 1 bit, zeros, and its length in bits as 64 big-endian bits: a multiple of 64 bytes.
pad :: [Word8] -> [Word8]
pad msg = msg ++ [0x80] ++ replicate z 0 ++ lenBytes
  where
    l = length msg
    z = (55 - l) `mod` 64
    bits = 8 * toInteger l
    lenBytes = [fromIntegral (bits `shiftR` (8 * k)) | k <- [7, 6 .. 0 :: Int]]

toWords :: [Word8] -> [Word32]
toWords (a : b : c : d : r) =
  (fromIntegral a `shiftL` 24 .|. fromIntegral b `shiftL` 16 .|. fromIntegral c `shiftL` 8 .|. fromIntegral d) : toWords r
toWords _ = []

blocks :: [Word32] -> [[Word32]]
blocks [] = []
blocks ws = let (b, rest) = splitAt 16 ws in b : blocks rest

be32 :: Word32 -> [Word8]
be32 w = [fromIntegral (w `shiftR` s) | s <- [24, 16, 8, 0]]

schedule :: [Word32] -> [Word32]
schedule ws16 = take 64 ws
  where
    ws = ws16 ++ zipWith4 (\a b c d -> s1 a + b + s0 c + d) (drop 14 ws) (drop 9 ws) (drop 1 ws) ws
    s0 x = rotateR x 7 `xor` rotateR x 18 `xor` shiftR x 3
    s1 x = rotateR x 17 `xor` rotateR x 19 `xor` shiftR x 10

compress :: H8 -> [Word32] -> H8
compress hs block = addH hs (foldl' step hs (zip kTable (schedule block)))
  where
    step (H8 a b c d e f g h) (k, w) =
      let t1 = h + bs1 e + ch e f g + k + w
          t2 = bs0 a + maj a b c
       in H8 (t1 + t2) a b c (d + t1) e f g
    bs0 x = rotateR x 2 `xor` rotateR x 13 `xor` rotateR x 22
    bs1 x = rotateR x 6 `xor` rotateR x 11 `xor` rotateR x 25
    ch x y z = (x .&. y) `xor` (complement x .&. z)
    maj x y z = (x .&. y) `xor` (x .&. z) `xor` (y .&. z)
    addH (H8 a b c d e f g h) (H8 a' b' c' d' e' f' g' h') =
      H8 (a + a') (b + b') (c + c') (d + d') (e + e') (f + f') (g + g') (h + h')

kTable :: [Word32]
kTable =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
  , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
  , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
  , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]
