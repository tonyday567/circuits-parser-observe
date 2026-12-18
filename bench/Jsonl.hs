{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | jsonl-micro: 'runJsonLexerBS' vs 'runJsonMachineBS'.
--
--   runJsonLexerBS  — the library lexer from Circuit.Parser.Json.Lexer:
--                     token-recursion with inner span loops, strict
--                     accumulator, literal validation, error offsets.
--   runJsonMachineBS — the same valid-input token stream as a Circuit.Machine
--                     Cell/Step: one tick per byte, explicit (Ctx, start)
--                     state, span-carrying emissions; literal bytes are not
--                     validated, so this is not an invalid-input oracle.
--   walk-only       — count-only traversal diagnostic: no slices, no
--                     tokens, no list. Reference for materialization cost.
--   aeson-tokens    — independent Aeson 2.3 token tree, flattened to the same
--                     semantic projection as lexer+normalize (commas/colons
--                     omitted; strings and numbers decoded).
--   jsmn-scan      — token-free strict scan/count; no spans or common output.
--   jsmn-strict     — jsmn 1.1.0 with JSMN_STRICT/JSMN_PARENT_LINKS and
--                     caller-owned/reused spans. Its common digest omits
--                     commas/colons and emits container boundaries plus raw
--                     scalar classes/bytes.
--                     Native object/array spans have no Haskell equivalent and
--                     receive a separate native-span digest, not equality.
--
-- The machine and the walk-only diagnostic live in bench/Engines.hs
-- (shared with wires-micro); the INLINE pragmas there are load-bearing
-- (loom/perf.md §the INLINE trap).
--
-- The lexer was restructured after a decomposition run of this suite showed
-- its Either fmap consing cost ~4 ns/token and literal validation ~0.6;
-- the strict-accumulator version keeps the exact error contract.
--
-- Corpus: a JSON value always tokenizes to an odd count, so round token
-- totals come from an A/B line pair (51 + 49 = 100 tokens); shapes are
-- exact multiples of 1000 so scaling is visible per-token.
--
-- A 25-case hand-written matrix separates structural token acceptance,
-- parser/Aeson document validation, and malformed-input machine behaviour.
--
-- Usage: jsonl-micro                    — correctness, then timing table
--        jsonl-micro correct            — correctness only
--        jsonl-micro raw              — correctness, timings, and every raw sample
--        jsonl-micro write FILE TOKS    — write the exact synthetic JSONL
--        jsonl-micro process-docs ENGINE FILE — full parse + encode per line
--        jsonl-micro process-raw ENGINE FILE  — raw tokens/count only
--        jsonl-micro alloc ENGINE TOKS  — single run (for +RTS -s)
module Main (main) where

import Circuit.Meter (Bracket (..), Nanos, clock)
import Circuit.Parser.Json (JsonToken (..), decodeJson, encodeJson, runJsonLexerBS)
import Control.Monad (forM_, when)
import Data.Aeson qualified as Aeson
import Data.Aeson.Decoding.ByteString (bsToTokens)
import Data.Aeson.Decoding.Tokens
  ( Lit (..),
    Number,
    TkArray (..),
    TkRecord (..),
    Tokens (..),
  )
import Data.Aeson.Key qualified as Key
import Data.Bits (shiftR, xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C8
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Word (Word64, Word8)
import Engines (lexCount, runJsonMachineBS, runJsonMachineIO)
import Jsmn (Jsmn, JsmnResult (..), runJsmn, runJsmnProjection, scanJsmn, withJsmn, withJsmnForInput)
import Logos (Logos, LogosResult (..), logosSpans, runLogos, runLogosProjection, scanLogos, withLogos, withLogosForInput)
import System.Environment (getArgs)
import System.IO (hPrint, stderr)
import Text.Printf (hPrintf, printf)

-- * corpus: exactly 100 tokens per line pair

--
-- A single JSON value always tokenizes to an odd count (atoms are 1, and
-- object/array construction preserves parity), so round token totals use an
-- A/B line pair: 51 + 49 = 100 tokens.

tokensPerPair :: Int
tokensPerPair = 100

lineA, lineB :: ByteString
lineA =
  C8.pack
    "{\"type\":\"context.append_loop_event\",\"event\":{\"type\":\"content.part\",\"part\":{\"type\":\"text\",\"text\":\"agent text with \\\"quoted\\\" bits\",\"tokens\":1234,\"cost\":0.0047},\"ok\":true,\"items\":[1,2,3],\"n\":null}}"
lineB =
  C8.pack
    "{\"type\":\"context.append_loop_event\",\"event\":{\"type\":\"content.part\",\"part\":{\"type\":\"text\",\"text\":\"agent text with \\\"quoted\\\" bits\",\"tokens\":1234,\"cost\":0.0047},\"ok\":true,\"items\":[1,2],\"n\":null}}"

-- | Build a corpus with an exact round token count.
jsonl :: Int -> ByteString
jsonl toks
  | toks `mod` tokensPerPair /= 0 = error "token count must be a multiple of 100"
  | otherwise = BS.concat (replicate (toks `div` tokensPerPair) (lineA <> nl <> lineB <> nl))
  where
    nl = C8.pack "\n"

-- | Semantic token projection shared with Aeson's independent token tree.
-- Commas and colons are omitted because Aeson does not represent them.
data AToken
  = ABraceOpen
  | ABraceClose
  | ABrackOpen
  | ABrackClose
  | AString Text
  | ANumber Number
  | ATrue
  | AFalse
  | ANull
  deriving (Eq, Show)

semanticLexer :: ByteString -> Either String [AToken]
semanticLexer = mapM semantic . filter (not . separator) . either (error "runJsonLexerBS failed") id . runJsonLexerBS
  where
    separator TComma = True
    separator TColon = True
    separator _ = False
    semantic TBraceOpen = Right ABraceOpen
    semantic TBraceClose = Right ABraceClose
    semantic TBrackOpen = Right ABrackOpen
    semantic TBrackClose = Right ABrackClose
    semantic TTrue = Right ATrue
    semantic TFalse = Right AFalse
    semantic TNull = Right ANull
    semantic (TString s) = AString <$> decodeString s
    semantic (TNumber n) = ANumber <$> decodeNumber n
    semantic TComma = error "separator after filter"
    semantic TColon = error "separator after filter"

decodeString :: ByteString -> Either String Text
decodeString s = Aeson.eitherDecodeStrict ("\"" <> s <> "\"")

decodeNumber :: ByteString -> Either String Number
decodeNumber s = case bsToTokens s of
  TkNumber n rest
    | BS.null rest -> Right n
    | otherwise -> Left "trailing bytes after number"
  TkErr e -> Left e
  _ -> Left "not a JSON number"

semanticAeson :: ByteString -> Either String [AToken]
semanticAeson = values
  where
    values src
      | BS.null (C8.dropWhile (`elem` [' ', '\n', '\r', '\t']) src) = Right []
      | otherwise = case bsToTokens src of
          TkErr e -> Left e
          t -> do
            (xs, rest) <- value t
            (xs <>) <$> values rest

value :: Tokens k String -> Either String ([AToken], k)
value = \case
  TkLit LitNull rest -> Right ([ANull], rest)
  TkLit LitTrue rest -> Right ([ATrue], rest)
  TkLit LitFalse rest -> Right ([AFalse], rest)
  TkText t rest -> Right ([AString t], rest)
  TkNumber n rest -> Right ([ANumber n], rest)
  TkArrayOpen a -> do
    (xs, rest) <- array a
    Right (ABrackOpen : xs <> [ABrackClose], rest)
  TkRecordOpen r -> do
    (xs, rest) <- record r
    Right (ABraceOpen : xs <> [ABraceClose], rest)
  TkErr e -> Left e

array :: TkArray k String -> Either String ([AToken], k)
array = \case
  TkItem t -> do
    (xs, a) <- value t
    (ys, rest) <- array a
    Right (xs <> ys, rest)
  TkArrayEnd rest -> Right ([], rest)
  TkArrayErr e -> Left e

record :: TkRecord k String -> Either String ([AToken], k)
record = \case
  TkPair k t -> do
    (xs, r) <- value t
    (ys, rest) <- record r
    Right (AString (Key.toText k) : xs <> ys, rest)
  TkRecordEnd rest -> Right ([], rest)
  TkRecordErr e -> Left e

-- * Logos native token/span contracts

-- Native span classes are shared with the C ABI: 1 @{@ 2 @}@ 3 @[@ 4 @]@
-- 5 string (quotes included in the native span) 6 number 7 true 8 false
-- 9 null 10 @,@ 11 @:@.  The common projection turns classes 1-9 into the
-- accepted raw digest; commas and colons are native tokens only.
data LogosCase = LogosCase
  { logosCaseCategory :: String,
    logosCaseName :: String,
    logosCaseInput :: ByteString,
    -- Left (first bad byte offset, native tokens accepted before it)
    logosCaseExpected :: Either (Int, Int) [(Word8, ByteString)],
    logosCaseDocument :: Maybe DocumentVerdict
  }

-- | Hand-derived from the Logos token grammar, not from a run.  The four valid
-- documents match the library lexer exactly; malformed primitives, number
-- grammar and unterminated strings carry Logos' own split and error
-- boundaries, which is why this table is not the library matrix restated.
logosExpectations :: [(String, Either (Int, Int) [(Word8, ByteString)])]
logosExpectations =
  [ ("all valid escapes", Right [(5, "\"\\\"\\\\\\/\\b\\f\\n\\r\\t\\u0041\"")]),
    ("valid integer fraction exponent forms", Right [(3, "["), (6, "0"), (10, ","), (6, "-0"), (10, ","), (6, "1.5"), (10, ","), (6, "2e3"), (10, ","), (6, "-4E-2"), (4, "]")]),
    ("valid literals", Right [(3, "["), (7, "true"), (10, ","), (8, "false"), (10, ","), (9, "null"), (4, "]")]),
    ("valid nested values", Right [(1, "{"), (5, "\"a\""), (11, ":"), (3, "["), (7, "true"), (10, ","), (1, "{"), (5, "\"b\""), (11, ":"), (9, "null"), (2, "}"), (4, "]"), (2, "}")]),
    ("unknown escape is structural only", Right [(5, "\"\\q\"")]),
    ("short unicode escape is structural only", Right [(5, "\"\\u12\"")]),
    ("unescaped control is structural only", Right [(5, "\"a\nb\"")]),
    ("unterminated string", Left (0, 0)),
    ("unterminated escape", Left (0, 0)),
    ("leading zero is structural only", Right [(6, "0"), (6, "1")]),
    ("leading plus differs in machine", Left (0, 0)),
    ("lone minus is structural only", Left (0, 0)),
    ("missing fraction digits is structural only", Left (1, 1)),
    ("missing exponent digits is structural only", Left (1, 1)),
    ("short null is dropped by machine", Left (0, 0)),
    ("nxxx emits null in machine", Left (0, 0)),
    ("trux emits true in machine", Left (0, 0)),
    ("falsx emits false in machine", Left (0, 0)),
    ("valid prefix plus trailing byte", Left (4, 1)),
    ("unclosed array is structural only", Right [(3, "[")]),
    ("array trailing comma is structural only", Right [(3, "["), (6, "1"), (10, ","), (4, "]")]),
    ("object trailing comma is structural only", Right [(1, "{"), (5, "\"a\""), (11, ":"), (6, "1"), (10, ","), (2, "}")]),
    ("missing colon is structural only", Right [(1, "{"), (5, "\"a\""), (6, "1"), (2, "}")]),
    ("missing comma is structural only", Right [(3, "["), (6, "1"), (6, "2"), (4, "]")]),
    ("mismatched brackets are structural only", Right [(3, "["), (2, "}")])
  ]

matrixLogosCases :: [LogosCase]
matrixLogosCases =
  [ LogosCase (matrixCategory c) (matrixName c) (matrixInput c) e (Just (matrixDocument c))
  | c <- lexicalMatrix,
    Just e <- [lookup (matrixName c) logosExpectations]
  ]

logosBoundaryCases :: [LogosCase]
logosBoundaryCases =
  [ LogosCase "eof" "literal at EOF is accepted" "true" (Right [(7, "true")]) (Just DocumentValid),
    LogosCase "eof" "number at EOF is accepted" "1" (Right [(6, "1")]) (Just DocumentValid),
    LogosCase "delimiter" "newline is skipped" "true\n" (Right [(7, "true")]) (Just DocumentValid),
    LogosCase "delimiter" "number carriage return" "-1.5e+2\r" (Right [(6, "-1.5e+2")]) (Just DocumentValid),
    LogosCase "delimiter" "comma is native, not a document" "true," (Right [(7, "true"), (10, ",")]) (Just DocumentInvalid),
    LogosCase "primitive" "joined literals split" "truefalse\n" (Right [(7, "true"), (8, "false")]) (Just DocumentInvalid),
    LogosCase "primitive" "bad number suffix" "1x\n" (Left (1, 1)) (Just DocumentInvalid),
    LogosCase "primitive" "short literal" "tru\n" (Left (0, 0)) (Just DocumentInvalid),
    LogosCase "primitive" "leading zero splits" "01\n" (Right [(6, "0"), (6, "1")]) (Just DocumentInvalid),
    LogosCase "primitive" "missing fraction digits" "1.\n" (Left (1, 1)) (Just DocumentInvalid),
    LogosCase "primitive" "lone minus" "-\n" (Left (0, 0)) (Just DocumentInvalid),
    LogosCase "primitive" "leading plus" "+1\n" (Left (0, 0)) (Just DocumentInvalid),
    LogosCase "delimiter" "vertical tab is not JSON whitespace" "1\v2" (Left (1, 1)) (Just DocumentInvalid),
    LogosCase "recovery" "first bad byte ends the pass" "[1 @ 2]" (Left (3, 2)) (Just DocumentInvalid),
    LogosCase "stream" "two documents are two token runs" "{\"a\":1}{\"b\":2}" (Right [(1, "{"), (5, "\"a\""), (11, ":"), (6, "1"), (2, "}"), (1, "{"), (5, "\"b\""), (11, ":"), (6, "2"), (2, "}")]) (Just DocumentInvalid),
    LogosCase "eof" "empty input" "" (Right []) (Just DocumentInvalid),
    LogosCase "delimiter" "whitespace only" " \t\r\n" (Right []) (Just DocumentInvalid),
    LogosCase "escape" "backslash at EOF" "\"ab\\" (Left (0, 0)) (Just DocumentInvalid),
    LogosCase "bytes" "high byte inside string is structural" (BS.pack [34, 255, 34]) (Right [(5, BS.pack [34, 255, 34])]) (Just DocumentInvalid),
    LogosCase "bytes" "high byte outside a token" (BS.pack [255]) (Left (0, 0)) (Just DocumentInvalid)
  ]

logosCases :: [LogosCase]
logosCases = matrixLogosCases <> logosBoundaryCases

-- | Same FNV-1a common projection as 'digestJsonTokens', from native spans.
logosProjection :: [(Word8, ByteString)] -> (Int, Word64)
logosProjection = foldl' step (0, 14695981039346656037)
  where
    step (!n, !h) (cls, bytes) = case cls of
      1 -> (n + 1, hashByte h 1)
      2 -> (n + 1, hashByte h 2)
      3 -> (n + 1, hashByte h 3)
      4 -> (n + 1, hashByte h 4)
      5 -> (n + 1, hashScalar h 5 (BS.init (BS.tail bytes)))
      6 -> (n + 1, hashScalar h 6 bytes)
      7 -> (n + 1, hashScalar h 7 "true")
      8 -> (n + 1, hashScalar h 8 "false")
      9 -> (n + 1, hashScalar h 9 "null")
      _ -> (n, h)

checkLogosContracts :: IO ()
checkLogosContracts = withLogos 256 $ \lg -> do
  when (length logosExpectations /= length lexicalMatrix) $
    error ("logos expectations: " <> show (length logosExpectations) <> " rows for " <> show (length lexicalMatrix) <> " matrix cases")
  forM_ lexicalMatrix $ \c ->
    when (isNothing (lookup (matrixName c) logosExpectations)) $
      error ("logos expectations: no row for matrix case " <> matrixName c)
  forM_ logosCases $ \c -> do
    let label = "logos/" <> logosCaseCategory c <> "/" <> logosCaseName c
        src = logosCaseInput c
        actualParser = documentVerdict (decodeJson src)
        actualAeson = documentVerdict (Aeson.eitherDecodeStrict src :: Either String Aeson.Value)
    scanned <- scanLogos src
    r <- runLogos lg src
    case logosCaseExpected c of
      Left (off, accepted) -> do
        if logosStatus r == 1 && logosErrorOffset r == off && logosNativeTokens r == accepted
          then pure ()
          else error (label <> ": expected lexical error at " <> show (off, accepted) <> ", got " <> show (logosStatus r, logosErrorOffset r, logosNativeTokens r))
        if scanned == negate off - 1
          then pure ()
          else error (label <> ": scan expected " <> show (negate off - 1) <> ", got " <> show scanned)
        if logosEventCount r == 0 && logosCommonDigest r == 0
          then pure ()
          else error (label <> ": rejected run carried common output")
      Right expected -> do
        spans <- logosSpans lg src (logosNativeTokens r)
        let (events, digest) = logosProjection expected
        if logosStatus r == 0
          then pure ()
          else error (label <> ": unexpected lexical error at " <> show (logosErrorOffset r))
        if scanned == length expected && logosNativeTokens r == length expected
          then pure ()
          else error (label <> ": expected " <> show (length expected) <> " native tokens, got " <> show (scanned, logosNativeTokens r))
        if spans == expected
          then pure ()
          else error (label <> ": native spans " <> show spans <> " /= " <> show expected)
        if logosEventCount r == events && logosCommonDigest r == digest
          then pure ()
          else error (label <> ": common projection " <> show (logosEventCount r, logosCommonDigest r) <> " /= " <> show (events, digest))
    forM_ (logosCaseDocument c) $ \expectedVerdict ->
      if actualParser == expectedVerdict && actualAeson == expectedVerdict
        then pure ()
        else error (label <> ": document verdict " <> show (actualParser, actualAeson) <> " /= " <> show expectedVerdict)
  printf
    "logos contracts: %d cases (%d matrix, %d boundary); native spans, common digests, error offsets and document verdicts pass\n"
    (length logosCases)
    (length matrixLogosCases)
    (length logosBoundaryCases)
  where
    documentVerdict = either (const DocumentInvalid) (const DocumentValid)

-- * common raw projection for jsmn and the Haskell token streams

-- FNV-1a over container open/close tags and scalar tags, lengths, and raw
-- bytes. Commas/colons and native container extents are deliberately absent.
-- Strings remain escaped slices; numbers remain uninterpreted bytes.
digestJsonTokens :: [JsonToken] -> (Int, Word64)
digestJsonTokens = go 0 14695981039346656037
  where
    go !n !h [] = (n, h)
    go !n !h (t : ts) = case t of
      TBraceOpen -> go (n + 1) (hashByte h 1) ts
      TBraceClose -> go (n + 1) (hashByte h 2) ts
      TBrackOpen -> go (n + 1) (hashByte h 3) ts
      TBrackClose -> go (n + 1) (hashByte h 4) ts
      TString s -> go (n + 1) (hashScalar h 5 s) ts
      TNumber s -> go (n + 1) (hashScalar h 6 s) ts
      TTrue -> go (n + 1) (hashScalar h 7 "true") ts
      TFalse -> go (n + 1) (hashScalar h 8 "false") ts
      TNull -> go (n + 1) (hashScalar h 9 "null") ts
      TComma -> go n h ts
      TColon -> go n h ts

hashByte :: Word64 -> Word8 -> Word64
hashByte h b = (h `xor` fromIntegral b) * 1099511628211

hashScalar :: Word64 -> Word8 -> ByteString -> Word64
hashScalar h tag s = BS.foldl' hashByte (hashLength (hashByte h tag) (fromIntegral (BS.length s))) s

hashLength :: Word64 -> Word64 -> Word64
hashLength h n = foldl' (\acc i -> hashByte acc (fromIntegral (shiftR n (8 * i)))) h [0 .. 7]

-- * hand-written lexical contract matrix

-- | Document validation is deliberately separate from flat token acceptance.
data DocumentVerdict = DocumentValid | DocumentInvalid deriving (Eq, Show)

data MatrixCase = MatrixCase
  { matrixCategory :: String,
    matrixName :: String,
    matrixInput :: ByteString,
    matrixLexer :: Either (Int, String) [JsonToken],
    matrixMachine :: [JsonToken],
    matrixDocument :: DocumentVerdict,
    matrixJsmn :: Int
  }

-- | Exact structural tokens, exact machine behaviour, and exact document
-- validation. The machine has no error channel: malformed literals may be
-- dropped or may emit the literal named by their initial byte.
lexicalMatrix :: [MatrixCase]
lexicalMatrix =
  [ MatrixCase
      "escape"
      "all valid escapes"
      "\"\\\"\\\\\\/\\b\\f\\n\\r\\t\\u0041\""
      (Right [TString "\\\"\\\\\\/\\b\\f\\n\\r\\t\\u0041"])
      [TString "\\\"\\\\\\/\\b\\f\\n\\r\\t\\u0041"]
      DocumentValid
      1,
    MatrixCase
      "number"
      "valid integer fraction exponent forms"
      "[0,-0,1.5,2e3,-4E-2]"
      (Right [TBrackOpen, TNumber "0", TComma, TNumber "-0", TComma, TNumber "1.5", TComma, TNumber "2e3", TComma, TNumber "-4E-2", TBrackClose])
      [TBrackOpen, TNumber "0", TComma, TNumber "-0", TComma, TNumber "1.5", TComma, TNumber "2e3", TComma, TNumber "-4E-2", TBrackClose]
      DocumentValid
      6,
    MatrixCase
      "literal"
      "valid literals"
      "[true,false,null]"
      (Right [TBrackOpen, TTrue, TComma, TFalse, TComma, TNull, TBrackClose])
      [TBrackOpen, TTrue, TComma, TFalse, TComma, TNull, TBrackClose]
      DocumentValid
      4,
    MatrixCase
      "nesting"
      "valid nested values"
      "{\"a\":[true,{\"b\":null}]}"
      (Right [TBraceOpen, TString "a", TColon, TBrackOpen, TTrue, TComma, TBraceOpen, TString "b", TColon, TNull, TBraceClose, TBrackClose, TBraceClose])
      [TBraceOpen, TString "a", TColon, TBrackOpen, TTrue, TComma, TBraceOpen, TString "b", TColon, TNull, TBraceClose, TBrackClose, TBraceClose]
      DocumentValid
      7,
    MatrixCase
      "escape"
      "unknown escape is structural only"
      "\"\\q\""
      (Right [TString "\\q"])
      [TString "\\q"]
      DocumentInvalid
      (-2),
    MatrixCase
      "escape"
      "short unicode escape is structural only"
      "\"\\u12\""
      (Right [TString "\\u12"])
      [TString "\\u12"]
      DocumentInvalid
      (-2),
    MatrixCase
      "escape"
      "unescaped control is structural only"
      "\"a\nb\""
      (Right [TString "a\nb"])
      [TString "a\nb"]
      DocumentInvalid
      1,
    MatrixCase
      "escape"
      "unterminated string"
      "\"ab"
      (Left (3, "unterminated string"))
      []
      DocumentInvalid
      (-3),
    MatrixCase
      "escape"
      "unterminated escape"
      "\"ab\\"
      (Left (4, "unterminated string"))
      []
      DocumentInvalid
      (-3),
    MatrixCase
      "number"
      "leading zero is structural only"
      "01"
      (Right [TNumber "01"])
      [TNumber "01"]
      DocumentInvalid
      (-3),
    MatrixCase
      "number"
      "leading plus differs in machine"
      "+1"
      (Left (0, "unexpected byte 43"))
      [TNumber "+1"]
      DocumentInvalid
      (-2),
    MatrixCase
      "number"
      "lone minus is structural only"
      "-"
      (Right [TNumber "-"])
      [TNumber "-"]
      DocumentInvalid
      (-3),
    MatrixCase
      "number"
      "missing fraction digits is structural only"
      "1."
      (Right [TNumber "1."])
      [TNumber "1."]
      DocumentInvalid
      (-3),
    MatrixCase
      "number"
      "missing exponent digits is structural only"
      "1e+"
      (Right [TNumber "1e+"])
      [TNumber "1e+"]
      DocumentInvalid
      (-3),
    MatrixCase
      "literal"
      "short null is dropped by machine"
      "nul"
      (Left (0, "bad literal"))
      []
      DocumentInvalid
      (-3),
    MatrixCase
      "literal"
      "nxxx emits null in machine"
      "nxxx"
      (Left (0, "bad literal"))
      [TNull]
      DocumentInvalid
      (-3),
    MatrixCase
      "literal"
      "trux emits true in machine"
      "trux"
      (Left (0, "bad literal"))
      [TTrue]
      DocumentInvalid
      (-3),
    MatrixCase
      "literal"
      "falsx emits false in machine"
      "falsx"
      (Left (0, "bad literal"))
      [TFalse]
      DocumentInvalid
      (-3),
    MatrixCase
      "literal"
      "valid prefix plus trailing byte"
      "truex"
      (Left (4, "unexpected byte 120"))
      [TTrue]
      DocumentInvalid
      (-3),
    MatrixCase
      "nesting"
      "unclosed array is structural only"
      "["
      (Right [TBrackOpen])
      [TBrackOpen]
      DocumentInvalid
      (-3),
    MatrixCase
      "nesting"
      "array trailing comma is structural only"
      "[1,]"
      (Right [TBrackOpen, TNumber "1", TComma, TBrackClose])
      [TBrackOpen, TNumber "1", TComma, TBrackClose]
      DocumentInvalid
      2,
    MatrixCase
      "nesting"
      "object trailing comma is structural only"
      "{\"a\":1,}"
      (Right [TBraceOpen, TString "a", TColon, TNumber "1", TComma, TBraceClose])
      [TBraceOpen, TString "a", TColon, TNumber "1", TComma, TBraceClose]
      DocumentInvalid
      3,
    MatrixCase
      "nesting"
      "missing colon is structural only"
      "{\"a\" 1}"
      (Right [TBraceOpen, TString "a", TNumber "1", TBraceClose])
      [TBraceOpen, TString "a", TNumber "1", TBraceClose]
      DocumentInvalid
      (-2),
    MatrixCase
      "nesting"
      "missing comma is structural only"
      "[1 2]"
      (Right [TBrackOpen, TNumber "1", TNumber "2", TBrackClose])
      [TBrackOpen, TNumber "1", TNumber "2", TBrackClose]
      DocumentInvalid
      3,
    MatrixCase
      "nesting"
      "mismatched brackets are structural only"
      "[}"
      (Right [TBrackOpen, TBraceClose])
      [TBrackOpen, TBraceClose]
      DocumentInvalid
      (-2)
  ]

checkLexicalMatrix :: IO ()
checkLexicalMatrix = withJsmn 64 $ \jsmn -> do
  forM_ lexicalMatrix $ \c -> do
    let label = matrixCategory c <> "/" <> matrixName c
        src = matrixInput c
        actualLexer = runJsonLexerBS src
        actualMachine = runJsonMachineBS src
        actualParser = documentVerdict (decodeJson src)
        actualAeson = documentVerdict (Aeson.eitherDecodeStrict src :: Either String Aeson.Value)
    actualJsmn <- runJsmn jsmn src
    if actualLexer == matrixLexer c then pure () else error (label <> ": lexer expected " <> show (matrixLexer c) <> ", got " <> show actualLexer)
    if actualMachine == matrixMachine c then pure () else error (label <> ": machine expected " <> show (matrixMachine c) <> ", got " <> show actualMachine)
    if actualParser == matrixDocument c then pure () else error (label <> ": decodeJson expected " <> show (matrixDocument c) <> ", got " <> show actualParser)
    if actualAeson == matrixDocument c then pure () else error (label <> ": Aeson expected " <> show (matrixDocument c) <> ", got " <> show actualAeson)
    if jsmnStatus actualJsmn == matrixJsmn c
      then pure ()
      else error (label <> ": jsmn expected status " <> show (matrixJsmn c) <> ", got " <> show actualJsmn)
    when (matrixJsmn c >= 0) $ case matrixLexer c of
      Left _ -> error (label <> ": jsmn accepted but the library lexer rejected")
      Right tokens ->
        let (events, digest) = digestJsonTokens tokens
         in if jsmnNativeTokens actualJsmn == matrixJsmn c
              && jsmnProjectedEvents actualJsmn == events
              && jsmnCommonDigest actualJsmn == digest
              then pure ()
              else error (label <> ": jsmn common projection mismatch: " <> show actualJsmn <> " versus " <> show (events, digest))
    case matrixDocument c of
      DocumentInvalid -> pure ()
      DocumentValid -> case (semanticLexer src, semanticAeson src) of
        (Right ours, Right aeson)
          | ours == aeson -> pure ()
          | otherwise -> error (label <> ": valid semantic differential mismatch")
        _ -> error (label <> ": valid semantic differential rejected")
  let valid = length (filter ((== DocumentValid) . matrixDocument) lexicalMatrix)
      invalid = length lexicalMatrix - valid
      literalPins = length (filter ((== "literal") . matrixCategory) lexicalMatrix) - 1
      jsmnAccepted = length (filter ((>= 0) . matrixJsmn) lexicalMatrix)
  printf "lexical matrix: %d cases (%d valid, %d invalid); %d malformed-literal machine falsifiers\n" (length lexicalMatrix) valid invalid literalPins
  printf "jsmn strict matrix: %d accepted / %d rejected; native counts and accepted common digests pass\n" jsmnAccepted (length lexicalMatrix - jsmnAccepted)
  where
    documentVerdict = either (const DocumentInvalid) (const DocumentValid)

-- | jsmn's strict primitive scanner requires a delimiter at EOF but does not
-- validate literal or number grammar.  Pin both token-free and materialising
-- paths, the exact flat common projection, and independent document verdicts.
data PrimitiveBoundary = PrimitiveBoundary
  { boundaryName :: String,
    boundaryInput :: ByteString,
    boundaryStatus :: Int,
    boundaryDocument :: DocumentVerdict,
    boundaryProjection :: [(Word8, ByteString)]
  }

primitiveBoundaries :: [PrimitiveBoundary]
primitiveBoundaries =
  [ PrimitiveBoundary "true at EOF" "true" (-3) DocumentValid [],
    PrimitiveBoundary "true newline" "true\n" 1 DocumentValid [(7, "true")],
    PrimitiveBoundary "false space" "false " 1 DocumentValid [(8, "false")],
    PrimitiveBoundary "null tab" "null\t" 1 DocumentValid [(9, "null")],
    PrimitiveBoundary "integer at EOF" "1" (-3) DocumentValid [],
    PrimitiveBoundary "integer newline" "1\n" 1 DocumentValid [(6, "1")],
    PrimitiveBoundary "number carriage return" "-1.5e+2\r" 1 DocumentValid [(6, "-1.5e+2")],
    PrimitiveBoundary "comma delimiter is not document validation" "true," 1 DocumentInvalid [(7, "true")],
    PrimitiveBoundary "bad true suffix" "truex\n" 1 DocumentInvalid [(10, "truex")],
    PrimitiveBoundary "short null with delimiter" "nul\n" 1 DocumentInvalid [(10, "nul")],
    PrimitiveBoundary "bad true literal" "trux\n" 1 DocumentInvalid [(10, "trux")],
    PrimitiveBoundary "bad false literal" "falsx\n" 1 DocumentInvalid [(10, "falsx")],
    PrimitiveBoundary "joined literals" "truefalse\n" 1 DocumentInvalid [(10, "truefalse")],
    PrimitiveBoundary "bad number suffix" "1x\n" 1 DocumentInvalid [(6, "1x")],
    PrimitiveBoundary "leading zero" "01\n" 1 DocumentInvalid [(6, "01")],
    PrimitiveBoundary "missing fraction digits" "1.\n" 1 DocumentInvalid [(6, "1.")],
    PrimitiveBoundary "missing exponent digits" "1e+\n" 1 DocumentInvalid [(6, "1e+")],
    PrimitiveBoundary "lone minus" "-\n" 1 DocumentInvalid [(6, "-")],
    PrimitiveBoundary "leading plus" "+1\n" (-2) DocumentInvalid [],
    PrimitiveBoundary "two top-level primitives" "true false\n" 2 DocumentInvalid [(7, "true"), (8, "false")]
  ]

checkPrimitiveBoundaries :: IO ()
checkPrimitiveBoundaries = withJsmn 8 $ \jsmn -> do
  forM_ primitiveBoundaries $ \b -> do
    let label = "primitive/" <> boundaryName b
        src = boundaryInput b
        expectedStatus = boundaryStatus b
        expectedEvents = length (boundaryProjection b)
        expectedDigest = foldl' (\h (tag, bytes) -> hashScalar h tag bytes) 14695981039346656037 (boundaryProjection b)
        actualParser = documentVerdict (decodeJson src)
        actualAeson = documentVerdict (Aeson.eitherDecodeStrict src :: Either String Aeson.Value)
    actual <- runJsmn jsmn src
    scanned <- scanJsmn src
    if jsmnStatus actual == expectedStatus && scanned == expectedStatus
      then pure ()
      else error (label <> ": expected materialised/scan status " <> show expectedStatus <> ", got " <> show (jsmnStatus actual, scanned))
    if actualParser == boundaryDocument b && actualAeson == boundaryDocument b
      then pure ()
      else error (label <> ": document verdict mismatch: " <> show (actualParser, actualAeson))
    if expectedStatus < 0
      then
        if actual == JsmnResult expectedStatus 0 0 0 0
          then pure ()
          else error (label <> ": rejected result was not empty: " <> show actual)
      else
        if jsmnNativeTokens actual == expectedStatus
          && jsmnProjectedEvents actual == expectedEvents
          && jsmnCommonDigest actual == expectedDigest
          then pure ()
          else error (label <> ": projection mismatch: " <> show actual <> " versus " <> show (expectedEvents, expectedDigest))
  printf "jsmn primitive boundaries: %d exact materialised/scan/document pins pass\n" (length primitiveBoundaries)
  where
    documentVerdict = either (const DocumentInvalid) (const DocumentValid)

shapes :: [(String, Int, ByteString)]
shapes =
  [ ("jsonl-" <> show t, t, jsonl t)
  | t <- [1000, 2000, 4000, 8000]
  ]

-- * harness

engines :: [(String, ByteString -> IO [JsonToken])]
engines =
  [ ("runJsonLexerBS", pure . either (error "runJsonLexerBS failed") id . runJsonLexerBS),
    ("runJsonMachineBS", pure . runJsonMachineBS),
    ("runJsonMachineIO", runJsonMachineIO)
  ]

scans :: [(String, ByteString -> IO Int)]
scans = [("walk-only", pure . lexCount)]

-- | Identical semantic output and forcing boundary for the external arm.
semanticEngines :: [(String, ByteString -> IO Int)]
semanticEngines =
  [ ("lexer+normalize", pure . either error length . semanticLexer),
    ("aeson-tokens", pure . either error length . semanticAeson)
  ]

-- | Equal raw output for the closest external comparison. The digest forces
-- every token and scalar span, not only the token-list spine.
projectionEngines :: [(String, ByteString -> IO (Int, Word64))]
projectionEngines =
  [ ("lexer-digest", pure . digestJsonTokens . either (error "runJsonLexerBS failed") id . runJsonLexerBS),
    ("machine-digest", pure . digestJsonTokens . runJsonMachineBS)
  ]

timedJsmn :: Jsmn -> ByteString -> IO (Int, Word64)
timedJsmn jsmn src = do
  r <- runJsmnProjection jsmn src
  if jsmnStatus r < 0
    then error ("jsmn timed parse failed: " <> show r)
    else pure (jsmnProjectedEvents r, jsmnCommonDigest r)

timedJsmnScan :: ByteString -> IO Int
timedJsmnScan src = do
  n <- scanJsmn src
  if n < 0 then error ("jsmn timed scan failed: " <> show n) else pure n

-- | Logos common-output arm: lex into reused caller storage, project, digest.
-- Native-span hashing is excluded, matching the jsmn-strict timing boundary.
timedLogos :: Logos -> ByteString -> IO (Int, Word64)
timedLogos logos src = do
  r <- runLogosProjection logos src
  if logosStatus r == 0
    then pure (logosEventCount r, logosCommonDigest r)
    else error ("logos timed parse failed at offset " <> show (logosErrorOffset r))

timedLogosScan :: ByteString -> IO Int
timedLogosScan src = do
  n <- scanLogos src
  if n < 0 then error ("logos timed scan failed at offset " <> show (negate n - 1)) else pure n

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["correct"] -> correctness
    ["write", file, toks] -> BS.writeFile file (jsonl (read toks))
    ["process-docs", eng, file] -> case lookup eng documentEngines of
      Just f -> BS.readFile file >>= processDocuments f
      Nothing -> error "usage: jsonl-micro process-docs circuits-doc|aeson-doc FILE"
    ["process-raw", eng, file] -> BS.readFile file >>= processRaw eng
    ["alloc", eng, toks] -> allocMode eng (read toks)
    ["raw"] -> benchAll True
    _ -> benchAll False

allocMode :: String -> Int -> IO ()
allocMode eng toks =
  let src = jsonl toks
   in case eng of
        "jsmn-scan" -> do
          hPrint stderr (BS.length src)
          timedJsmnScan src >>= printf "native=%d\n"
        "jsmn-strict" -> do
          hPrint stderr (BS.length src)
          withJsmnForInput src $ \jsmn -> do
            r <- runJsmn jsmn src
            when (jsmnStatus r < 0) $ error ("jsmn alloc parse failed: " <> show r)
            printf "native=%d projected=%d common=%016x spans=%016x\n" (jsmnNativeTokens r) (jsmnProjectedEvents r) (jsmnCommonDigest r) (jsmnSpanDigest r)
        "logos-scan" -> do
          hPrint stderr (BS.length src)
          timedLogosScan src >>= printf "native=%d\n"
        "logos-strict" -> do
          hPrint stderr (BS.length src)
          withLogosForInput src $ \lg -> do
            r <- runLogos lg src
            when (logosStatus r /= 0) $ error ("logos alloc parse failed at offset " <> show (logosErrorOffset r))
            printf "native=%d projected=%d common=%016x spans=%016x\n" (logosNativeTokens r) (logosEventCount r) (logosCommonDigest r) (logosNativeDigest r)
        _ -> case (lookup eng engines, lookup eng scans, lookup eng semanticEngines, lookup eng projectionEngines) of
          (Just f, Nothing, Nothing, Nothing) -> hPrint stderr (BS.length src) >> (f src >>= print . length)
          (Nothing, Just f, Nothing, Nothing) -> hPrint stderr (BS.length src) >> (f src >>= print)
          (Nothing, Nothing, Just f, Nothing) -> hPrint stderr (BS.length src) >> (f src >>= print)
          (Nothing, Nothing, Nothing, Just f) -> hPrint stderr (BS.length src) >> (f src >>= print)
          _ -> error "usage: jsonl-micro alloc ENGINE TOKENS"

-- | Whole-process raw arms. Token counts are the only output: these do not
-- perform document validation or token/event serialisation.
processRaw :: String -> ByteString -> IO ()
processRaw eng src = case (lookup eng engines, lookup eng scans) of
  (Just f, Nothing) -> f src >>= hPrintf stderr "tokens=%d\n" . length
  (Nothing, Just f) -> f src >>= hPrintf stderr "tokens=%d\n"
  _ -> error "usage: jsonl-micro process-raw runJsonLexerBS|runJsonMachineBS|walk-only FILE"

-- | Whole-process document arms for exact jq/simdjson workload comparisons.
-- Each line is fully parsed and re-encoded to stdout; the result goes to stderr.
documentEngines :: [(String, ByteString -> Either String ByteString)]
documentEngines =
  [ ("circuits-doc", fmap encodeJson . decodeJson),
    ("aeson-doc", fmap (BL.toStrict . Aeson.encode) . (Aeson.eitherDecodeStrict :: ByteString -> Either String Aeson.Value))
  ]

processDocuments :: (ByteString -> Either String ByteString) -> ByteString -> IO ()
processDocuments f = go (0 :: Int) (0 :: Int) . C8.lines
  where
    go docs bytes [] = hPrintf stderr "documents=%d output-bytes=%d\n" docs bytes
    go docs bytes (src : rest) = case f src of
      Left e -> error ("document parse failed: " <> e)
      Right out -> do
        C8.putStrLn out
        go (docs + 1) (bytes + BS.length out) rest

-- | Reps per shape, scaled so each measurement is ~30ms minimum.
repsFor :: Int -> Int
repsFor toks = max 30 (200000 `div` (toks `div` 10))

-- | Timed samples in reverse chronological order, with no built-in warmup.
samplesOf :: Int -> IO a -> IO [Nanos]
samplesOf n act
  | n <= 0 = error "samplesOf: iteration count must be positive"
  | otherwise = go n []
  where
    go 0 ts = pure ts
    go i ts = do
      t0 <- before clock
      !_ <- act
      elapsed <- after clock t0
      go (i - 1) (elapsed : ts)

summarise :: Int -> [Nanos] -> (Nanos, Nanos)
summarise n ts = (minimum ts, sum ts `div` fromIntegral n)

-- | Minimum (pure CPU, GC-lightest rep) and mean (GC amortised in).
statsOf :: Int -> IO a -> IO (Nanos, Nanos)
statsOf n act = summarise n <$> samplesOf n act

-- | Force the full token spine inside the timed region.
timed :: (ByteString -> IO [JsonToken]) -> ByteString -> IO Int
timed f src = do
  ts <- f src
  let !l = length ts
  pure l

row :: String -> Int -> ByteString -> String -> (Nanos, Nanos) -> IO ()
row label toks src eng (nsMin, nsMean) =
  printf
    "%-14s %5d %-16s %10.3f %10.3f %10.3f %10.3f\n"
    label
    (BS.length src)
    eng
    (fromIntegral nsMin / fromIntegral toks :: Double)
    (fromIntegral nsMean / fromIntegral toks :: Double)
    (throughput nsMin)
    (throughput nsMean)
  where
    bytes = fromIntegral (BS.length src) :: Double
    throughput ns = bytes * 1000 / fromIntegral ns

measure :: Bool -> String -> Int -> ByteString -> String -> IO a -> IO ()
measure emitRaw label toks src eng act = do
  let n = repsFor toks
  ts <- samplesOf n act
  when emitRaw $
    forM_ (zip [1 :: Int ..] (reverse ts)) $ \(rep, ns) ->
      printf "raw-sample %s %s %d %d\n" label eng rep (toInteger ns)
  row label toks src eng (summarise n ts)

benchAll :: Bool -> IO ()
benchAll emitRaw = do
  correctness
  warmup
  when emitRaw $ putStrLn "raw-sample columns: shape engine repetition nanoseconds"
  putStrLn "shape            bytes engine           ns/tok-min  ns/tok-mean  MB/s@min-t MB/s@mean-t"
  putStrLn "raw token lists: native Haskell tokens; rates use identical input bytes/raw tokens"
  forM_ shapes $ \(label, toks, src) ->
    forM_ engines $ \(eng, f) -> measure emitRaw label toks src eng (timed f src)
  putStrLn "scan-only: native counts, no spans/common output; identical input bytes/raw tokens"
  forM_ shapes $ \(label, toks, src) -> do
    forM_ scans $ \(eng, f) -> measure emitRaw label toks src eng (f src)
    measure emitRaw label toks src "jsmn-scan" (timedJsmnScan src)
    measure emitRaw label toks src "logos-scan" (timedLogosScan src)
  putStrLn "common raw projection: container events + scalar classes/raw bytes; full FNV-1a digest"
  forM_ shapes $ \(label, toks, src) -> do
    forM_ projectionEngines $ \(eng, f) -> measure emitRaw label toks src eng (f src)
    withJsmnForInput src $ \jsmn -> do
      _ <- statsOf 3 (timedJsmn jsmn src)
      measure emitRaw label toks src "jsmn-strict" (timedJsmn jsmn src)
    withLogosForInput src $ \lg -> do
      _ <- statsOf 3 (timedLogos lg src)
      measure emitRaw label toks src "logos-strict" (timedLogos lg src)
  putStrLn "semantic tokens: identical Aeson projection; rates use raw input tokens"
  forM_ shapes $ \(label, toks, src) ->
    forM_ semanticEngines $ \(eng, f) -> measure emitRaw label toks src eng (f src)

correctness :: IO ()
correctness = do
  checkLexicalMatrix
  checkPrimitiveBoundaries
  checkLogosContracts
  mapM_ conserve shapes
  mapM_ conserveJsmn shapes
  mapM_ conserveLogos shapes
  if runJsonLexerBS "\"ab" == Left (3, "unterminated string")
    && runJsonLexerBS "nul" == Left (0, "bad literal")
    && runJsonLexerBS "@" == Left (0, "unexpected byte 64")
    && all (either (const True) (const False) . semanticAeson) ["\"ab", "nul", "@"]
    then putStrLn "conservation: exact; Aeson semantic differential and lexer error pins pass"
    else error "lexer error contract changed"

warmup :: IO ()
warmup =
  forM_ shapes $ \(_, _, src) -> do
    forM_ engines $ \(_, f) -> statsOf 3 (timed f src)
    forM_ scans $ \(_, f) -> statsOf 3 (f src)
    _ <- statsOf 3 (timedJsmnScan src)
    _ <- statsOf 3 (timedLogosScan src)
    forM_ projectionEngines $ \(_, f) -> statsOf 3 (f src)
    forM_ semanticEngines $ \(_, f) -> statsOf 3 (f src)
    _ <- withJsmnForInput src (\jsmn -> statsOf 3 (timedJsmn jsmn src))
    _ <- withLogosForInput src (\lg -> statsOf 3 (timedLogos lg src))
    pure ()

conserveJsmn :: (String, Int, ByteString) -> IO ()
conserveJsmn (label, _, src) = do
  let tokens = either (error "runJsonLexerBS failed") id (runJsonLexerBS src)
      (events, digest) = digestJsonTokens tokens
  scanned <- scanJsmn src
  withJsmnForInput src $ \jsmn -> do
    r <- runJsmn jsmn src
    if jsmnStatus r >= 0 && scanned == jsmnNativeTokens r && jsmnProjectedEvents r == events && jsmnCommonDigest r == digest
      then
        printf
          "jsmn conservation: %-10s scan=%d native=%d projected=%d common=%016x spans=%016x\n"
          label
          scanned
          (jsmnNativeTokens r)
          (jsmnProjectedEvents r)
          (jsmnCommonDigest r)
          (jsmnSpanDigest r)
      else error ("jsmn conservation broken on " <> label <> ": " <> show r <> " versus " <> show (events, digest))

conserveLogos :: (String, Int, ByteString) -> IO ()
conserveLogos (label, toks, src) = do
  let tokens = either (error "runJsonLexerBS failed") id (runJsonLexerBS src)
      (events, digest) = digestJsonTokens tokens
  scanned <- scanLogos src
  withLogosForInput src $ \lg -> do
    r <- runLogos lg src
    if logosStatus r == 0 && scanned == toks && logosNativeTokens r == toks && logosEventCount r == events && logosCommonDigest r == digest
      then
        printf
          "logos conservation: %-10s scan=%d native=%d projected=%d common=%016x spans=%016x\n"
          label
          scanned
          (logosNativeTokens r)
          (logosEventCount r)
          (logosCommonDigest r)
          (logosNativeDigest r)
      else error ("logos conservation broken on " <> label <> ": " <> show r <> " versus " <> show (toks, events, digest))

conserve :: (String, Int, ByteString) -> IO ()
conserve (label, toks, src) = case engines of
  [] -> pure ()
  ((e0, f0) : rest) -> do
    r0 <- f0 src
    if length r0 /= toks
      then error ("corpus off on " <> label <> ": expected " <> show toks <> " tokens, got " <> show (length r0))
      else
        forM_
          rest
          ( \(e, f) -> do
              r <- f src
              if r == r0 then pure () else error ("conservation broken on " <> label <> ": " <> e <> " vs " <> e0)
          )
    forM_
      scans
      ( \(e, f) -> do
          n <- f src
          if n == toks then pure () else error ("scan count off on " <> label <> ": " <> e)
      )
    case (semanticLexer src, semanticAeson src) of
      (Right ours, Right aeson)
        | ours == aeson -> pure ()
        | otherwise -> error ("Aeson semantic mismatch on " <> label)
      (ours, aeson) -> error ("Aeson semantic error on " <> label <> ": " <> show (ours, aeson))
