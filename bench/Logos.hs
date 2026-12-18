{-# LANGUAGE ForeignFunctionInterface #-}

-- | Zero-copy Logos over caller-owned, reusable span storage, behind an
-- explicit in-process C ABI.  The common digest is the same raw projection
-- the jsmn and Haskell arms use: container open/close events, raw escaped
-- string spans, raw number spans, and literal classes.  It is not decoded
-- JSON, native token-list equality, or full-document validation.
module Logos
  ( Logos,
    LogosResult (..),
    withLogos,
    withLogosForInput,
    runLogos,
    runLogosProjection,
    scanLogos,
    logosSpans,
  )
where

import Control.Exception (bracket)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Int (Int64)
import Data.Word (Word64, Word8)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)

data LogosContext

newtype Logos = Logos (Ptr LogosContext)

data LogosResult = LogosResult
  { logosStatus :: !Int,
    logosNativeTokens :: !Int,
    logosEventCount :: !Int,
    logosCommonDigest :: !Word64,
    logosNativeDigest :: !Word64,
    logosErrorOffset :: !Int
  }
  deriving (Eq, Show)

foreign import ccall unsafe "jsonl_logos_create"
  c_create :: CSize -> IO (Ptr LogosContext)

foreign import ccall unsafe "jsonl_logos_destroy"
  c_destroy :: Ptr LogosContext -> IO ()

foreign import ccall unsafe "jsonl_logos_scan"
  c_scan :: CString -> CSize -> IO Int64

foreign import ccall unsafe "jsonl_logos_run"
  c_run :: Ptr LogosContext -> CString -> CSize -> CInt -> Ptr CUInt -> Ptr CUInt -> Ptr Word64 -> Ptr Word64 -> Ptr CUInt -> IO CInt

foreign import ccall unsafe "jsonl_logos_span"
  c_span :: Ptr LogosContext -> CSize -> Ptr CUInt -> Ptr CUInt -> Ptr Word8 -> IO CInt

-- | Allocate one span array and reuse it for every parse with this handle.
withLogos :: Int -> (Logos -> IO a) -> IO a
withLogos capacity
  | capacity <= 0 = error "withLogos: capacity must be positive"
  | otherwise = bracket create (c_destroy . unLogos)
  where
    create = do
      p <- c_create (fromIntegral capacity)
      if p == nullPtr then error "withLogos: span allocation failed" else pure (Logos p)
    unLogos (Logos p) = p

-- | Native token count with no span storage and no digest.  A negative result
-- encodes a lexical error as @-(offset + 1)@; @0@ is an accepted empty input.
scanLogos :: ByteString -> IO Int
scanLogos src = fromIntegral <$> unsafeUseAsCStringLen src (\(p, len) -> c_scan p (fromIntegral len))

-- | Size caller storage with a token-free count pass.  This setup pass is
-- outside every timed region; only lexically valid inputs are supported.
withLogosForInput :: ByteString -> (Logos -> IO a) -> IO a
withLogosForInput src act = do
  n <- scanLogos src
  if n < 0
    then error ("logos count pass failed at offset: " <> show (-(n + 1)))
    else withLogos (max 1 n) act

-- | Lex into caller storage and consume every native span plus the common
-- projected output.  The native span digest is included here and excluded
-- from the equal-output timing arm.
runLogos :: Logos -> ByteString -> IO LogosResult
runLogos = runLogosWith True

-- | Consume only the common projected output; native-span hashing stays
-- outside the equal-output timing boundary.
runLogosProjection :: Logos -> ByteString -> IO LogosResult
runLogosProjection = runLogosWith False

runLogosWith :: Bool -> Logos -> ByteString -> IO LogosResult
runLogosWith includeNative (Logos ctx) src = unsafeUseAsCStringLen src $ \(p, len) ->
  alloca $ \nativePtr ->
    alloca $ \eventsPtr ->
      alloca $ \commonPtr ->
        alloca $ \nativeDigestPtr ->
          alloca $ \errPtr -> do
            status <- c_run ctx p (fromIntegral len) (if includeNative then 1 else 0) nativePtr eventsPtr commonPtr nativeDigestPtr errPtr
            native <- peek nativePtr
            events <- peek eventsPtr
            common <- peek commonPtr
            spans <- peek nativeDigestPtr
            errOff <- peek errPtr
            pure
              LogosResult
                { logosStatus = fromIntegral status,
                  logosNativeTokens = fromIntegral native,
                  logosEventCount = fromIntegral events,
                  logosCommonDigest = common,
                  logosNativeDigest = spans,
                  logosErrorOffset = fromIntegral errOff
                }

-- | Read back the native spans of the most recent run.  Correctness only:
-- this allocates and is never part of a timed region.
logosSpans :: Logos -> ByteString -> Int -> IO [(Word8, ByteString)]
logosSpans (Logos ctx) src count = mapM one [0 .. count - 1]
  where
    one i = alloca $ \startPtr -> alloca $ \endPtr -> alloca $ \classPtr -> do
      ok <- c_span ctx (fromIntegral i) startPtr endPtr classPtr
      if ok == 0
        then error ("logosSpans: index out of range " <> show i)
        else do
          start <- peek startPtr
          end <- peek endPtr
          cls <- peek classPtr
          pure (cls, slice (fromIntegral start) (fromIntegral end))
    slice s e = BS.take (e - s) (BS.drop s src)
