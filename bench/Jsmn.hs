{-# LANGUAGE ForeignFunctionInterface #-}

-- | Strict jsmn over caller-owned, reusable token storage.  The common digest
-- is a raw projection, not decoded JSON values or native token-list equality.
module Jsmn
  ( Jsmn,
    JsmnResult (..),
    withJsmn,
    withJsmnForInput,
    runJsmn,
    runJsmnProjection,
    scanJsmn,
  )
where

import Control.Exception (bracket)
import Data.ByteString (ByteString)
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Word (Word64)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)

data JsmnContext

newtype Jsmn = Jsmn (Ptr JsmnContext)

data JsmnResult = JsmnResult
  { jsmnStatus :: !Int,
    jsmnNativeTokens :: !Int,
    jsmnProjectedEvents :: !Int,
    jsmnCommonDigest :: !Word64,
    jsmnSpanDigest :: !Word64
  }
  deriving (Eq, Show)

foreign import ccall unsafe "jsonl_jsmn_create"
  c_create :: CUInt -> IO (Ptr JsmnContext)

foreign import ccall unsafe "jsonl_jsmn_destroy"
  c_destroy :: Ptr JsmnContext -> IO ()

foreign import ccall unsafe "jsonl_jsmn_count"
  c_count :: CString -> CSize -> IO CInt

foreign import ccall unsafe "jsonl_jsmn_run"
  c_run :: Ptr JsmnContext -> CString -> CSize -> CInt -> Ptr CUInt -> Ptr CUInt -> Ptr Word64 -> Ptr Word64 -> IO CInt

-- | Allocate one token array and reuse it for every parse with this handle.
withJsmn :: Int -> (Jsmn -> IO a) -> IO a
withJsmn capacity
  | capacity <= 0 = error "withJsmn: capacity must be positive"
  | otherwise = bracket create (c_destroy . unJsmn)
  where
    create = do
      p <- c_create (fromIntegral capacity)
      if p == nullPtr then error "withJsmn: token allocation failed" else pure (Jsmn p)
    unJsmn (Jsmn p) = p

-- | Scan and count native tokens without allocating or filling token spans.
-- This is a separate output contract from 'runJsmnProjection'; on malformed
-- input, jsmn's token-free path can differ from its materialising path.
scanJsmn :: ByteString -> IO Int
scanJsmn src = fromIntegral <$> unsafeUseAsCStringLen src (\(p, len) -> c_count p (fromIntegral len))

-- | Size caller storage with a token-free count pass.  This setup pass is
-- outside every timed region; only valid inputs are supported by this helper.
withJsmnForInput :: ByteString -> (Jsmn -> IO a) -> IO a
withJsmnForInput src act = do
  n <- scanJsmn src
  if n <= 0
    then error ("jsmn count pass failed: " <> show n)
    else withJsmn n act

-- | Parse and consume every native span plus the common projected output.
-- Negative status is jsmn's NOMEM/INVAL/PART code, or -4 for an inconsistent
-- native token tree discovered by the projection adapter.
runJsmn :: Jsmn -> ByteString -> IO JsmnResult
runJsmn = runJsmnWith True

-- | Consume only the common projected output; native-span hashing belongs to
-- correctness and is deliberately outside the equal-output timing boundary.
runJsmnProjection :: Jsmn -> ByteString -> IO JsmnResult
runJsmnProjection = runJsmnWith False

runJsmnWith :: Bool -> Jsmn -> ByteString -> IO JsmnResult
runJsmnWith includeSpans (Jsmn ctx) src = unsafeUseAsCStringLen src $ \(p, len) ->
  alloca $ \nativePtr ->
    alloca $ \eventsPtr ->
      alloca $ \commonPtr ->
        alloca $ \spansPtr -> do
          status <- c_run ctx p (fromIntegral len) (if includeSpans then 1 else 0) nativePtr eventsPtr commonPtr spansPtr
          native <- peek nativePtr
          events <- peek eventsPtr
          common <- peek commonPtr
          spans <- peek spansPtr
          pure
            JsmnResult
              { jsmnStatus = fromIntegral status,
                jsmnNativeTokens = fromIntegral native,
                jsmnProjectedEvents = fromIntegral events,
                jsmnCommonDigest = common,
                jsmnSpanDigest = spans
              }
