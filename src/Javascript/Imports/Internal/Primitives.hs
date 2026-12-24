module Javascript.Imports.Internal.Primitives
  ( JSMarshal (..),
    jsCloneJSVal,
    jsCheckedWrap,
    jsIsNullish,
    jsNull,
    jsIsNull,
    jsIsUndefined,
    jsNewArray,
    jsPushArray,
    jsIsArray,
    jsArrayLength,
    jsArrayIndex,
    jsTextToJSString,
    jsStringToText,
    jsStringToUtf8ByteString,
    jsUtf8ByteStringToJSString,
    jsWithTextJSString,
  )
where

import Control.Exception (bracket, evaluate)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Unsafe qualified as BSU
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TEE
import Data.Word (Word8)
import Foreign.C.Types (CChar)
import Foreign.Ptr (Ptr)
import GHC.Wasm
import Prelude

-- | Bidirectional marshaling between Haskell values and JavaScript 'JSVal' handles.
--
-- Ownership rules (so @jsWith*@ brackets can safely call 'freeJSVal'):
--
-- * 'jsToJSVal' returns a fresh 'JSVal' handle that the caller owns and must
--   eventually free (for @JSVal@/@JS*@ wrappers, this clones the handle so
--   freeing the returned handle does not invalidate the original).
-- * 'jsFromJSVal' and 'jsFromJSValUnchecked' return a value that does not
--   depend on the input 'JSVal' handle staying alive (Haskell data is read
--   strictly in 'IO', and @JSVal@/@JS*@ wrappers return a fresh cloned handle).
class JSMarshal a where
  jsToJSVal :: a -> IO JSVal
  jsFromJSVal :: JSVal -> IO (Maybe a)
  jsFromJSValUnchecked :: JSVal -> IO a
  jsFromJSValUnchecked value =
    jsFromJSVal value >>= \case
      Just x -> pure x
      Nothing -> error "jsFromJSValUnchecked: failed to marshal JSVal"

withTempJSVal :: IO JSVal -> (JSVal -> IO a) -> IO a
withTempJSVal acquire action =
  bracket acquire freeJSVal (\value -> action value >>= evaluate)

-- | Allocates a fresh 'JSVal' handle referencing the same underlying JS value.
foreign import javascript unsafe "$1"
  jsCloneJSVal :: JSVal -> IO JSVal

foreign import javascript unsafe "null"
  jsNull :: IO JSVal

foreign import javascript unsafe "$1 === null"
  jsIsNull :: JSVal -> IO Bool

foreign import javascript unsafe "$1 === undefined"
  jsIsUndefined :: JSVal -> IO Bool

foreign import javascript unsafe "$1 === null || $1 === undefined"
  jsIsNullish :: JSVal -> IO Bool

foreign import javascript unsafe "typeof $1 === 'string'"
  jsIsString :: JSVal -> IO Bool

-- | Runs an 'IO' type check on a 'JSVal' and, if it passes, wraps a fresh
-- clone of the handle. The result is independent of the input handle's
-- lifetime, as required by the 'JSMarshal' ownership contract.
jsCheckedWrap :: (JSVal -> IO Bool) -> (JSVal -> a) -> JSVal -> IO (Maybe a)
jsCheckedWrap check wrap value = do
  ok <- check value
  if ok
    then Just . wrap <$> jsCloneJSVal value
    else pure Nothing

foreign import javascript unsafe "$1.length"
  jsStringUtf16Length :: JSString -> IO Int

foreign import javascript unsafe "$2 === 0 ? '' : (globalThis.__ghcWasmTextDecoder ||= new TextDecoder('utf-8', {fatal: false})).decode(new Uint8Array(__exports.memory.buffer, $1, $2))"
  jsDecodeUtf8 :: Ptr CChar -> Int -> IO JSString

foreign import javascript unsafe "(globalThis.__ghcWasmTextEncoder ||= new TextEncoder()).encodeInto($1, new Uint8Array(__exports.memory.buffer, $2, $3)).written"
  jsEncodeUtf8Into :: JSString -> Ptr Word8 -> Int -> IO Int

jsStringToUtf8ByteString :: JSString -> IO ByteString
jsStringToUtf8ByteString javascriptString = do
  utf16Length <- jsStringUtf16Length javascriptString
  if utf16Length <= 0
    then pure BS.empty
    else do
      let maximumByteLength = utf16Length * 3
      BSI.createAndTrim maximumByteLength $ \bufferPointer ->
        jsEncodeUtf8Into javascriptString bufferPointer maximumByteLength

jsUtf8ByteStringToJSString :: ByteString -> IO JSString
jsUtf8ByteStringToJSString bytes =
  BSU.unsafeUseAsCStringLen bytes $ \(bufferPointer, byteLength) ->
    jsDecodeUtf8 bufferPointer byteLength

jsWithTextJSString :: Text -> (JSString -> IO a) -> IO a
jsWithTextJSString txt action =
  withTempJSVal (jsUnwrapJSString <$> jsUtf8ByteStringToJSString (TE.encodeUtf8 txt)) (action . JSString)

jsTextToJSString :: Text -> JSString
jsTextToJSString = toJSString . T.unpack

jsStringToText :: JSString -> Text
jsStringToText = T.pack . fromJSString

instance JSMarshal JSVal where
  jsToJSVal = jsCloneJSVal
  jsFromJSVal value = Just <$> jsCloneJSVal value
  jsFromJSValUnchecked = jsCloneJSVal

instance JSMarshal JSString where
  jsToJSVal (JSString value) = jsCloneJSVal value
  jsFromJSVal = jsCheckedWrap jsIsString JSString

instance JSMarshal Text where
  jsToJSVal txt = jsUnwrapJSString <$> jsUtf8ByteStringToJSString (TE.encodeUtf8 txt)
  jsFromJSVal = strictFromJSVal jsIsString $ \value ->
    TE.decodeUtf8With TEE.lenientDecode <$> jsStringToUtf8ByteString (JSString value)

foreign import javascript unsafe "$1 ? true : false"
  jsFromBool :: Bool -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'boolean'"
  jsIsBool :: JSVal -> IO Bool

foreign import javascript unsafe "Boolean($1)"
  jsToBool :: JSVal -> IO Bool

-- | Runs a type check and, if it passes, a read, both strictly in 'IO', so the
-- result never references the 'JSVal' handle lazily.
strictFromJSVal :: (JSVal -> IO Bool) -> (JSVal -> IO a) -> JSVal -> IO (Maybe a)
strictFromJSVal check convert value = do
  ok <- check value
  if ok
    then do
      x <- convert value
      x `seq` pure (Just x)
    else pure Nothing

instance JSMarshal Bool where
  jsToJSVal = jsFromBool
  jsFromJSVal = strictFromJSVal jsIsBool jsToBool

foreign import javascript unsafe "$1"
  jsFromInt :: Int -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'number' && Number.isInteger($1) && $1 >= -2147483648 && $1 <= 2147483647"
  jsIsInt :: JSVal -> IO Bool

foreign import javascript unsafe "$1"
  jsToInt :: JSVal -> IO Int

instance JSMarshal Int where
  jsToJSVal = jsFromInt
  jsFromJSVal = strictFromJSVal jsIsInt jsToInt

foreign import javascript unsafe "$1"
  jsFromInt64 :: Int64 -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'bigint' && $1 >= -9223372036854775808n && $1 <= 9223372036854775807n"
  jsIsInt64 :: JSVal -> IO Bool

foreign import javascript unsafe "$1"
  jsToInt64 :: JSVal -> IO Int64

instance JSMarshal Int64 where
  jsToJSVal = jsFromInt64
  jsFromJSVal = strictFromJSVal jsIsInt64 jsToInt64

foreign import javascript unsafe "$1"
  jsFromDouble :: Double -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'number'"
  jsIsDouble :: JSVal -> IO Bool

foreign import javascript unsafe "$1"
  jsToDouble :: JSVal -> IO Double

instance JSMarshal Double where
  jsToJSVal = jsFromDouble
  jsFromJSVal = strictFromJSVal jsIsDouble jsToDouble

instance (JSMarshal a) => JSMarshal (Maybe a) where
  jsToJSVal Nothing = jsNull
  jsToJSVal (Just x) = jsToJSVal x
  jsFromJSVal value = do
    nullish <- jsIsNullish value
    if nullish
      then pure (Just Nothing)
      else fmap Just <$> jsFromJSVal value

foreign import javascript unsafe "[]"
  jsNewArray :: IO JSVal

foreign import javascript unsafe "$1.push($2)"
  jsPushArray :: JSVal -> JSVal -> IO ()

foreign import javascript unsafe "Array.isArray($1)"
  jsIsArray :: JSVal -> IO Bool

foreign import javascript unsafe "$1.length"
  jsArrayLength :: JSVal -> IO Int

foreign import javascript unsafe "$1[$2]"
  jsArrayIndex :: JSVal -> Int -> IO JSVal

instance (JSMarshal a) => JSMarshal [a] where
  jsToJSVal xs = do
    arr <- jsNewArray
    mapM_ (\x -> withTempJSVal (jsToJSVal x) (jsPushArray arr)) xs
    pure arr
  jsFromJSVal value = do
    isArray <- jsIsArray value
    if not isArray
      then pure Nothing
      else do
        len <- jsArrayLength value
        let go idx acc
              | idx >= len = pure $ Just (reverse acc)
              | otherwise = do
                  mElem <- withTempJSVal (jsArrayIndex value idx) jsFromJSVal
                  case mElem of
                    Nothing -> pure Nothing
                    Just x -> go (idx + 1) (x : acc)
        go 0 []
