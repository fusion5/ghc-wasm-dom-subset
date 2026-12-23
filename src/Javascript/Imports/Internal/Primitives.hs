module Javascript.Imports.Internal.Primitives
  ( JSMarshal (..),
    jsCloneJSVal,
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

import Control.Exception (bracket)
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
-- Ownership contract:
--
-- * 'jsToJSVal' always returns a fresh 'JSVal' handle independent of the input
--   value's lifetime (safe to pass to 'freeJSVal').
-- * 'jsFromJSVal' and 'jsFromJSValUnchecked' always return a Haskell value
--   independent of the input 'JSVal' handle's lifetime (safe to use inside
--   bracketed scopes that free the input 'JSVal' on exit).
class JSMarshal a where
  jsToJSVal :: a -> IO JSVal
  jsFromJSVal :: JSVal -> IO (Maybe a)
  jsFromJSValUnchecked :: JSVal -> IO a
  jsFromJSValUnchecked value =
    jsFromJSVal value >>= \case
      Just x -> pure x
      Nothing -> error "jsFromJSValUnchecked: failed to marshal JSVal"

withTempJSVal :: IO JSVal -> (JSVal -> IO a) -> IO a
withTempJSVal acquire = bracket acquire freeJSVal

-- | Allocates a fresh 'JSVal' handle referencing the same underlying JS value.
foreign import javascript unsafe "$1"
  jsCloneJSVal :: JSVal -> IO JSVal

foreign import javascript unsafe "null"
  jsNull :: IO JSVal

foreign import javascript unsafe "$1 === null"
  jsIsNull :: JSVal -> Bool

foreign import javascript unsafe "$1 === undefined"
  jsIsUndefined :: JSVal -> Bool

foreign import javascript unsafe "typeof $1 === 'string'"
  jsIsString :: JSVal -> Bool

foreign import javascript unsafe "$1.length"
  jsStringUtf16Length :: JSString -> IO Int

foreign import javascript unsafe "$2 === 0 ? '' : (globalThis.__ghcWasmTextDecoder ??= new TextDecoder('utf-8', {fatal: false})).decode(new Uint8Array(__exports.memory.buffer, $1, $2))"
  jsDecodeUtf8 :: Ptr CChar -> Int -> IO JSString

foreign import javascript unsafe "(globalThis.__ghcWasmTextEncoder ??= new TextEncoder()).encodeInto($1, new Uint8Array(__exports.memory.buffer, $2, $3)).written"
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
  jsFromJSVal value
    | jsIsString value = Just . JSString <$> jsCloneJSVal value
    | otherwise = pure Nothing

instance JSMarshal Text where
  jsToJSVal txt = jsUnwrapJSString <$> jsUtf8ByteStringToJSString (TE.encodeUtf8 txt)
  jsFromJSVal value
    | jsIsString value = do
        bytes <- jsStringToUtf8ByteString (JSString value)
        pure $! Just $! TE.decodeUtf8With TEE.lenientDecode bytes
    | otherwise = pure Nothing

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
  jsFromJSVal value
    | jsIsNull value || jsIsUndefined value = pure (Just Nothing)
    | otherwise = fmap Just <$> jsFromJSVal value

foreign import javascript unsafe "[]"
  jsNewArray :: IO JSVal

foreign import javascript unsafe "$1.push($2)"
  jsPushArray :: JSVal -> JSVal -> IO ()

foreign import javascript unsafe "Array.isArray($1)"
  jsIsArray :: JSVal -> Bool

foreign import javascript unsafe "$1.length"
  jsArrayLength :: JSVal -> IO Int

foreign import javascript unsafe "$1[$2]"
  jsArrayIndex :: JSVal -> Int -> IO JSVal

instance (JSMarshal a) => JSMarshal [a] where
  jsToJSVal xs = do
    arr <- jsNewArray
    mapM_ (\x -> withTempJSVal (jsToJSVal x) (jsPushArray arr)) xs
    pure arr
  jsFromJSVal value
    | not (jsIsArray value) = pure Nothing
    | otherwise = do
        len <- jsArrayLength value
        let go idx acc
              | idx >= len = pure $ Just (reverse acc)
              | otherwise = do
                  mElem <- withTempJSVal (jsArrayIndex value idx) jsFromJSVal
                  case mElem of
                    Nothing -> pure Nothing
                    Just x -> go (idx + 1) (x : acc)
        go 0 []
