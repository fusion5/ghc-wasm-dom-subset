module Javascript.Imports.Internal.JSON
  ( jsAesonToJSONString,
    jsJSONStringToAeson,
    jsJSONParse,
    jsJSONStringify,
    jsAesonToJSVal,
    jsValToAeson,
  )
where

import Data.Aeson qualified as Aeson
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Lazy qualified as BSL
import Data.ByteString.Unsafe qualified as BSU
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word8)
import Foreign.C.Types (CChar)
import Foreign.Ptr (Ptr)
import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsWithGetProperty, jsWithGlobal, jsWithJSVal)
import Miso.DSL (FromJSVal (..))
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Prelude

foreign import javascript unsafe "(globalThis.__ghcWasmTextDecoder ??= new TextDecoder('utf-8', {fatal: false})).decode(new Uint8Array(__exports.memory.buffer, $1, $2))"
  jsDecodeUtf8 :: Ptr CChar -> Int -> IO JSString

foreign import javascript unsafe "(globalThis.__ghcWasmTextEncoder ??= new TextEncoder()).encodeInto($1, new Uint8Array(__exports.memory.buffer, $2, $3)).written"
  jsEncodeUtf8Into :: JSString -> Ptr Word8 -> Int -> IO Int

jsStringUtf16Length :: JSString -> IO Int
jsStringUtf16Length javascriptString =
  jsWithGetProperty (jsUnwrapJSString javascriptString) "length" fromJSValUnchecked

-- | Parses a JSON-formatted 'JSString' into a live JavaScript value via @JSON.parse@.
jsJSONParse :: JSString -> IO JSVal
jsJSONParse javascriptString =
  jsWithGlobal "JSON" $ \json ->
    FFI.callFunction json "parse" [jsUnwrapJSString javascriptString]

-- | Serializes a live JavaScript value into a JSON-formatted 'JSString' via @JSON.stringify@.
jsJSONStringify :: JSVal -> IO JSString
jsJSONStringify value =
  jsWithGlobal "JSON" $ \json ->
    JSString <$> FFI.callFunction json "stringify" [value]

jsStringToUtf8ByteString :: JSString -> IO ByteString
jsStringToUtf8ByteString javascriptString = do
  utf16Length <- jsStringUtf16Length javascriptString
  let maximumByteLength = utf16Length * 3
  BSI.createAndTrim maximumByteLength $ \bufferPointer ->
    jsEncodeUtf8Into javascriptString bufferPointer maximumByteLength

utf8ByteStringToJSString :: ByteString -> IO JSString
utf8ByteStringToJSString bytes =
  BSU.unsafeUseAsCStringLen bytes $ \(bufferPointer, byteLength) ->
    jsDecodeUtf8 bufferPointer byteLength

-- | Decodes a JSON-formatted 'JSString' (e.g. from @response.text()@ or @localStorage@)
-- directly into a Haskell value using Aeson, without calling @JSON.parse@ in JavaScript.
jsJSONStringToAeson :: (Aeson.FromJSON a) => JSString -> IO (Either Text a)
jsJSONStringToAeson javascriptString = do
  bytes <- jsStringToUtf8ByteString javascriptString
  pure $ first T.pack $ Aeson.eitherDecodeStrict' bytes

-- | Encodes a Haskell value as a JSON-formatted 'JSString' using Aeson, without
-- calling @JSON.parse@ in JavaScript.
jsAesonToJSONString :: (Aeson.ToJSON a) => a -> IO JSString
jsAesonToJSONString value =
  utf8ByteStringToJSString $ BSL.toStrict $ Aeson.encode value

-- | Converts a Haskell value into a live JavaScript value by encoding it with
-- 'jsAesonToJSONString' and parsing it in JavaScript via 'jsJSONParse'.
jsAesonToJSVal :: (Aeson.ToJSON a) => a -> IO JSVal
jsAesonToJSVal value =
  jsWithJSVal (jsUnwrapJSString <$> jsAesonToJSONString value) $ \rawJsonString ->
    jsJSONParse (JSString rawJsonString)

-- | Converts a live JavaScript value (such as a JS object or array) into a Haskell
-- value by serializing it via 'jsJSONStringify' and decoding with 'jsJSONStringToAeson'.
jsValToAeson :: (Aeson.FromJSON a) => JSVal -> IO (Either Text a)
jsValToAeson javascriptValue =
  jsWithJSVal (jsUnwrapJSString <$> jsJSONStringify javascriptValue) $ \rawJsonString -> do
    isUndef <- DSL.isUndefined rawJsonString
    if isUndef
      then pure $ Left "JSON.stringify returned undefined"
      else jsJSONStringToAeson (JSString rawJsonString)
