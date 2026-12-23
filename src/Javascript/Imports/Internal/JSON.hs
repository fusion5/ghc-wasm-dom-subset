module Javascript.Imports.Internal.JSON
  ( jsDecodeJSString,
    jsEncodeJSString,
    jsJSONParse,
    jsJSONStringify,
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
import Javascript.Imports.Internal.DSL (jsWithGetProperty, jsWithGlobal)
import Miso.DSL (FromJSVal (..))
import Miso.FFI qualified as FFI
import Prelude

foreign import javascript unsafe "(globalThis.__ghcWasmTextDecoder ??= new TextDecoder('utf-8', {fatal: false})).decode(new Uint8Array(__exports.memory.buffer, $1, $2))"
  jsDecodeUtf8 :: Ptr CChar -> Int -> IO JSString

foreign import javascript unsafe "(globalThis.__ghcWasmTextEncoder ??= new TextEncoder()).encodeInto($1, new Uint8Array(__exports.memory.buffer, $2, $3)).written"
  jsEncodeUtf8Into :: JSString -> Ptr Word8 -> Int -> IO Int

jsStringUtf16Length :: JSString -> IO Int
jsStringUtf16Length javascriptString =
  jsWithGetProperty (jsUnwrapJSString javascriptString) "length" fromJSValUnchecked

jsJSONParse :: JSString -> IO JSVal
jsJSONParse javascriptString =
  jsWithGlobal "JSON" $ \json ->
    FFI.callFunction json "parse" [jsUnwrapJSString javascriptString]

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

jsDecodeJSString :: (Aeson.FromJSON a) => JSString -> IO (Either Text a)
jsDecodeJSString javascriptString = do
  bytes <- jsStringToUtf8ByteString javascriptString
  pure $ first T.pack $ Aeson.eitherDecodeStrict' bytes

jsEncodeJSString :: (Aeson.ToJSON a) => a -> IO JSString
jsEncodeJSString value =
  utf8ByteStringToJSString $ BSL.toStrict $ Aeson.encode value

jsValToAeson :: (Aeson.FromJSON a) => JSVal -> IO (Either Text a)
jsValToAeson javascriptValue =
  jsJSONStringify javascriptValue >>= jsDecodeJSString
