module GHC.Wasm
  ( module Export,
    unwrapJSString,
    decodeJSString,
    encodeJSString,
  )
where

import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Lazy qualified as BSL
import Data.ByteString.Unsafe qualified as BSU
import Data.Either.Extra (mapLeft)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word8)
import Foreign.C.Types (CChar)
import Foreign.Ptr (Ptr)
import GHC.Wasm.Prim as Export
import Prelude

instance IsString JSString where
  fromString = toJSString

unwrapJSString :: JSString -> JSVal
unwrapJSString (JSString value) = value

foreign import javascript unsafe "(new TextDecoder('utf-8', {fatal: false})).decode(new Uint8Array(__exports.memory.buffer, $1, $2))"
  jsDecodeUtf8 :: Ptr CChar -> Int -> IO JSString

foreign import javascript unsafe "($1).length"
  jsStringUtf16Length :: JSString -> IO Int

foreign import javascript unsafe "(new TextEncoder()).encodeInto($1, new Uint8Array(__exports.memory.buffer, $2, $3)).written"
  jsEncodeUtf8Into :: JSString -> Ptr Word8 -> Int -> IO Int

jsStringToByteString :: JSString -> IO ByteString
jsStringToByteString javascriptString = do
  utf16Length <- jsStringUtf16Length javascriptString
  let maximumByteLength = utf16Length * 3
  BSI.createAndTrim maximumByteLength $ \bufferPointer ->
    jsEncodeUtf8Into javascriptString bufferPointer maximumByteLength

byteStringToJSString :: ByteString -> IO JSString
byteStringToJSString bytes =
  BSU.unsafeUseAsCStringLen bytes $ \(bufferPointer, byteLength) ->
    jsDecodeUtf8 bufferPointer byteLength

decodeJSString :: (Aeson.FromJSON a) => JSString -> IO (Either Text a)
decodeJSString javascriptString = do
  bytes <- jsStringToByteString javascriptString
  pure $ mapLeft T.pack $ Aeson.eitherDecodeStrict' bytes

encodeJSString :: (Aeson.ToJSON a) => a -> IO JSString
encodeJSString value =
  byteStringToJSString $ BSL.toStrict $ Aeson.encode value
