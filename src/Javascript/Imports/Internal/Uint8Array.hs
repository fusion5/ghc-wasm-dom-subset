{-# OPTIONS_GHC -Wno-orphans #-}

module Javascript.Imports.Internal.Uint8Array
  ( JSUint8Array (..),
    byteArrayToJSUint8Array,
    jsUint8ArrayToByteArray,
    byteStringToJSUint8Array,
    jsUint8ArrayToByteString,
  )
where

import Data.ByteArray qualified as BA
import Data.ByteString (ByteString)
import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import GHC.Wasm
import Javascript.Imports.Internal.DSL (withGetProperty)
import Javascript.Imports.Internal.Object (Object (..))
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Prelude

newtype JSUint8Array = JSUint8Array {uint8ArrayToObject :: Object}
  deriving (ToJSVal)

instance FromJSVal JSUint8Array where
  fromJSVal = pure . checkIfUint8Array

instance ToJSVal ByteString where
  toJSVal bytes = byteStringToJSUint8Array bytes >>= toJSVal

instance FromJSVal ByteString where
  fromJSVal value = traverse jsUint8ArrayToByteString (checkIfUint8Array value)

jsUint8ArrayLength :: JSUint8Array -> IO Int
jsUint8ArrayLength (JSUint8Array (Object arr)) =
  withGetProperty arr "length" fromJSValUnchecked

foreign import javascript unsafe "new Uint8Array(__exports.memory.buffer).set($1, $2)"
  jsCopyUint8ArrayToRTS :: JSUint8Array -> Ptr Word8 -> IO ()

-- The slice is crucial, without it the array becomes invalid when ghc reorganises
-- its memory, as it does not get a stable pointer but just a normal pointer
foreign import javascript unsafe "$2 === 0 ? new Uint8Array(0) : new Uint8Array(__exports.memory.buffer, $1, $2).slice()"
  jsCopyRTSToUint8Array :: Ptr Word8 -> Int -> IO JSUint8Array

foreign import javascript unsafe "$1 instanceof Uint8Array"
  jsIsUint8Array :: JSVal -> Bool

checkIfUint8Array :: JSVal -> Maybe JSUint8Array
checkIfUint8Array javascriptValue =
  if jsIsUint8Array javascriptValue
    then Just $ JSUint8Array $ Object javascriptValue
    else Nothing

jsUint8ArrayToByteArray :: (BA.ByteArray a) => JSUint8Array -> IO a
jsUint8ArrayToByteArray javascriptUint8Array = do
  size <- jsUint8ArrayLength javascriptUint8Array
  BA.create size $ jsCopyUint8ArrayToRTS javascriptUint8Array

byteArrayToJSUint8Array :: (BA.ByteArrayAccess a) => a -> IO JSUint8Array
byteArrayToJSUint8Array bytes =
  BA.withByteArray bytes $ \bufferPointer ->
    jsCopyRTSToUint8Array bufferPointer (BA.length bytes)

jsUint8ArrayToByteString :: JSUint8Array -> IO ByteString
jsUint8ArrayToByteString = jsUint8ArrayToByteArray

byteStringToJSUint8Array :: ByteString -> IO JSUint8Array
byteStringToJSUint8Array = byteArrayToJSUint8Array
