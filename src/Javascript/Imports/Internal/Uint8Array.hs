{-# OPTIONS_GHC -Wno-orphans #-}

module Javascript.Imports.Internal.Uint8Array
  ( JSUint8Array (..),
    jsByteArrayToJSUint8Array,
    jsUint8ArrayToByteArray,
  )
where

import Data.ByteArray qualified as BA
import Data.ByteString (ByteString)
import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsWithGetProperty)
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.Primitives (JSMarshal (..), jsCloneJSVal)
import Prelude

newtype JSUint8Array = JSUint8Array {jsUint8ArrayToObject :: JSObject}

instance JSMarshal JSUint8Array where
  jsToJSVal (JSUint8Array obj) = jsToJSVal obj
  jsFromJSVal value
    | jsIsUint8Array value = Just . JSUint8Array . JSObject <$> jsCloneJSVal value
    | otherwise = pure Nothing

instance JSMarshal ByteString where
  jsToJSVal bytes = do
    JSUint8Array (JSObject rawArray) <- jsByteArrayToJSUint8Array bytes
    pure rawArray
  jsFromJSVal value
    | jsIsUint8Array value = Just <$> jsUint8ArrayToByteArray (JSUint8Array (JSObject value))
    | otherwise = pure Nothing

jsUint8ArrayLength :: JSUint8Array -> IO Int
jsUint8ArrayLength (JSUint8Array (JSObject arr)) =
  jsWithGetProperty arr "length" jsFromJSValUnchecked

foreign import javascript unsafe "new Uint8Array(__exports.memory.buffer).set($1, $2)"
  jsCopyUint8ArrayToRTS :: JSUint8Array -> Ptr Word8 -> IO ()

-- The slice is crucial, without it the array becomes invalid when ghc reorganises
-- its memory, as it does not get a stable pointer but just a normal pointer
foreign import javascript unsafe "$2 === 0 ? new Uint8Array(0) : new Uint8Array(__exports.memory.buffer, $1, $2).slice()"
  jsCopyRTSToUint8Array :: Ptr Word8 -> Int -> IO JSUint8Array

foreign import javascript unsafe "$1 instanceof Uint8Array"
  jsIsUint8Array :: JSVal -> Bool

jsUint8ArrayToByteArray :: (BA.ByteArray a) => JSUint8Array -> IO a
jsUint8ArrayToByteArray javascriptUint8Array = do
  size <- jsUint8ArrayLength javascriptUint8Array
  BA.create size $ jsCopyUint8ArrayToRTS javascriptUint8Array

jsByteArrayToJSUint8Array :: (BA.ByteArrayAccess a) => a -> IO JSUint8Array
jsByteArrayToJSUint8Array bytes =
  BA.withByteArray bytes $ \bufferPointer ->
    jsCopyRTSToUint8Array bufferPointer (BA.length bytes)
