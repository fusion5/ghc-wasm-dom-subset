module Javascript.Imports.Internal.Uint8Array
  ( module Javascript.Imports.Internal.Uint8Array,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Unsafe qualified as BSU
import Data.Word (Word8)
import Foreign.Ptr (Ptr, castPtr)
import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Prelude

newtype JSUint8Array = JSUint8Array {uint8ArrayToObject :: Object}
  deriving (ToJSVal)

instance FromJSVal JSUint8Array where
  fromJSVal = pure . checkIfUint8Array

instance ToJSVal ByteString where
  toJSVal bytes = mkJSUint8Array bytes >>= toJSVal

instance FromJSVal ByteString where
  fromJSVal value = traverse toByteString (checkIfUint8Array value)

foreign import javascript unsafe "$1.length"
  jsUint8ArrayLength :: JSUint8Array -> IO Int

{- CR: `jsCloneJSUint8Array` is unused anywhere in the project (hidden by the
module self-export). -}
foreign import javascript unsafe "new Uint8Array($1)"
  jsCloneJSUint8Array :: JSUint8Array -> IO JSUint8Array

foreign import javascript unsafe "new Uint8Array(__exports.memory.buffer).set($1, $2)"
  jsCopyUint8ArrayToRTS :: JSUint8Array -> Ptr Word8 -> IO ()

-- The slice is crucial, without it the array becomes invalid when ghc reorganises
-- its memory, as it does not get a stable pointer but just a normal pointer
foreign import javascript unsafe "new Uint8Array(__exports.memory.buffer, $1, $2).slice()"
  jsCopyRTSToUint8Array :: Ptr Word8 -> Int -> IO JSUint8Array

foreign import javascript unsafe "$1 instanceof Uint8Array"
  jsIsUint8Array :: JSVal -> Bool

checkIfUint8Array :: JSVal -> Maybe JSUint8Array
checkIfUint8Array jsValue =
  if jsIsUint8Array jsValue
    then Just $ JSUint8Array $ Object jsValue
    else Nothing

toByteString :: JSUint8Array -> IO ByteString
toByteString javascriptUint8Array = do
  {- CR: This comment is misleading — `jsCopyUint8ArrayToRTS` is an `unsafe`
  (synchronous) FFI call, so WASM cannot re-enter or resize `memory.buffer`
  during `.set(...)`. -}
  -- It might be more correct to use a stable pointer to avoid an edge case in which the pointer
  -- becomes invalid, since this is not an atomic operation across the js/wasm boundary, and
  -- wasm might resize its memory.buffer making this an operation with unknown consequences
  size <- jsUint8ArrayLength javascriptUint8Array
  BSI.create size $ jsCopyUint8ArrayToRTS javascriptUint8Array

{- CR: Asymmetric naming between the two conversion directions: `mkJSUint8Array`
vs `toByteString` (compare `fromByteString`/`toByteString` or
`byteStringToJSUint8Array`/`jsUint8ArrayToByteString`). -}
mkJSUint8Array :: ByteString -> IO JSUint8Array
mkJSUint8Array bytes =
  BSU.unsafeUseAsCStringLen bytes $ \(bufferPointer, size) ->
    jsCopyRTSToUint8Array (castPtr bufferPointer) size
