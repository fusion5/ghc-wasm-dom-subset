module Javascript.Imports.Internal.Uint8Array
  ( module Javascript.Imports.Internal.Uint8Array,
  )
where

import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import GHC.Wasm
import Prelude

newtype JSUint8Array = JSUint8Array {unwrapUint8Array :: JSVal}

foreign import javascript unsafe "$1.length"
  jsUint8ArrayLength :: JSUint8Array -> IO Int

foreign import javascript unsafe "new Uint8Array($1)"
  jsCloneJSUint8Array :: JSUint8Array -> IO JSUint8Array

{- CR: `jsCastToJSUint8Array` is not a cast — `new Uint8Array($1)` allocates a
   new array, copies data, and throws on invalid input. It should return `IO`
   (or callers should validate with `checkIfUint8Array` instead of copying). -}
foreign import javascript unsafe "new Uint8Array($1)"
  jsCastToJSUint8Array :: JSVal -> JSUint8Array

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
    then Just $ JSUint8Array jsValue
    else Nothing
