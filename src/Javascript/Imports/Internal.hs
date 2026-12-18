{-# LANGUAGE InterruptibleFFI #-}
{-# LANGUAGE MultilineStrings #-}

module Javascript.Imports.Internal
  ( module Javascript.Imports.Internal,
    module Exports,
  )
where

import Foreign.Ptr (Ptr)
import Foreign.StablePtr
import Javascript.Imports.Internal.Array as Exports
import Javascript.Imports.Internal.Event as Exports
import Javascript.Imports.Internal.EventListener as Exports
import Javascript.Imports.Internal.File as Exports
import Javascript.Imports.Internal.HTMLCollection as Exports
import Javascript.Imports.Internal.HTMLElement as Exports
import Javascript.Imports.Internal.HTMLFormElement as Exports
import Javascript.Imports.Internal.Object as Exports
import Javascript.Imports.Internal.ReadableStream as Exports
import Javascript.Imports.Internal.StreamReader as Exports
import Javascript.Imports.Internal.StreamReaderResult as Exports
import Javascript.Imports.Internal.Uint8Array as Exports
import GHC.Wasm
import Relude

-- More inspiration could be taken from
-- https://github.com/dmjio/miso/blob/master/ffi/wasm/Miso/DSL/FFI.hs
-- https://github.com/konn/ghc-wasm-earthly/blob/main/web-sys-hs/src/GHC/Wasm/Web/ReadableStream.hs
-- https://github.com/konn/ghc-wasm-earthly/tree/main/web-sys-hs
-- https://github.com/konn/ghc-wasm-earthly/tree/main/ghc-wasm-jsobjects

instance ToString JSString where
  toString = fromJSString

foreign import javascript unsafe "return $1;"
  jsPointer :: forall a. StablePtr a -> IO JSVal

foreign import javascript unsafe "return $1;"
  jsToPointer :: forall a. JSVal -> IO (StablePtr a)

foreign import javascript unsafe "return null;"
  jsNull :: JSVal

foreign import javascript unsafe "typeof $1 === 'string'"
  jsIsString :: JSVal -> Bool

foreign import javascript unsafe "String($1)"
  jsToString :: JSVal -> JSString

foreign import javascript unsafe "typeof $1 === 'boolean'"
  jsIsBoolean :: JSVal -> Bool

foreign import javascript unsafe "Boolean($1)"
  jsToBoolean :: JSVal -> Bool

foreign import javascript unsafe "$1 === null"
  jsIsNull :: JSVal -> Bool

foreign import javascript safe "{ console.log(JSON.stringify($1, null, 2)); }"
  jsLog :: JSVal -> IO ()

-- The javascript hash function is used because the wasm one is slower
foreign import javascript safe "__to_ghc.hash($1, $2, $3, $4)"
  jsHash :: Int -> Int -> JSUint8Array -> JSUint8Array -> IO JSUint8Array

foreign import javascript safe "new Promise(resolve => setTimeout(resolve, 1000))"
  jsWait :: IO ()

foreign import javascript unsafe "($1).length"
  jsArrayLength :: JSVal -> IO Int

foreign import javascript "($1)[$2]"
  jsArrayAt :: JSVal -> Int -> IO JSVal

foreign import javascript "[]"
  jsEmptyArray :: IO JSVal

foreign import javascript "$1.push($2)"
  jsPush :: JSVal -> JSVal -> IO ()

foreign import javascript unsafe "crypto.getRandomValues(new Uint8Array(__exports.memory.buffer, $1, $2))"
  jsGetRandom :: Ptr Word8 -> Int -> IO ()

foreign import javascript unsafe "sessionStorage.setItem($1, $2)"
  jsSessionStoreSet :: JSString -> JSString -> IO ()

foreign import javascript unsafe "sessionStorage.getItem($1)"
  jsSessionStoreGet :: JSString -> IO JSVal

foreign import javascript unsafe "sessionStorage.removeItem($1)"
  jsSessionStoreRemove :: JSString -> IO ()

foreign import javascript unsafe "localStorage.setItem($1, $2)"
  jsLocalStoreSet :: JSString -> JSString -> IO ()

foreign import javascript unsafe "localStorage.getItem($1)"
  jsLocalStoreGet :: JSString -> IO JSVal

foreign import javascript unsafe "localStorage.removeItem($1)"
  jsLocalStoreRemove :: JSString -> IO ()

foreign import javascript unsafe "{ \"first\": $1, \"second\": $2 }"
  jsPair :: JSVal -> JSVal -> IO JSVal

foreign import javascript unsafe "$1[$2]"
  jsProperty :: JSVal -> JSString -> IO JSVal

foreign import javascript unsafe "$1[$2]"
  jsIntProperty :: JSVal -> JSString -> IO Int

foreign import javascript unsafe "BigInt($1[$2])"
  jsInt64Property :: JSVal -> JSString -> IO Int64

foreign import javascript unsafe "$1"
  jsValToBool :: JSVal -> IO Bool

foreign import javascript "wrapper"
  mkCallback :: (JSVal -> IO ()) -> IO JSVal

foreign import javascript unsafe "$1.enqueue($2)"
  jsEnqueue :: JSVal -> JSUint8Array -> IO ()

foreign import javascript unsafe "$1.close()"
  jsClose :: JSVal -> IO ()

foreign import javascript interruptible "return await $1;"
  jsAwait :: JSVal -> IO JSVal

foreign import javascript unsafe "$1.error($2)"
  jsError :: JSVal -> JSVal -> IO ()

foreign import javascript unsafe "{ \"Left\": $1 }"
  jsLeftObject :: JSVal -> IO JSVal

foreign import javascript unsafe "{ \"Right\": $1 }"
  jsRightObject :: JSVal -> IO JSVal

foreign import javascript unsafe "crypto.randomUUID()"
  jsRandomUUID :: IO JSString

foreign import javascript unsafe "$1"
  jsWord64ToVal :: Word64 -> IO JSVal

foreign import javascript unsafe "JSON.parse($1)"
  jsJSONParse :: JSString -> IO JSVal

foreign import javascript unsafe "($1).getElementsByClassName($2)"
  jsGetElementsByClassName :: HTMLElement -> JSString -> IO HTMLCollection

checkNotNull :: JSVal -> Maybe JSVal
checkNotNull jsValue =
  if jsIsNull jsValue then Nothing else Just jsValue
