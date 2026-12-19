{-# LANGUAGE InterruptibleFFI #-}
{-# LANGUAGE MultilineStrings #-}

module Javascript.Imports.Internal
  ( module Javascript.Imports.Internal,
    module Exports,
  )
where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64, Word8)
import Foreign.Ptr (Ptr)
import Foreign.StablePtr
import Javascript.Imports.Internal.Array as Exports
import Javascript.Imports.Internal.Event as Exports
import Javascript.Imports.Internal.EventListener as Exports
import Javascript.Imports.Internal.File as Exports
import Javascript.Imports.Internal.HTMLCollection as Exports
import Javascript.Imports.Internal.HTMLElement as Exports
import Javascript.Imports.Internal.HTMLFormElement as Exports
import Javascript.Imports.Internal.JSON as Exports
import Javascript.Imports.Internal.JSVal as Exports
import Javascript.Imports.Internal.Object as Exports
import Javascript.Imports.Internal.ReadableStream as Exports
import Javascript.Imports.Internal.StreamReader as Exports
import Javascript.Imports.Internal.StreamReaderResult as Exports
import Javascript.Imports.Internal.Uint8Array as Exports
import GHC.Wasm
import Prelude

-- More inspiration could be taken from
-- https://github.com/dmjio/miso/blob/master/ffi/wasm/Miso/DSL/FFI.hs
-- https://github.com/konn/ghc-wasm-earthly/blob/main/web-sys-hs/src/GHC/Wasm/Web/ReadableStream.hs
-- https://github.com/konn/ghc-wasm-earthly/tree/main/web-sys-hs
-- https://github.com/konn/ghc-wasm-earthly/tree/main/ghc-wasm-jsobjects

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

foreign import javascript unsafe "{ console.log(JSON.stringify($1, null, 2)); }"
  jsLog :: JSVal -> IO ()

foreign import javascript safe "new Promise(resolve => setTimeout(resolve, 1000))"
  jsWait :: IO ()

{- CR: `crypto.getRandomValues` throws `QuotaExceededError` if `size > 65536`.
   Chunk requests in `getRandomBytes` into slices of at most 65536 bytes. -}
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

foreign import javascript unsafe "Boolean($1)"
  jsFromBool :: Bool -> IO JSVal

foreign import javascript unsafe "$1"
  jsFromInt :: Int -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'number' && Number.isInteger($1) && $1 >= -2147483648 && $1 <= 2147483647"
  jsIsInt32 :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsToInt :: JSVal -> IO Int

foreign import javascript unsafe "$1"
  jsFromInt64 :: Int64 -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'bigint' && $1 >= -9223372036854775808n && $1 <= 9223372036854775807n"
  jsIsInt64 :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsToInt64 :: JSVal -> IO Int64

foreign import javascript unsafe "$1"
  jsFromDouble :: Double -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'number'"
  jsIsNumber :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsToDouble :: JSVal -> IO Double

instance ToJSVal JSVal where
  toJSVal = pure

instance FromJSVal JSVal where
  fromJSVal = pure . Just

instance ToJSVal JSString where
  toJSVal = pure . unwrapJSString

instance FromJSVal JSString where
  fromJSVal value =
    pure $
      if jsIsString value
        then Just (JSString value)
        else Nothing

instance ToJSVal Text where
  toJSVal text = pure $ unwrapJSString $ toJSString $ T.unpack text

instance FromJSVal Text where
  fromJSVal value =
    pure $
      if jsIsString value
        then Just $ T.pack $ fromJSString $ JSString value
        else Nothing

instance ToJSVal Bool where
  toJSVal = jsFromBool

instance FromJSVal Bool where
  fromJSVal value =
    if jsIsBoolean value
      then Just <$> jsValToBool value
      else pure Nothing

instance ToJSVal Int where
  toJSVal = jsFromInt

instance FromJSVal Int where
  fromJSVal value =
    if jsIsInt32 value
      then Just <$> jsToInt value
      else pure Nothing

instance ToJSVal Int64 where
  toJSVal = jsFromInt64

instance FromJSVal Int64 where
  fromJSVal value =
    if jsIsInt64 value
      then Just <$> jsToInt64 value
      else pure Nothing

instance ToJSVal Double where
  toJSVal = jsFromDouble

instance FromJSVal Double where
  fromJSVal value =
    if jsIsNumber value
      then Just <$> jsToDouble value
      else pure Nothing
