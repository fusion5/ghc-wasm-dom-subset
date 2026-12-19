{-# LANGUAGE InterruptibleFFI #-}
{- CR: `MultilineStrings` is already in `default-extensions` in the `.cabal` file
and is unused in this module. -}
{-# LANGUAGE MultilineStrings #-}

module Javascript.Imports.Internal
  ( module Javascript.Imports.Internal,
    module Exports,
  )
where

import Data.Word (Word64)
import GHC.Wasm
import Javascript.Imports.Internal.Array as Exports
import Javascript.Imports.Internal.Crypto as Exports
import Javascript.Imports.Internal.Document as Exports
import Javascript.Imports.Internal.Event as Exports
import Javascript.Imports.Internal.EventListener as Exports
import Javascript.Imports.Internal.File as Exports
import Javascript.Imports.Internal.HTMLCollection as Exports
import Javascript.Imports.Internal.HTMLElement as Exports
import Javascript.Imports.Internal.HTMLFormElement as Exports
import Javascript.Imports.Internal.HTMLInputElement as Exports
import Javascript.Imports.Internal.JSON as Exports
import Javascript.Imports.Internal.JSVal as Exports
import Javascript.Imports.Internal.Object as Exports
import Javascript.Imports.Internal.Primitives as Exports
import Javascript.Imports.Internal.ReadableStream as Exports
import Javascript.Imports.Internal.Storage as Exports
import Javascript.Imports.Internal.StreamReader as Exports
import Javascript.Imports.Internal.StreamReaderResult as Exports
import Javascript.Imports.Internal.Uint8Array as Exports
import Prelude

-- More inspiration could be taken from
-- https://github.com/dmjio/miso/blob/master/ffi/wasm/Miso/DSL/FFI.hs
-- https://github.com/konn/ghc-wasm-earthly/blob/main/web-sys-hs/src/GHC/Wasm/Web/ReadableStream.hs
-- https://github.com/konn/ghc-wasm-earthly/tree/main/web-sys-hs
-- https://github.com/konn/ghc-wasm-earthly/tree/main/ghc-wasm-jsobjects

foreign import javascript unsafe "return null;"
  jsNull :: JSVal

{- CR: `jsIsNull`, `jsWait`, and `jsWord64ToVal` are unused anywhere in the project
and aren't exported from `Javascript.Imports`. Because this module re-exports
everything via `module Javascript.Imports.Internal`, GHC's `-Wunused-top-binds`
doesn't catch them. -}
foreign import javascript unsafe "$1 === null"
  jsIsNull :: JSVal -> Bool

foreign import javascript unsafe "{ console.log(JSON.stringify($1, null, 2)); }"
  jsLog :: JSVal -> IO ()

foreign import javascript safe "new Promise(resolve => setTimeout(resolve, 1000))"
  jsWait :: IO ()

foreign import javascript interruptible "return await $1;"
  jsAwait :: JSVal -> IO JSVal

foreign import javascript unsafe "$1"
  jsWord64ToVal :: Word64 -> IO JSVal

{- CR: `jsJSONParse` and `jsGetElementsByClassName` feel out of place here;
they belong in `Javascript.Imports.Internal.JSON` and `Javascript.Imports.Internal.HTMLElement`
respectively. -}
foreign import javascript unsafe "JSON.parse($1)"
  jsJSONParse :: JSString -> IO JSVal

foreign import javascript unsafe "($1).getElementsByClassName($2)"
  jsGetElementsByClassName :: HTMLElement -> JSString -> IO HTMLCollection
