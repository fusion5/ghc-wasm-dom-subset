{-# LANGUAGE InterruptibleFFI #-}

module Javascript.Imports.Internal
  ( jsConsoleLog,
    jsLog,
    jsAwait,
    module Exports,
  )
where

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

foreign import javascript unsafe "console.log($1)"
  jsConsoleLog :: JSVal -> IO ()

foreign import javascript unsafe "{ console.log(JSON.stringify($1, null, 2)); }"
  jsLog :: JSVal -> IO ()

foreign import javascript interruptible "return await $1;"
  jsAwait :: JSVal -> IO JSVal
