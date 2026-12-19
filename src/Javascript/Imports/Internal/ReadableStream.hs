module Javascript.Imports.Internal.ReadableStream
  ( module Javascript.Imports.Internal.ReadableStream,
  )
where

import Javascript.Imports.Internal.StreamReader
import GHC.Wasm
import Prelude

newtype ReadableStream = ReadableStream
  { unwrapReadableStream :: JSVal
  }

foreign import javascript unsafe "new ReadableStream({ start: $1, pull: $2, cancel: $3 })"
  jsCreateStream :: JSVal -> JSVal -> JSVal -> IO ReadableStream

foreign import javascript unsafe "$1.getReader()"
  jsReadableStreamReader :: ReadableStream -> IO StreamReader
