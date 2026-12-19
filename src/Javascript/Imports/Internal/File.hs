module Javascript.Imports.Internal.File
  ( module Javascript.Imports.Internal.File,
  )
where

import Javascript.Imports.Internal.ReadableStream
import GHC.Wasm
import Prelude

newtype File = File {unwrapFile :: JSVal}

foreign import javascript unsafe "$1.stream()"
  jsFileStream :: File -> IO ReadableStream
