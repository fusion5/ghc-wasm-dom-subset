module Javascript.Imports.Internal.StreamReaderResult
  ( module Javascript.Imports.Internal.StreamReaderResult,
  )
where

import Javascript.Imports.Internal.Uint8Array
import GHC.Wasm
import Prelude

newtype StreamReaderResult = StreamReaderResult JSVal

foreign import javascript safe "$1.done"
  jsStreamReaderResultDone :: StreamReaderResult -> IO Bool

-- This is not a JSUint8Array in general, but it is in the case
-- of fetch(). This is not perfect but it works.
foreign import javascript safe "$1.value"
  jsStreamReaderResultValue :: StreamReaderResult -> IO JSUint8Array
