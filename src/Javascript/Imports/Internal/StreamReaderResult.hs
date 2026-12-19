module Javascript.Imports.Internal.StreamReaderResult
  ( module Javascript.Imports.Internal.StreamReaderResult,
  )
where

import GHC.Wasm
import Prelude

newtype StreamReaderResult = StreamReaderResult JSVal

foreign import javascript unsafe "$1.done"
  jsStreamReaderResultDone :: StreamReaderResult -> IO Bool

foreign import javascript unsafe "$1.value"
  jsStreamReaderResultValue :: StreamReaderResult -> IO JSVal
