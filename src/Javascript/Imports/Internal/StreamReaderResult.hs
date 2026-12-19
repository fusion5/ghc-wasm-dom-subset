module Javascript.Imports.Internal.StreamReaderResult
  ( module Javascript.Imports.Internal.StreamReaderResult,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.JSVal (ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Prelude

newtype StreamReaderResult = StreamReaderResult {streamReaderResultToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1.done"
  jsStreamReaderResultDone :: StreamReaderResult -> IO Bool

foreign import javascript unsafe "$1.value"
  jsStreamReaderResultValue :: StreamReaderResult -> IO JSVal
