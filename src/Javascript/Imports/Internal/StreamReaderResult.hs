module Javascript.Imports.Internal.StreamReaderResult
  ( StreamReaderResult (..),
    jsStreamReaderResultDone,
    jsStreamReaderResultValue,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.JSVal (ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..), jsGetField)
import Prelude

newtype StreamReaderResult = StreamReaderResult {streamReaderResultToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1.done"
  jsStreamReaderResultDone :: StreamReaderResult -> IO Bool

jsStreamReaderResultValue :: StreamReaderResult -> IO JSVal
jsStreamReaderResultValue result =
  jsGetField (streamReaderResultToObject result) "value"
