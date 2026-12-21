module Javascript.Imports.Internal.StreamReaderResult
  ( StreamReaderResult (..),
    jsStreamReaderResultDone,
    jsStreamReaderResultValue,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.DSL (withGetProperty)
import Javascript.Imports.Internal.Object (Object (..), jsGetField)
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Prelude

newtype StreamReaderResult = StreamReaderResult {streamReaderResultToObject :: Object}
  deriving (ToJSVal)

jsStreamReaderResultDone :: StreamReaderResult -> IO Bool
jsStreamReaderResultDone (StreamReaderResult (Object result)) =
  withGetProperty result "done" fromJSValUnchecked

jsStreamReaderResultValue :: StreamReaderResult -> IO JSVal
jsStreamReaderResultValue result =
  jsGetField (streamReaderResultToObject result) "value"
