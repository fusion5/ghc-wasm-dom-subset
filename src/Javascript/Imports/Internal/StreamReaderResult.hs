module Javascript.Imports.Internal.StreamReaderResult
  ( JSStreamReaderResult (..),
    jsStreamReaderResultDone,
    jsStreamReaderResultValue,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsWithGetProperty)
import Javascript.Imports.Internal.Object (JSObject (..), jsGetField)
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Prelude

newtype JSStreamReaderResult = JSStreamReaderResult {jsStreamReaderResultToObject :: JSObject}
  deriving (ToJSVal)

jsStreamReaderResultDone :: JSStreamReaderResult -> IO Bool
jsStreamReaderResultDone (JSStreamReaderResult (JSObject result)) =
  jsWithGetProperty result "done" fromJSValUnchecked

jsStreamReaderResultValue :: JSStreamReaderResult -> IO JSVal
jsStreamReaderResultValue result =
  jsGetField (jsStreamReaderResultToObject result) "value"
