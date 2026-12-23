module Javascript.Imports.Internal.StreamReaderResult
  ( JSStreamReaderResult (..),
    jsStreamReaderResultDone,
    jsStreamReaderResultValue,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsWithGetProperty)
import Javascript.Imports.Internal.Object (JSObject (..), jsGetField)
import Javascript.Imports.Internal.Primitives (JSMarshal (..))
import Prelude

newtype JSStreamReaderResult = JSStreamReaderResult {jsStreamReaderResultToObject :: JSObject}

jsStreamReaderResultDone :: JSStreamReaderResult -> IO Bool
jsStreamReaderResultDone (JSStreamReaderResult (JSObject result)) =
  jsWithGetProperty result "done" jsFromJSValUnchecked

jsStreamReaderResultValue :: JSStreamReaderResult -> IO JSVal
jsStreamReaderResultValue result =
  jsGetField (jsStreamReaderResultToObject result) "value"
