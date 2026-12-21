module Javascript.Imports.Internal.StreamReaderResult
  ( StreamReaderResult (..),
    jsStreamReaderResultDone,
    jsStreamReaderResultValue,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.JSVal (ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..), jsGetField)
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Prelude

newtype StreamReaderResult = StreamReaderResult {streamReaderResultToObject :: Object}
  deriving (ToJSVal)

jsStreamReaderResultDone :: StreamReaderResult -> IO Bool
jsStreamReaderResultDone (StreamReaderResult (Object result)) = do
  doneVal <- FFI.getProperty result "done"
  done <- DSL.fromJSValUnchecked doneVal
  DSL.freeJSVal doneVal
  pure done

jsStreamReaderResultValue :: StreamReaderResult -> IO JSVal
jsStreamReaderResultValue result =
  jsGetField (streamReaderResultToObject result) "value"
