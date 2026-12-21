module Javascript.Imports.Internal.StreamReader
  ( StreamReader (..),
    jsReaderRead,
    jsReaderReleaseLock,
  )
where

import Control.Exception (finally)
import Javascript.Imports.Internal.JSVal (ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.StreamReaderResult
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Prelude

newtype StreamReader = StreamReader {streamReaderToObject :: Object}
  deriving (ToJSVal)

-- https://developer.mozilla.org/en-US/docs/Web/API/ReadableStreamDefaultReader
jsReaderRead :: StreamReader -> IO StreamReaderResult
jsReaderRead (StreamReader (Object reader)) = do
  promise <- FFI.callFunction reader "read" ()
  result <- DSL.await promise `finally` DSL.freeJSVal promise
  pure $ StreamReaderResult $ Object result

jsReaderReleaseLock :: StreamReader -> IO ()
jsReaderReleaseLock (StreamReader (Object reader)) =
  DSL.freeJSVal =<< FFI.callFunction reader "releaseLock" ()
