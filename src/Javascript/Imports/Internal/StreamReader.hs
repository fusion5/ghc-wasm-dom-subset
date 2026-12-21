module Javascript.Imports.Internal.StreamReader
  ( StreamReader (..),
    jsReaderRead,
    jsReaderReleaseLock,
  )
where

import Javascript.Imports.Internal.DSL (awaitStrict, callFunction_, withCallFunction)
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.StreamReaderResult
import Miso.DSL (ToJSVal (..))
import Prelude

newtype StreamReader = StreamReader {streamReaderToObject :: Object}
  deriving (ToJSVal)

-- https://developer.mozilla.org/en-US/docs/Web/API/ReadableStreamDefaultReader
jsReaderRead :: StreamReader -> IO StreamReaderResult
jsReaderRead (StreamReader (Object reader)) =
  withCallFunction reader "read" () $ \promise ->
    StreamReaderResult . Object <$> awaitStrict promise

jsReaderReleaseLock :: StreamReader -> IO ()
jsReaderReleaseLock (StreamReader (Object reader)) =
  callFunction_ reader "releaseLock" ()
