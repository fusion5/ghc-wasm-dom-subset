module Javascript.Imports.Internal.StreamReader
  ( StreamReader (..),
    jsReaderRead,
    jsReaderReleaseLock,
  )
where

import Javascript.Imports.Internal.JSVal (ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.StreamReaderResult
import Prelude

newtype StreamReader = StreamReader {streamReaderToObject :: Object}
  deriving (ToJSVal)

-- https://developer.mozilla.org/en-US/docs/Web/API/ReadableStreamDefaultReader
foreign import javascript safe "await $1.read()"
  jsReaderRead :: StreamReader -> IO StreamReaderResult

foreign import javascript unsafe "$1.releaseLock()"
  jsReaderReleaseLock :: StreamReader -> IO ()
