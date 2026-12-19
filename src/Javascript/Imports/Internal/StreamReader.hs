module Javascript.Imports.Internal.StreamReader
  ( module Javascript.Imports.Internal.StreamReader,
  )
where

import Javascript.Imports.Internal.JSVal (ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.StreamReaderResult
import Prelude

newtype StreamReader = StreamReader {streamReaderToObject :: Object}
  deriving (ToJSVal)

-- https://developer.mozilla.org/en-US/docs/Web/API/ReadableStreamDefaultReader
-- Because we use this with fetch(), cast the result to Uint8Array,
-- although that's not the case in general.
foreign import javascript safe "await $1.read()"
  jsReaderRead :: StreamReader -> IO StreamReaderResult

foreign import javascript unsafe "$1.releaseLock()"
  jsReaderReleaseLock :: StreamReader -> IO ()

foreign import javascript safe "await $1.cancel()"
  jsReaderCancelRaw :: StreamReader -> IO ()

-- GHC WASM `safe` JSFFI imports return a lazy Promise thunk; pattern-matching
-- on `()` forces the thunk so the JS Promise is actually awaited before returning.
jsReaderCancel :: StreamReader -> IO ()
jsReaderCancel reader = do
  () <- jsReaderCancelRaw reader
  pure ()
