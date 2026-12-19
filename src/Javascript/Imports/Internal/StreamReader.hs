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

{- CR: Outdated comment — this module no longer casts the result to `Uint8Array`;
`StreamReaderResult` returns `JSVal` and `ReadableStream` checks it via `fromJSVal`. -}
-- https://developer.mozilla.org/en-US/docs/Web/API/ReadableStreamDefaultReader
-- Because we use this with fetch(), cast the result to Uint8Array,
-- although that's not the case in general.
foreign import javascript safe "await $1.read()"
  jsReaderRead :: StreamReader -> IO StreamReaderResult

foreign import javascript unsafe "$1.releaseLock()"
  jsReaderReleaseLock :: StreamReader -> IO ()

{- CR: `jsReaderCancelRaw` and `jsReaderCancel` are unused anywhere in the project
(hidden from `-Wunused-top-binds` by the module self-export). -}
foreign import javascript safe "await $1.cancel()"
  jsReaderCancelRaw :: StreamReader -> IO ()

-- GHC WASM `safe` JSFFI imports return a lazy Promise thunk; pattern-matching
-- on `()` forces the thunk so the JS Promise is actually awaited before returning.
jsReaderCancel :: StreamReader -> IO ()
jsReaderCancel reader = do
  () <- jsReaderCancelRaw reader
  pure ()
