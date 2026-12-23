module Javascript.Imports.Internal.StreamReader
  ( JSStreamReader (..),
    jsReaderRead,
    jsReaderReleaseLock,
  )
where

import Javascript.Imports.Internal.DSL (jsAwaitStrict, jsCallFunction_, jsWithCallFunction)
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.StreamReaderResult
import Miso.DSL (ToJSVal (..))
import Prelude

newtype JSStreamReader = JSStreamReader {jsStreamReaderToObject :: JSObject}
  deriving (ToJSVal)

-- https://developer.mozilla.org/en-US/docs/Web/API/ReadableStreamDefaultReader
jsReaderRead :: JSStreamReader -> IO JSStreamReaderResult
jsReaderRead (JSStreamReader (JSObject reader)) =
  jsWithCallFunction reader "read" () $ \promise ->
    JSStreamReaderResult . JSObject <$> jsAwaitStrict promise

jsReaderReleaseLock :: JSStreamReader -> IO ()
jsReaderReleaseLock (JSStreamReader (JSObject reader)) =
  jsCallFunction_ reader "releaseLock" ()
