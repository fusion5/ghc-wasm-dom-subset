module Javascript.Imports.Internal.StreamReader
  ( module Javascript.Imports.Internal.StreamReader,
  )
where

import Javascript.Imports.Internal.StreamReaderResult
import GHC.Wasm
import Prelude

newtype StreamReader = StreamReader {unwrapStreamReader :: JSVal}

-- https://developer.mozilla.org/en-US/docs/Web/API/ReadableStreamDefaultReader
-- Because we use this with fetch(), cast the result to Uint8Array,
-- although that's not the case in general.
foreign import javascript safe "await $1.read()"
  jsReaderRead :: StreamReader -> IO StreamReaderResult
