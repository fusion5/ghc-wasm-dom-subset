module Javascript.Imports.Internal.StreamReaderResult
  ( module Javascript.Imports.Internal.StreamReaderResult,
  )
where

import Javascript.Imports.Internal.Uint8Array
import GHC.Wasm
import Prelude

newtype StreamReaderResult = StreamReaderResult JSVal

{- CR: `$1.done` and `$1.value` are synchronous property reads; marking them
   `safe` incurs unnecessary Promise/async overhead on every stream chunk.
   Change both to `unsafe`, and consider validating `$1.value` with
   `checkIfUint8Array` (or returning `JSVal` and decoding at the call site). -}
foreign import javascript safe "$1.done"
  jsStreamReaderResultDone :: StreamReaderResult -> IO Bool

-- This is not a JSUint8Array in general, but it is in the case
-- of fetch(). This is not perfect but it works.
foreign import javascript safe "$1.value"
  jsStreamReaderResultValue :: StreamReaderResult -> IO JSUint8Array
