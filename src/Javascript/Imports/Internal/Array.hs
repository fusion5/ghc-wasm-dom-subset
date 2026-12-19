module Javascript.Imports.Internal.Array
  ( module Javascript.Imports.Internal.Array,
  )
where

import GHC.Wasm
import Prelude

newtype Array = Array {unwrapArray :: JSVal}

foreign import javascript unsafe "Array.from($1)"
  jsToArray :: JSVal -> IO Array
