module Javascript.Imports.Internal.Event
  ( module Javascript.Imports.Internal.Event,
  )
where

import GHC.Wasm
import Prelude

newtype Event = Event JSVal

foreign import javascript unsafe "$1.preventDefault()"
  jsEventPreventDefault :: Event -> IO ()
