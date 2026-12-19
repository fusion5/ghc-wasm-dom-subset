module Javascript.Imports.Internal.EventListener
  ( module Javascript.Imports.Internal.EventListener,
  )
where

import Javascript.Imports.Internal.Event
import GHC.Wasm
import Prelude

newtype EventListener = EventListener JSVal

-- async because of 'safe'
foreign import javascript safe "wrapper"
  mkEventListener :: (Event -> IO ()) -> IO EventListener
