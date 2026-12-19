module Javascript.Imports.Internal.EventListener
  ( module Javascript.Imports.Internal.EventListener,
  )
where

import Javascript.Imports.Internal.Event
import GHC.Wasm
import Prelude

newtype EventListener = EventListener JSVal

{- CR: Two architectural concerns here:
   1. Because `safe` JSFFI wrappers execute asynchronously (returning a Promise),
      calling `jsEventPreventDefault` inside an `EventListener` runs after the
      browser's synchronous event dispatch has already completed, making
      `preventDefault()` silently ineffective. Consider providing a synchronous
      (`unsafe`) listener wrapper for handlers that need `preventDefault()`.
   2. JSFFI `"wrapper"` callbacks are not garbage-collected automatically; expose
      `removeEventListener` and `freeEventListener` (via `freeJSVal`) or a
      scoped `withEventListener` bracket to prevent leaks. -}
-- async because of 'safe'
foreign import javascript safe "wrapper"
  mkEventListener :: (Event -> IO ()) -> IO EventListener
