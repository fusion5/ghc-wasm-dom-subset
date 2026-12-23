module Javascript.Imports.Internal.Event
  ( JSEvent (..),
    jsEventPreventDefault,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.Object (JSObject (..))
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.FFI qualified as FFI
import Prelude

newtype JSEvent = JSEvent {jsEventToObject :: JSObject}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof Event"
  jsIsEvent :: JSVal -> Bool

instance FromJSVal JSEvent where
  fromJSVal value =
    pure $
      if jsIsEvent value
        then Just $ JSEvent $ JSObject value
        else Nothing

jsEventPreventDefault :: JSEvent -> IO ()
jsEventPreventDefault (JSEvent (JSObject event)) = FFI.eventPreventDefault event
