module Javascript.Imports.Internal.Event
  ( Event (..),
    jsEventPreventDefault,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Miso.FFI qualified as FFI
import Prelude

newtype Event = Event {eventToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof Event"
  jsIsEvent :: JSVal -> Bool

instance FromJSVal Event where
  fromJSVal value =
    pure $
      if jsIsEvent value
        then Just $ Event $ Object value
        else Nothing

jsEventPreventDefault :: Event -> IO ()
jsEventPreventDefault (Event (Object event)) = FFI.eventPreventDefault event
