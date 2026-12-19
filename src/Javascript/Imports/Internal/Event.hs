module Javascript.Imports.Internal.Event
  ( module Javascript.Imports.Internal.Event,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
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

foreign import javascript unsafe "$1.preventDefault()"
  jsEventPreventDefault :: Event -> IO ()
