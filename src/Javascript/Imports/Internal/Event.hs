module Javascript.Imports.Internal.Event
  ( module Javascript.Imports.Internal.Event,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Prelude

newtype Event = Event JSVal

foreign import javascript unsafe "$1 instanceof Event"
  jsIsEvent :: JSVal -> Bool

instance ToJSVal Event where
  toJSVal (Event value) = pure value

instance FromJSVal Event where
  fromJSVal value =
    pure $
      if jsIsEvent value
        then Just (Event value)
        else Nothing

foreign import javascript unsafe "$1.preventDefault()"
  jsEventPreventDefault :: Event -> IO ()
