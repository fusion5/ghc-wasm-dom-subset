module Javascript.Imports.Internal.Event
  ( JSEvent (..),
    jsEventPreventDefault,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.Primitives (JSMarshal (..), jsCloneJSVal)
import Prelude

newtype JSEvent = JSEvent {jsEventToObject :: JSObject}

foreign import javascript unsafe "$1 instanceof Event"
  jsIsEvent :: JSVal -> Bool

instance JSMarshal JSEvent where
  jsToJSVal (JSEvent obj) = jsToJSVal obj
  jsFromJSVal value
    | jsIsEvent value = Just . JSEvent . JSObject <$> jsCloneJSVal value
    | otherwise = pure Nothing

foreign import javascript unsafe "$1.preventDefault()"
  jsPreventDefaultFFI :: JSVal -> IO ()

jsEventPreventDefault :: JSEvent -> IO ()
jsEventPreventDefault (JSEvent (JSObject event)) = jsPreventDefaultFFI event
