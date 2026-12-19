module Javascript.Imports.Internal.HTMLElement
  ( module Javascript.Imports.Internal.HTMLElement,
  )
where

import Javascript.Imports.Internal.EventListener
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object
import GHC.Wasm
import Prelude

{- CR: Consider modeling the DOM inheritance hierarchy with a `ToJSVal` /
   `Coercible`-based class (e.g. `IsEventTarget`, `IsNode`, `IsObject`) instead
   of ad-hoc coercions like `jsHTMLElementToObject` and inconsistent `unwrap*`
   field names across `Internal` modules. -}
newtype HTMLElement = HTMLElement {_unwrapElement :: JSVal}

instance ToJSVal HTMLElement where
  toJSVal (HTMLElement value) = pure value

instance FromJSVal HTMLElement where
  fromJSVal = mkHTMLElement

foreign import javascript unsafe "$1 instanceof HTMLElement"
  isElement :: JSVal -> IO Bool

mkHTMLElement :: JSVal -> IO (Maybe HTMLElement)
mkHTMLElement element = do
  isElement element >>= \case
    True -> pure $ Just $ HTMLElement element
    False -> pure Nothing

foreign import javascript unsafe "($1).addEventListener(($2), ($3))"
  jsHTMLElementAddEventListenerRaw :: HTMLElement -> JSString -> JSVal -> IO ()

foreign import javascript unsafe "($1).removeEventListener(($2), ($3))"
  jsHTMLElementRemoveEventListenerRaw :: HTMLElement -> JSString -> JSVal -> IO ()

jsHTMLElementAddEventListener :: HTMLElement -> JSString -> EventListener -> IO ()
jsHTMLElementAddEventListener element eventName listener =
  jsHTMLElementAddEventListenerRaw element eventName (eventListenerCallback listener)

jsHTMLElementRemoveEventListener :: HTMLElement -> JSString -> EventListener -> IO ()
jsHTMLElementRemoveEventListener element eventName listener =
  jsHTMLElementRemoveEventListenerRaw element eventName (eventListenerCallback listener)

-- Returns a String or null
foreign import javascript unsafe "($1).getAttribute($2)"
  jsGetHTMLElementAttribute :: HTMLElement -> JSString -> IO JSVal

foreign import javascript unsafe "($1).setAttribute($2, $3)"
  jsSetHTMLElementAttribute :: HTMLElement -> JSString -> JSVal -> IO ()

-- TODO: This should go into HTMLInputElement
foreign import javascript unsafe "($1).checked"
  jsChecked :: HTMLElement -> IO JSVal

-- TODO: We should make Object the value wrapped by HTMLElement - "inheritance is composition"
foreign import javascript unsafe "$1"
  jsHTMLElementToObject :: HTMLElement -> Object

foreign import javascript unsafe "($1).innerHTML = $2"
  jsHTMLElementInnerHTML :: HTMLElement -> JSString -> IO ()
