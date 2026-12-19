module Javascript.Imports.Internal.HTMLElement
  ( module Javascript.Imports.Internal.HTMLElement,
  )
where

import Javascript.Imports.Internal.EventListener
import Javascript.Imports.Internal.Object
import GHC.Wasm
import Prelude

newtype HTMLElement = HTMLElement {_unwrapElement :: JSVal}

foreign import javascript unsafe "$1 instanceof HTMLElement"
  isElement :: JSVal -> IO Bool

mkHTMLElement :: JSVal -> IO (Maybe HTMLElement)
mkHTMLElement element = do
  isElement element >>= \case
    True -> pure $ Just $ HTMLElement element
    False -> pure Nothing

foreign import javascript unsafe "($1).addEventListener(($2), ($3))"
  jsHTMLElementAddEventListener :: HTMLElement -> JSString -> EventListener -> IO ()

foreign import javascript unsafe "($1).getElementById($2)"
  jsGetElementByIdJSVal :: HTMLElement -> JSString -> IO JSVal

foreign import javascript unsafe "document"
  jsDocument :: HTMLElement

-- Returns a String or null
foreign import javascript unsafe "($1).getAttribute($2)"
  jsGetHTMLElementAttribute :: HTMLElement -> JSString -> JSVal

foreign import javascript unsafe "($1).setAttribute($2, $3)"
  jsSetHTMLElementAttribute :: HTMLElement -> JSString -> JSVal -> IO ()

-- TODO: This should go into HTMLInputElement
foreign import javascript unsafe "($1).checked"
  jsChecked :: HTMLElement -> JSVal

-- TODO: We should make Object the value wrapped by HTMLElement - "inheritance is composition"
foreign import javascript unsafe "$1"
  jsHTMLElementToObject :: HTMLElement -> Object

foreign import javascript unsafe "($1).innerHTML = $2"
  jsHTMLElementInnerHTML :: HTMLElement -> JSString -> IO ()
