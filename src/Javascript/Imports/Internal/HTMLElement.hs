module Javascript.Imports.Internal.HTMLElement
  ( HTMLElement (..),
    jsGetElementsByClassName,
    jsHTMLElementAddEventListener,
    jsHTMLElementRemoveEventListener,
    jsGetHTMLElementAttribute,
    jsSetHTMLElementAttribute,
    jsRemoveHTMLElementAttribute,
    jsGetHTMLElementInnerHTML,
    jsSetHTMLElementInnerHTML,
  )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import GHC.Wasm
import Javascript.Imports.Internal.EventListener
import Javascript.Imports.Internal.HTMLCollection (HTMLCollection (..))
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object
import Javascript.Imports.Internal.Primitives ()
import Prelude

newtype HTMLElement = HTMLElement {htmlElementToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof HTMLElement"
  jsIsHTMLElement :: JSVal -> Bool

instance FromJSVal HTMLElement where
  fromJSVal value =
    pure $
      if jsIsHTMLElement value
        then Just $ HTMLElement $ Object value
        else Nothing

foreign import javascript unsafe "($1).getElementsByClassName($2)"
  jsGetElementsByClassName :: HTMLElement -> JSString -> IO HTMLCollection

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
  jsSetHTMLElementAttribute :: HTMLElement -> JSString -> JSString -> IO ()

foreign import javascript unsafe "($1).removeAttribute($2)"
  jsRemoveHTMLElementAttribute :: HTMLElement -> JSString -> IO ()

jsGetHTMLElementInnerHTML :: HTMLElement -> IO Text
jsGetHTMLElementInnerHTML element =
  fromMaybe "" <$> getObjectField (htmlElementToObject element) "innerHTML"

jsSetHTMLElementInnerHTML :: HTMLElement -> Text -> IO ()
jsSetHTMLElementInnerHTML element html =
  setObjectField (htmlElementToObject element) "innerHTML" html
