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
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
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

jsGetElementsByClassName :: HTMLElement -> JSString -> IO HTMLCollection
jsGetElementsByClassName (HTMLElement (Object element)) className =
  HTMLCollection . Object <$> FFI.callFunction element "getElementsByClassName" [unwrapJSString className]

jsHTMLElementAddEventListener :: HTMLElement -> JSString -> EventListener -> IO ()
jsHTMLElementAddEventListener (HTMLElement (Object element)) eventName listener =
  DSL.freeJSVal =<< FFI.callFunction element "addEventListener" (unwrapJSString eventName, eventListenerCallback listener)

jsHTMLElementRemoveEventListener :: HTMLElement -> JSString -> EventListener -> IO ()
jsHTMLElementRemoveEventListener (HTMLElement (Object element)) eventName listener =
  DSL.freeJSVal =<< FFI.callFunction element "removeEventListener" (unwrapJSString eventName, eventListenerCallback listener)

-- Returns a String or null
jsGetHTMLElementAttribute :: HTMLElement -> JSString -> IO JSVal
jsGetHTMLElementAttribute (HTMLElement (Object element)) attributeName =
  FFI.callFunction element "getAttribute" [unwrapJSString attributeName]

jsSetHTMLElementAttribute :: HTMLElement -> JSString -> JSString -> IO ()
jsSetHTMLElementAttribute (HTMLElement (Object element)) attributeName value =
  DSL.freeJSVal =<< FFI.callFunction element "setAttribute" (unwrapJSString attributeName, unwrapJSString value)

jsRemoveHTMLElementAttribute :: HTMLElement -> JSString -> IO ()
jsRemoveHTMLElementAttribute (HTMLElement (Object element)) attributeName =
  DSL.freeJSVal =<< FFI.callFunction element "removeAttribute" [unwrapJSString attributeName]

jsGetHTMLElementInnerHTML :: HTMLElement -> IO Text
jsGetHTMLElementInnerHTML element =
  fromMaybe "" <$> getObjectField (htmlElementToObject element) "innerHTML"

jsSetHTMLElementInnerHTML :: HTMLElement -> Text -> IO ()
jsSetHTMLElementInnerHTML element html =
  setObjectField (htmlElementToObject element) "innerHTML" html
