module Javascript.Imports.Internal.HTMLElement
  ( JSHTMLElement (..),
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
import Javascript.Imports.Internal.DSL (jsCallFunction, jsCallFunction_)
import Javascript.Imports.Internal.EventListener
import Javascript.Imports.Internal.HTMLCollection (JSHTMLCollection (..))
import Javascript.Imports.Internal.Object
import Javascript.Imports.Internal.Primitives (JSMarshal (..), jsCloneJSVal)
import Prelude

newtype JSHTMLElement = JSHTMLElement {jsHTMLElementToObject :: JSObject}

foreign import javascript unsafe "$1 instanceof HTMLElement"
  jsIsHTMLElement :: JSVal -> Bool

instance JSMarshal JSHTMLElement where
  jsToJSVal (JSHTMLElement obj) = jsToJSVal obj
  jsFromJSVal value
    | jsIsHTMLElement value = Just . JSHTMLElement . JSObject <$> jsCloneJSVal value
    | otherwise = pure Nothing

jsGetElementsByClassName :: JSHTMLElement -> JSString -> IO JSHTMLCollection
jsGetElementsByClassName (JSHTMLElement (JSObject element)) className =
  JSHTMLCollection . JSObject <$> jsCallFunction element "getElementsByClassName" [className]

jsHTMLElementAddEventListener :: JSHTMLElement -> JSString -> JSEventListener -> IO ()
jsHTMLElementAddEventListener (JSHTMLElement (JSObject element)) eventName listener =
  jsCallFunction_ element "addEventListener" (jsUnwrapJSString eventName, jsEventListenerCallback listener)

jsHTMLElementRemoveEventListener :: JSHTMLElement -> JSString -> JSEventListener -> IO ()
jsHTMLElementRemoveEventListener (JSHTMLElement (JSObject element)) eventName listener =
  jsCallFunction_ element "removeEventListener" (jsUnwrapJSString eventName, jsEventListenerCallback listener)

-- Returns a String or null
jsGetHTMLElementAttribute :: JSHTMLElement -> JSString -> IO JSVal
jsGetHTMLElementAttribute (JSHTMLElement (JSObject element)) attributeName =
  jsCallFunction element "getAttribute" [attributeName]

jsSetHTMLElementAttribute :: JSHTMLElement -> JSString -> JSString -> IO ()
jsSetHTMLElementAttribute (JSHTMLElement (JSObject element)) attributeName value =
  jsCallFunction_ element "setAttribute" (jsUnwrapJSString attributeName, jsUnwrapJSString value)

jsRemoveHTMLElementAttribute :: JSHTMLElement -> JSString -> IO ()
jsRemoveHTMLElementAttribute (JSHTMLElement (JSObject element)) attributeName =
  jsCallFunction_ element "removeAttribute" [jsUnwrapJSString attributeName]

jsGetHTMLElementInnerHTML :: JSHTMLElement -> IO Text
jsGetHTMLElementInnerHTML element =
  fromMaybe "" <$> jsGetObjectField (jsHTMLElementToObject element) "innerHTML"

jsSetHTMLElementInnerHTML :: JSHTMLElement -> Text -> IO ()
jsSetHTMLElementInnerHTML element html =
  jsSetObjectField (jsHTMLElementToObject element) "innerHTML" html
