module Javascript.Imports.Internal.HTMLElement
  ( module Javascript.Imports.Internal.HTMLElement,
  )
where

import Javascript.Imports.Internal.EventListener
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object
import GHC.Wasm
import Prelude

{- CR: Field accessor `jsHTMLElementToObject` uses a `js` prefix, unlike every
other wrapper type's `<type>ToObject` (`documentToObject`, `eventToObject`, etc.). -}
newtype HTMLElement = HTMLElement {jsHTMLElementToObject :: Object}
  deriving (ToJSVal)

instance FromJSVal HTMLElement where
  fromJSVal = mkHTMLElement

{- CR: Unlike every other wrapper module (which defines a pure `jsIs<Type> :: JSVal -> Bool`
and implements `FromJSVal` directly), this uses `IO Bool`, a different naming convention
(`isElement`), and a redundant `mkHTMLElement` alias. -}
foreign import javascript unsafe "$1 instanceof HTMLElement"
  isElement :: JSVal -> IO Bool

mkHTMLElement :: JSVal -> IO (Maybe HTMLElement)
mkHTMLElement element = do
  isHtmlElement <- isElement element
  pure $
    if isHtmlElement
      then Just $ HTMLElement $ Object element
      else Nothing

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

{- CR: DOM `Element.setAttribute` always takes a string value; typing the third
argument as `JSString` instead of `JSVal` is safer and avoids `unwrapJSString` at call sites. -}
foreign import javascript unsafe "($1).setAttribute($2, $3)"
  jsSetHTMLElementAttribute :: HTMLElement -> JSString -> JSVal -> IO ()

{- CR: Name reads like a getter rather than a setter (e.g. `jsSetHTMLElementInnerHTML`),
and there is no corresponding getter (`jsGetHTMLElementInnerHTML`). -}
jsHTMLElementInnerHTML :: HTMLElement -> JSString -> IO ()
jsHTMLElementInnerHTML element html =
  jsSetField (jsHTMLElementToObject element) "innerHTML" (unwrapJSString html)
