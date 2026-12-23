module Javascript.Imports.Internal.HTMLFormElement
  ( JSHTMLFormElement (..),
    jsHTMLFormElementSubmit,
    jsCheckIfHTMLFormElement,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsCallFunction_)
import Javascript.Imports.Internal.HTMLElement
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.Primitives (JSMarshal (..), jsCheckedWrap)
import Prelude

newtype JSHTMLFormElement = JSHTMLFormElement {jsHTMLFormElementToHTMLElement :: JSHTMLElement}

instance JSMarshal JSHTMLFormElement where
  jsToJSVal (JSHTMLFormElement element) = jsToJSVal element
  jsFromJSVal = jsCheckedWrap jsIsHTMLFormElement (JSHTMLFormElement . JSHTMLElement . JSObject)

foreign import javascript unsafe "$1 instanceof HTMLFormElement"
  jsIsHTMLFormElement :: JSVal -> IO Bool

jsHTMLFormElementSubmit :: JSHTMLFormElement -> IO ()
jsHTMLFormElementSubmit (JSHTMLFormElement (JSHTMLElement (JSObject form))) =
  jsCallFunction_ form "submit" ()

jsCheckIfHTMLFormElement :: JSHTMLElement -> IO (Maybe JSHTMLFormElement)
jsCheckIfHTMLFormElement element@(JSHTMLElement (JSObject javascriptValue)) = do
  isForm <- jsIsHTMLFormElement javascriptValue
  pure $ if isForm then Just (JSHTMLFormElement element) else Nothing
