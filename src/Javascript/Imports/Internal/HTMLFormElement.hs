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
import Javascript.Imports.Internal.Primitives (JSMarshal (..), jsCloneJSVal)
import Prelude

newtype JSHTMLFormElement = JSHTMLFormElement {jsHTMLFormElementToHTMLElement :: JSHTMLElement}

instance JSMarshal JSHTMLFormElement where
  jsToJSVal (JSHTMLFormElement element) = jsToJSVal element
  jsFromJSVal value
    | jsIsHTMLFormElement value = Just . JSHTMLFormElement . JSHTMLElement . JSObject <$> jsCloneJSVal value
    | otherwise = pure Nothing

foreign import javascript unsafe "$1 instanceof HTMLFormElement"
  jsIsHTMLFormElement :: JSVal -> Bool

jsHTMLFormElementSubmit :: JSHTMLFormElement -> IO ()
jsHTMLFormElementSubmit (JSHTMLFormElement (JSHTMLElement (JSObject form))) =
  jsCallFunction_ form "submit" ()

jsCheckIfHTMLFormElement :: JSHTMLElement -> Maybe JSHTMLFormElement
jsCheckIfHTMLFormElement element@(JSHTMLElement (JSObject javascriptValue)) =
  if jsIsHTMLFormElement javascriptValue
    then Just $ JSHTMLFormElement element
    else Nothing
