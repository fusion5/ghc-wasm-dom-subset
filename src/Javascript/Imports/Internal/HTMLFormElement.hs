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
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Prelude

newtype JSHTMLFormElement = JSHTMLFormElement {jsHTMLFormElementToHTMLElement :: JSHTMLElement}
  deriving (ToJSVal)

instance FromJSVal JSHTMLFormElement where
  fromJSVal value =
    pure $
      if jsIsHTMLFormElement value
        then Just $ JSHTMLFormElement $ JSHTMLElement $ JSObject value
        else Nothing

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
