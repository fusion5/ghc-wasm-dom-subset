module Javascript.Imports.Internal.HTMLInputElement
  ( HTMLInputElement (..),
    checkIfHTMLInputElement,
    jsGetChecked,
    jsSetChecked,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.HTMLElement
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Prelude

newtype HTMLInputElement = HTMLInputElement {htmlInputElementToHTMLElement :: HTMLElement}
  deriving (ToJSVal)

instance FromJSVal HTMLInputElement where
  fromJSVal value =
    pure $
      if jsIsHTMLInputElement value
        then Just $ HTMLInputElement $ HTMLElement $ Object value
        else Nothing

foreign import javascript unsafe "$1 instanceof HTMLInputElement"
  jsIsHTMLInputElement :: JSVal -> Bool

checkIfHTMLInputElement :: HTMLElement -> Maybe HTMLInputElement
checkIfHTMLInputElement element@(HTMLElement (Object javascriptValue)) =
  if jsIsHTMLInputElement javascriptValue
    then Just $ HTMLInputElement element
    else Nothing

foreign import javascript unsafe "$1.checked"
  jsGetChecked :: HTMLInputElement -> IO Bool

foreign import javascript unsafe "$1.checked = Boolean($2)"
  jsSetChecked :: HTMLInputElement -> Bool -> IO ()
