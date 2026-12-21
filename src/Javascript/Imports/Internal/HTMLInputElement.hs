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
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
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

jsGetChecked :: HTMLInputElement -> IO Bool
jsGetChecked (HTMLInputElement (HTMLElement (Object input))) = do
  checkedVal <- FFI.getProperty input "checked"
  checked <- DSL.fromJSValUnchecked checkedVal
  DSL.freeJSVal checkedVal
  pure checked

jsSetChecked :: HTMLInputElement -> Bool -> IO ()
jsSetChecked (HTMLInputElement (HTMLElement (Object input))) checked =
  DSL.setField input "checked" checked
