module Javascript.Imports.Internal.HTMLInputElement
  ( module Javascript.Imports.Internal.HTMLInputElement,
  )
where

import Data.Maybe
import GHC.Wasm
import Javascript.Imports.Internal.HTMLElement
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..), getObjectField)
import Javascript.Imports.Internal.Primitives ()
import Prelude

newtype HTMLInputElement = HTMLInputElement {htmlInputElement :: HTMLElement}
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
checkIfHTMLInputElement (HTMLElement (Object javascriptValue)) =
  if jsIsHTMLInputElement javascriptValue
    then Just $ HTMLInputElement $ HTMLElement $ Object javascriptValue
    else Nothing

jsGetChecked :: HTMLInputElement -> IO Bool
jsGetChecked inputElement =
  fromMaybe False
    <$> getObjectField (jsHTMLElementToObject (htmlInputElement inputElement)) "checked"
