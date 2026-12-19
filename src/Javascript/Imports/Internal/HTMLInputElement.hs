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

{- CR: Upcast accessor `htmlInputElement` drops the `ToHTMLElement` suffix,
which is asymmetric with `<type>ToObject` used across the other wrapper types. -}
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

{- CR: Use an as-pattern (`el@(HTMLElement (Object javascriptValue))`) to avoid
unwrapping and immediately reconstructing `HTMLElement $ Object javascriptValue`. -}
checkIfHTMLInputElement :: HTMLElement -> Maybe HTMLInputElement
checkIfHTMLInputElement (HTMLElement (Object javascriptValue)) =
  if jsIsHTMLInputElement javascriptValue
    then Just $ HTMLInputElement $ HTMLElement $ Object javascriptValue
    else Nothing

{- CR: Going through `getObjectField` + `fromMaybe False` allocates a `JSString`
and silently defaults on type mismatch; a direct `foreign import javascript unsafe "$1.checked"`
on `HTMLInputElement -> IO Bool` is simpler and clearer.
Also missing a symmetric `jsSetChecked :: HTMLInputElement -> Bool -> IO ()` setter. -}
jsGetChecked :: HTMLInputElement -> IO Bool
jsGetChecked inputElement =
  fromMaybe False
    <$> getObjectField (jsHTMLElementToObject (htmlInputElement inputElement)) "checked"
