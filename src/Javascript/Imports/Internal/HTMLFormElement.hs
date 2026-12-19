module Javascript.Imports.Internal.HTMLFormElement
  ( module Javascript.Imports.Internal.HTMLFormElement,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.HTMLElement
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Prelude

newtype HTMLFormElement = HTMLFormElement {htmlFormElement :: HTMLElement}
  deriving (ToJSVal)

instance FromJSVal HTMLFormElement where
  fromJSVal value =
    pure $
      if jsIsHTMLFormElement value
        then Just $ HTMLFormElement $ HTMLElement $ Object value
        else Nothing

foreign import javascript unsafe "$1 instanceof HTMLFormElement"
  jsIsHTMLFormElement :: JSVal -> Bool

foreign import javascript unsafe "($1).submit()"
  jsHTMLFormElementSubmit :: HTMLFormElement -> IO ()

checkIfHTMLFormElement :: HTMLElement -> Maybe HTMLFormElement
checkIfHTMLFormElement (HTMLElement (Object jsValue)) =
  if jsIsHTMLFormElement jsValue
    then Just $ HTMLFormElement $ HTMLElement $ Object jsValue
    else Nothing
