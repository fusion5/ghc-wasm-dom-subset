module Javascript.Imports.Internal.HTMLFormElement
  ( module Javascript.Imports.Internal.HTMLFormElement,
  )
where

import Javascript.Imports.Internal.HTMLElement
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import GHC.Wasm
import Prelude

newtype HTMLFormElement = HTMLFormElement { htmlFormElement :: HTMLElement}

instance ToJSVal HTMLFormElement where
  toJSVal (HTMLFormElement (HTMLElement value)) = pure value

instance FromJSVal HTMLFormElement where
  fromJSVal value =
    pure $
      if jsIsHTMLFormElement value
        then Just $ HTMLFormElement $ HTMLElement value
        else Nothing

foreign import javascript unsafe "$1 instanceof HTMLFormElement"
  jsIsHTMLFormElement :: JSVal -> Bool

foreign import javascript unsafe "($1).submit()"
  jsHTMLFormElementSubmit :: HTMLFormElement -> IO ()

checkIfHTMLFormElement :: HTMLElement -> Maybe HTMLFormElement
checkIfHTMLFormElement (HTMLElement jsValue) =
  if jsIsHTMLFormElement jsValue
    then Just $ HTMLFormElement $ HTMLElement jsValue
    else Nothing
