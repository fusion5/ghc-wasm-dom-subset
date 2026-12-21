module Javascript.Imports.Internal.HTMLFormElement
  ( HTMLFormElement (..),
    jsHTMLFormElementSubmit,
    checkIfHTMLFormElement,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.HTMLElement
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Prelude

newtype HTMLFormElement = HTMLFormElement {htmlFormElementToHTMLElement :: HTMLElement}
  deriving (ToJSVal)

instance FromJSVal HTMLFormElement where
  fromJSVal value =
    pure $
      if jsIsHTMLFormElement value
        then Just $ HTMLFormElement $ HTMLElement $ Object value
        else Nothing

foreign import javascript unsafe "$1 instanceof HTMLFormElement"
  jsIsHTMLFormElement :: JSVal -> Bool

jsHTMLFormElementSubmit :: HTMLFormElement -> IO ()
jsHTMLFormElementSubmit (HTMLFormElement (HTMLElement (Object form))) =
  DSL.freeJSVal =<< FFI.callFunction form "submit" ()

checkIfHTMLFormElement :: HTMLElement -> Maybe HTMLFormElement
checkIfHTMLFormElement element@(HTMLElement (Object javascriptValue)) =
  if jsIsHTMLFormElement javascriptValue
    then Just $ HTMLFormElement element
    else Nothing
