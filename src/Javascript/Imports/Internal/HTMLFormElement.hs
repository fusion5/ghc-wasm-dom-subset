module Javascript.Imports.Internal.HTMLFormElement
  ( module Javascript.Imports.Internal.HTMLFormElement,
  )
where

import Javascript.Imports.Internal.HTMLElement
import GHC.Wasm
import Prelude

newtype HTMLFormElement = HTMLFormElement { htmlFormElement :: HTMLElement}

foreign import javascript unsafe "$1 instanceof HTMLFormElement"
  jsIsHTMLFormElement :: JSVal -> Bool

foreign import javascript unsafe "($1).submit()"
  jsHTMLFormElementSubmit :: HTMLFormElement -> IO ()

checkIfHTMLFormElement :: HTMLElement -> Maybe HTMLFormElement
checkIfHTMLFormElement (HTMLElement jsValue) =
  if jsIsHTMLFormElement jsValue
    then Just $ HTMLFormElement $ HTMLElement jsValue
    else Nothing
