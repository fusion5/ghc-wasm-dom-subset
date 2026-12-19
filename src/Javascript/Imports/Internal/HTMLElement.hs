module Javascript.Imports.Internal.HTMLElement
  ( module Javascript.Imports.Internal.HTMLElement,
  )
where

import Javascript.Imports.Internal.EventListener
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object
import GHC.Wasm
import Prelude

{- CR: Consider modeling the DOM inheritance hierarchy with a `ToJSVal` /
   `Coercible`-based class (e.g. `IsEventTarget`, `IsNode`, `IsObject`) instead
   of ad-hoc coercions like `jsHTMLElementToObject` and inconsistent `unwrap*`
   field names across `Internal` modules. -}
newtype HTMLElement = HTMLElement {_unwrapElement :: JSVal}

instance ToJSVal HTMLElement where
  toJSVal (HTMLElement value) = pure value

instance FromJSVal HTMLElement where
  fromJSVal = mkHTMLElement

foreign import javascript unsafe "$1 instanceof HTMLElement"
  isElement :: JSVal -> IO Bool

mkHTMLElement :: JSVal -> IO (Maybe HTMLElement)
mkHTMLElement element = do
  isElement element >>= \case
    True -> pure $ Just $ HTMLElement element
    False -> pure Nothing

foreign import javascript unsafe "($1).addEventListener(($2), ($3))"
  jsHTMLElementAddEventListener :: HTMLElement -> JSString -> EventListener -> IO ()

{- CR: Unsound DOM typing: `document` is a `Document`, not an `HTMLElement`
   (`document instanceof HTMLElement === false`), and `getElementById` only
   exists on `Document` / `DocumentFragment` — calling `jsGetElementByIdJSVal`
   on an actual `HTMLElement` throws `TypeError`, while passing `jsDocument` to
   `jsGetHTMLElementAttribute` or `jsHTMLElementInnerHTML` also fails at
   runtime. Introduce a distinct `Document` newtype. -}
foreign import javascript unsafe "($1).getElementById($2)"
  jsGetElementByIdJSVal :: HTMLElement -> JSString -> IO JSVal

foreign import javascript unsafe "document"
  jsDocument :: IO HTMLElement

{- CR: `getAttribute` and `.checked` read mutable DOM state (which can be
   mutated by `setAttribute` or user input). Typing them as pure breaks
   referential transparency and allows GHC to CSE/float reads across mutations.
   Both should return `IO JSVal`. -}
-- Returns a String or null
foreign import javascript unsafe "($1).getAttribute($2)"
  jsGetHTMLElementAttribute :: HTMLElement -> JSString -> JSVal

foreign import javascript unsafe "($1).setAttribute($2, $3)"
  jsSetHTMLElementAttribute :: HTMLElement -> JSString -> JSVal -> IO ()

-- TODO: This should go into HTMLInputElement
foreign import javascript unsafe "($1).checked"
  jsChecked :: HTMLElement -> JSVal

-- TODO: We should make Object the value wrapped by HTMLElement - "inheritance is composition"
foreign import javascript unsafe "$1"
  jsHTMLElementToObject :: HTMLElement -> Object

foreign import javascript unsafe "($1).innerHTML = $2"
  jsHTMLElementInnerHTML :: HTMLElement -> JSString -> IO ()
