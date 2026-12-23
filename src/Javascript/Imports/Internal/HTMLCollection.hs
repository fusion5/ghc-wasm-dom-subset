module Javascript.Imports.Internal.HTMLCollection
  ( JSHTMLCollection (..),
    jsHTMLCollectionToList,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsWithGetProperty)
import Javascript.Imports.Internal.Object (JSObject (..))
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.FFI qualified as FFI
import Prelude

newtype JSHTMLCollection = JSHTMLCollection {jsHTMLCollectionToObject :: JSObject}
  deriving (ToJSVal)

jsHTMLCollectionLength :: JSHTMLCollection -> IO Int
jsHTMLCollectionLength (JSHTMLCollection (JSObject collection)) =
  jsWithGetProperty collection "length" fromJSValUnchecked

jsHTMLCollectionItem :: JSHTMLCollection -> Int -> IO JSVal
jsHTMLCollectionItem (JSHTMLCollection (JSObject collection)) index =
  FFI.callFunction collection "item" [index]

jsHTMLCollectionToList :: JSHTMLCollection -> IO [JSVal]
jsHTMLCollectionToList collection =
  jsHTMLCollectionLength collection >>= \case
    0 -> pure []
    size -> mapM (jsHTMLCollectionItem collection) [0 .. size - 1]
