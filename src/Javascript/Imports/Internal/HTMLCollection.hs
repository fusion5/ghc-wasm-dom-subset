module Javascript.Imports.Internal.HTMLCollection
  ( JSHTMLCollection (..),
    jsHTMLCollectionToList,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsCallFunction, jsWithGetProperty)
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.Primitives (JSMarshal (..))
import Prelude

newtype JSHTMLCollection = JSHTMLCollection {jsHTMLCollectionToObject :: JSObject}

jsHTMLCollectionLength :: JSHTMLCollection -> IO Int
jsHTMLCollectionLength (JSHTMLCollection (JSObject collection)) =
  jsWithGetProperty collection "length" jsFromJSValUnchecked

jsHTMLCollectionItem :: JSHTMLCollection -> Int -> IO JSVal
jsHTMLCollectionItem (JSHTMLCollection (JSObject collection)) index =
  jsCallFunction collection "item" [index]

jsHTMLCollectionToList :: JSHTMLCollection -> IO [JSVal]
jsHTMLCollectionToList collection =
  jsHTMLCollectionLength collection >>= \case
    0 -> pure []
    size -> mapM (jsHTMLCollectionItem collection) [0 .. size - 1]
