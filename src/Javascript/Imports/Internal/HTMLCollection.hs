module Javascript.Imports.Internal.HTMLCollection
  ( HTMLCollection (..),
    htmlCollectionToList,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.JSVal (ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Prelude

newtype HTMLCollection = HTMLCollection {htmlCollectionToObject :: Object}
  deriving (ToJSVal)

jsHTMLCollectionLength :: HTMLCollection -> IO Int
jsHTMLCollectionLength (HTMLCollection (Object collection)) = do
  lengthVal <- FFI.getProperty collection "length"
  size <- DSL.fromJSValUnchecked lengthVal
  DSL.freeJSVal lengthVal
  pure size

jsHTMLCollectionItem :: HTMLCollection -> Int -> IO JSVal
jsHTMLCollectionItem (HTMLCollection (Object collection)) index =
  FFI.callFunction collection "item" [index]

htmlCollectionToList :: HTMLCollection -> IO [JSVal]
htmlCollectionToList collection =
  jsHTMLCollectionLength collection >>= \case
    0 -> pure []
    size -> mapM (jsHTMLCollectionItem collection) [0 .. size - 1]
