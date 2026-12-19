module Javascript.Imports.Internal.HTMLCollection
  ( HTMLCollection (..),
    htmlCollectionToList,
  )
where

import Data.Word (Word32)
import GHC.Wasm
import Javascript.Imports.Internal.JSVal (ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Prelude

newtype HTMLCollection = HTMLCollection {htmlCollectionToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1.length"
  jsHTMLCollectionLength :: HTMLCollection -> IO Word32

foreign import javascript unsafe "$1.item($2)"
  jsHTMLCollectionItem :: HTMLCollection -> Word32 -> IO JSVal

htmlCollectionToList :: HTMLCollection -> IO [JSVal]
htmlCollectionToList collection =
  jsHTMLCollectionLength collection >>= \case
    0 -> pure []
    size -> mapM (jsHTMLCollectionItem collection) [0 .. size - 1]
