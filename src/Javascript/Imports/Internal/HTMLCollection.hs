module Javascript.Imports.Internal.HTMLCollection
  ( module Javascript.Imports.Internal.HTMLCollection,
  )
where

import Data.Word (Word32)
import Javascript.Imports.Internal.HTMLElement
import GHC.Wasm
import Prelude

newtype HTMLCollection = HTMLCollection {unwrapHTMLCollection :: JSVal}

foreign import javascript unsafe "$1.length"
  jsHTMLCollectionLength :: HTMLCollection -> IO Word32

foreign import javascript unsafe "$1.item($2)"
  jsHTMLCollectionItem :: HTMLCollection -> Word32 -> IO HTMLElement

htmlCollectionToList :: HTMLCollection -> IO [HTMLElement]
htmlCollectionToList collection = do
  jsHTMLCollectionLength collection >>= \case
    0 -> pure []
    size -> mapM (jsHTMLCollectionItem collection) [0 .. size - 1]
