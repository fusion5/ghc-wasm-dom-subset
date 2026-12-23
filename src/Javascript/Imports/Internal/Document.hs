module Javascript.Imports.Internal.Document
  ( JSDocument (..),
    jsDocument,
    jsGetElementById,
    jsDocumentGetElementsByClass,
  )
where

import Data.Maybe (catMaybes)
import Data.Text (Text)
import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsWithCallFunction)
import Javascript.Imports.Internal.HTMLCollection (JSHTMLCollection (..), jsHTMLCollectionToList)
import Javascript.Imports.Internal.HTMLElement (JSHTMLElement)
import Javascript.Imports.Internal.Object (JSObject (..))
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Miso.String qualified as MS
import Prelude

newtype JSDocument = JSDocument {jsDocumentToObject :: JSObject}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof Document"
  jsIsDocument :: JSVal -> Bool

instance FromJSVal JSDocument where
  fromJSVal value =
    pure $
      if jsIsDocument value
        then Just $ JSDocument $ JSObject value
        else Nothing

jsDocument :: IO JSDocument
jsDocument = JSDocument . JSObject <$> DSL.jsg "document"

jsGetElementById :: JSDocument -> Text -> IO (Maybe JSHTMLElement)
jsGetElementById (JSDocument (JSObject doc)) elementId =
  FFI.callFunction doc "getElementById" [MS.ms elementId] >>= fromJSVal

jsDocumentGetElementsByClass :: JSDocument -> Text -> IO [JSHTMLElement]
jsDocumentGetElementsByClass (JSDocument (JSObject doc)) className =
  jsWithCallFunction doc "getElementsByClassName" [MS.ms className] $ \rawCollection -> do
    rawElements <- jsHTMLCollectionToList (JSHTMLCollection (JSObject rawCollection))
    catMaybes <$> mapM fromJSVal rawElements
