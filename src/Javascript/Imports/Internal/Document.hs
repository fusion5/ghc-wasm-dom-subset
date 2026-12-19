module Javascript.Imports.Internal.Document
  ( Document (..),
    jsDocument,
    jsGetElementById,
  )
where

import Data.Text (Text)
import GHC.Wasm
import Javascript.Imports.Internal.HTMLElement (HTMLElement)
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.Primitives (textToJSString)
import Prelude

newtype Document = Document {documentToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof Document"
  jsIsDocument :: JSVal -> Bool

instance FromJSVal Document where
  fromJSVal value =
    pure $
      if jsIsDocument value
        then Just $ Document $ Object value
        else Nothing

foreign import javascript unsafe "document"
  jsDocument :: IO Document

foreign import javascript unsafe "($1).getElementById($2)"
  jsGetElementByIdJSVal :: Document -> JSString -> IO JSVal

jsGetElementById :: Document -> Text -> IO (Maybe HTMLElement)
jsGetElementById document elementId =
  jsGetElementByIdJSVal document (textToJSString elementId) >>= fromJSVal
