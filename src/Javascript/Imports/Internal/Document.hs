module Javascript.Imports.Internal.Document
  ( Document (..),
    jsDocument,
    jsGetElementById,
  )
where

import Data.Text (Text)
import Data.Text qualified as T
import GHC.Wasm
import Javascript.Imports.Internal.HTMLElement (HTMLElement, mkHTMLElement)
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Prelude

newtype Document = Document {unwrapDocument :: JSVal}

foreign import javascript unsafe "$1 instanceof Document"
  jsIsDocument :: JSVal -> Bool

instance ToJSVal Document where
  toJSVal = pure . unwrapDocument

instance FromJSVal Document where
  fromJSVal value =
    pure $
      if jsIsDocument value
        then Just (Document value)
        else Nothing

foreign import javascript unsafe "document"
  jsDocument :: IO Document

foreign import javascript unsafe "($1).getElementById($2)"
  jsGetElementByIdJSVal :: Document -> JSString -> IO JSVal

jsGetElementById :: Document -> Text -> IO (Maybe HTMLElement)
jsGetElementById document elementId =
  jsGetElementByIdJSVal document (toJSString $ T.unpack elementId) >>= mkHTMLElement
