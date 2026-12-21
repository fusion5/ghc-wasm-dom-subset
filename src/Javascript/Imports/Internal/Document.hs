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
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Miso.String qualified as MS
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

jsDocument :: IO Document
jsDocument = Document . Object <$> DSL.jsg "document"

jsGetElementById :: Document -> Text -> IO (Maybe HTMLElement)
jsGetElementById (Document (Object doc)) elementId =
  FFI.callFunction doc "getElementById" [MS.ms elementId] >>= fromJSVal
