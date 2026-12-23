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
import Javascript.Imports.Internal.DSL (jsGlobal, jsWithCallFunction, jsWithJSVal)
import Javascript.Imports.Internal.HTMLCollection (JSHTMLCollection (..), jsHTMLCollectionToList)
import Javascript.Imports.Internal.HTMLElement (JSHTMLElement)
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.Primitives (JSMarshal (..), jsCloneJSVal)
import Prelude

newtype JSDocument = JSDocument {jsDocumentToObject :: JSObject}

foreign import javascript unsafe "$1 instanceof Document"
  jsIsDocument :: JSVal -> Bool

instance JSMarshal JSDocument where
  jsToJSVal (JSDocument obj) = jsToJSVal obj
  jsFromJSVal value
    | jsIsDocument value = Just . JSDocument . JSObject <$> jsCloneJSVal value
    | otherwise = pure Nothing

jsDocument :: IO JSDocument
jsDocument = JSDocument . JSObject <$> jsGlobal "document"

jsGetElementById :: JSDocument -> Text -> IO (Maybe JSHTMLElement)
jsGetElementById (JSDocument (JSObject doc)) elementId =
  jsWithCallFunction doc "getElementById" [elementId] jsFromJSVal

jsDocumentGetElementsByClass :: JSDocument -> Text -> IO [JSHTMLElement]
jsDocumentGetElementsByClass (JSDocument (JSObject doc)) className =
  jsWithCallFunction doc "getElementsByClassName" [className] $ \rawCollection -> do
    rawElements <- jsHTMLCollectionToList (JSHTMLCollection (JSObject rawCollection))
    catMaybes <$> mapM (\raw -> jsWithJSVal (pure raw) jsFromJSVal) rawElements
