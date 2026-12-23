module Javascript.Imports.Internal.HTMLInputElement
  ( JSHTMLInputElement (..),
    jsCheckIfHTMLInputElement,
    jsGetChecked,
    jsSetChecked,
    jsGetFiles,
  )
where

import Data.Maybe (catMaybes)
import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsCallFunction, jsSetProperty, jsWithGetProperty, jsWithJSVal)
import Javascript.Imports.Internal.File (JSFile)
import Javascript.Imports.Internal.HTMLElement
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.Primitives (JSMarshal (..), jsCheckedWrap, jsIsNullish)
import Prelude

newtype JSHTMLInputElement = JSHTMLInputElement {jsHTMLInputElementToHTMLElement :: JSHTMLElement}

instance JSMarshal JSHTMLInputElement where
  jsToJSVal (JSHTMLInputElement element) = jsToJSVal element
  jsFromJSVal = jsCheckedWrap jsIsHTMLInputElement (JSHTMLInputElement . JSHTMLElement . JSObject)

foreign import javascript unsafe "$1 instanceof HTMLInputElement"
  jsIsHTMLInputElement :: JSVal -> IO Bool

jsCheckIfHTMLInputElement :: JSHTMLElement -> IO (Maybe JSHTMLInputElement)
jsCheckIfHTMLInputElement element@(JSHTMLElement (JSObject javascriptValue)) = do
  isInput <- jsIsHTMLInputElement javascriptValue
  pure $ if isInput then Just (JSHTMLInputElement element) else Nothing

jsGetChecked :: JSHTMLInputElement -> IO Bool
jsGetChecked (JSHTMLInputElement (JSHTMLElement (JSObject input))) =
  jsWithGetProperty input "checked" jsFromJSValUnchecked

jsSetChecked :: JSHTMLInputElement -> Bool -> IO ()
jsSetChecked (JSHTMLInputElement (JSHTMLElement (JSObject input))) =
  jsSetProperty input "checked"

jsGetFiles :: JSHTMLInputElement -> IO [JSFile]
jsGetFiles (JSHTMLInputElement (JSHTMLElement (JSObject input))) =
  jsWithGetProperty input "files" extractFiles

extractFiles :: JSVal -> IO [JSFile]
extractFiles fileListVal = do
  nullish <- jsIsNullish fileListVal
  if nullish
    then pure []
    else readFileList fileListVal

readFileList :: JSVal -> IO [JSFile]
readFileList fileListVal = do
  size <- jsWithGetProperty fileListVal "length" jsFromJSValUnchecked
  catMaybes <$> mapM (\index -> jsWithJSVal (getFileListItem fileListVal index) jsFromJSVal) [0 .. size - 1]

getFileListItem :: JSVal -> Int -> IO JSVal
getFileListItem fileListVal index =
  jsCallFunction fileListVal "item" [index]
