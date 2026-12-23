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
import Javascript.Imports.Internal.Primitives (JSMarshal (..), jsCloneJSVal, jsIsNull, jsIsUndefined)
import Prelude

newtype JSHTMLInputElement = JSHTMLInputElement {jsHTMLInputElementToHTMLElement :: JSHTMLElement}

instance JSMarshal JSHTMLInputElement where
  jsToJSVal (JSHTMLInputElement element) = jsToJSVal element
  jsFromJSVal value
    | jsIsHTMLInputElement value = Just . JSHTMLInputElement . JSHTMLElement . JSObject <$> jsCloneJSVal value
    | otherwise = pure Nothing

foreign import javascript unsafe "$1 instanceof HTMLInputElement"
  jsIsHTMLInputElement :: JSVal -> Bool

jsCheckIfHTMLInputElement :: JSHTMLElement -> Maybe JSHTMLInputElement
jsCheckIfHTMLInputElement element@(JSHTMLElement (JSObject javascriptValue)) =
  if jsIsHTMLInputElement javascriptValue
    then Just $ JSHTMLInputElement element
    else Nothing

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
extractFiles fileListVal
  | jsIsNull fileListVal || jsIsUndefined fileListVal = pure []
  | otherwise = readFileList fileListVal

readFileList :: JSVal -> IO [JSFile]
readFileList fileListVal = do
  size <- jsWithGetProperty fileListVal "length" jsFromJSValUnchecked
  catMaybes <$> mapM (\index -> jsWithJSVal (getFileListItem fileListVal index) jsFromJSVal) [0 .. size - 1]

getFileListItem :: JSVal -> Int -> IO JSVal
getFileListItem fileListVal index =
  jsCallFunction fileListVal "item" [index]
