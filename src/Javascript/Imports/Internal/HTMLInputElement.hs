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
import Javascript.Imports.Internal.DSL (jsSetProperty, jsWithGetProperty)
import Javascript.Imports.Internal.File (JSFile)
import Javascript.Imports.Internal.HTMLElement
import Javascript.Imports.Internal.Object (JSObject (..))
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Prelude

newtype JSHTMLInputElement = JSHTMLInputElement {jsHTMLInputElementToHTMLElement :: JSHTMLElement}
  deriving (ToJSVal)

instance FromJSVal JSHTMLInputElement where
  fromJSVal value =
    pure $
      if jsIsHTMLInputElement value
        then Just $ JSHTMLInputElement $ JSHTMLElement $ JSObject value
        else Nothing

foreign import javascript unsafe "$1 instanceof HTMLInputElement"
  jsIsHTMLInputElement :: JSVal -> Bool

jsCheckIfHTMLInputElement :: JSHTMLElement -> Maybe JSHTMLInputElement
jsCheckIfHTMLInputElement element@(JSHTMLElement (JSObject javascriptValue)) =
  if jsIsHTMLInputElement javascriptValue
    then Just $ JSHTMLInputElement element
    else Nothing

jsGetChecked :: JSHTMLInputElement -> IO Bool
jsGetChecked (JSHTMLInputElement (JSHTMLElement (JSObject input))) =
  jsWithGetProperty input "checked" fromJSValUnchecked

jsSetChecked :: JSHTMLInputElement -> Bool -> IO ()
jsSetChecked (JSHTMLInputElement (JSHTMLElement (JSObject input))) =
  jsSetProperty input "checked"

jsGetFiles :: JSHTMLInputElement -> IO [JSFile]
jsGetFiles (JSHTMLInputElement (JSHTMLElement (JSObject input))) =
  jsWithGetProperty input "files" extractFiles

extractFiles :: JSVal -> IO [JSFile]
extractFiles fileListVal =
  isNilJSVal fileListVal >>= \case
    True -> pure []
    False -> readFileList fileListVal

readFileList :: JSVal -> IO [JSFile]
readFileList fileListVal = do
  size <- jsWithGetProperty fileListVal "length" fromJSValUnchecked
  rawFiles <- mapM (getFileListItem fileListVal) [0 .. size - 1]
  catMaybes <$> mapM fromJSVal rawFiles

getFileListItem :: JSVal -> Int -> IO JSVal
getFileListItem fileListVal index =
  FFI.callFunction fileListVal "item" [index]

isNilJSVal :: JSVal -> IO Bool
isNilJSVal value = (||) <$> DSL.isNull value <*> DSL.isUndefined value
