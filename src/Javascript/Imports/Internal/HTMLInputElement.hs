module Javascript.Imports.Internal.HTMLInputElement
  ( HTMLInputElement (..),
    checkIfHTMLInputElement,
    jsGetChecked,
    jsSetChecked,
    jsGetFiles,
  )
where

import Control.Exception (finally)
import Data.Maybe (catMaybes)
import GHC.Wasm
import Javascript.Imports.Internal.File (File)
import Javascript.Imports.Internal.HTMLElement
import Javascript.Imports.Internal.Object (Object (..))
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Prelude

newtype HTMLInputElement = HTMLInputElement {htmlInputElementToHTMLElement :: HTMLElement}
  deriving (ToJSVal)

instance FromJSVal HTMLInputElement where
  fromJSVal value =
    pure $
      if jsIsHTMLInputElement value
        then Just $ HTMLInputElement $ HTMLElement $ Object value
        else Nothing

foreign import javascript unsafe "$1 instanceof HTMLInputElement"
  jsIsHTMLInputElement :: JSVal -> Bool

checkIfHTMLInputElement :: HTMLElement -> Maybe HTMLInputElement
checkIfHTMLInputElement element@(HTMLElement (Object javascriptValue)) =
  if jsIsHTMLInputElement javascriptValue
    then Just $ HTMLInputElement element
    else Nothing

jsGetChecked :: HTMLInputElement -> IO Bool
jsGetChecked (HTMLInputElement (HTMLElement (Object input))) = do
  checkedVal <- FFI.getProperty input "checked"
  checked <- DSL.fromJSValUnchecked checkedVal
  DSL.freeJSVal checkedVal
  pure checked

jsSetChecked :: HTMLInputElement -> Bool -> IO ()
jsSetChecked (HTMLInputElement (HTMLElement (Object input))) =
  DSL.setField input "checked"

jsGetFiles :: HTMLInputElement -> IO [File]
jsGetFiles (HTMLInputElement (HTMLElement (Object input))) =
  FFI.getProperty input "files" >>= extractFiles

extractFiles :: JSVal -> IO [File]
extractFiles fileListVal =
  isNilJSVal fileListVal >>= \case
    True -> DSL.freeJSVal fileListVal >> pure []
    False -> readFileList fileListVal `finally` DSL.freeJSVal fileListVal

readFileList :: JSVal -> IO [File]
readFileList fileListVal = do
  size <- getFileListLength fileListVal
  rawFiles <- mapM (getFileListItem fileListVal) [0 .. size - 1]
  catMaybes <$> mapM fromJSVal rawFiles

getFileListLength :: JSVal -> IO Int
getFileListLength fileListVal = do
  lengthVal <- FFI.getProperty fileListVal "length"
  size <- DSL.fromJSValUnchecked lengthVal
  DSL.freeJSVal lengthVal
  pure size

getFileListItem :: JSVal -> Int -> IO JSVal
getFileListItem fileListVal index =
  FFI.callFunction fileListVal "item" [index]

isNilJSVal :: JSVal -> IO Bool
isNilJSVal value = (||) <$> DSL.isNull value <*> DSL.isUndefined value
