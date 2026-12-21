module Javascript.Imports.Internal.HTMLInputElement
  ( HTMLInputElement (..),
    checkIfHTMLInputElement,
    jsGetChecked,
    jsSetChecked,
    jsGetFiles,
  )
where

import Data.Maybe (catMaybes)
import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsSetProperty, withGetProperty)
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
jsGetChecked (HTMLInputElement (HTMLElement (Object input))) =
  withGetProperty input "checked" fromJSValUnchecked

jsSetChecked :: HTMLInputElement -> Bool -> IO ()
jsSetChecked (HTMLInputElement (HTMLElement (Object input))) =
  jsSetProperty input "checked"

jsGetFiles :: HTMLInputElement -> IO [File]
jsGetFiles (HTMLInputElement (HTMLElement (Object input))) =
  withGetProperty input "files" extractFiles

extractFiles :: JSVal -> IO [File]
extractFiles fileListVal =
  isNilJSVal fileListVal >>= \case
    True -> pure []
    False -> readFileList fileListVal

readFileList :: JSVal -> IO [File]
readFileList fileListVal = do
  size <- withGetProperty fileListVal "length" fromJSValUnchecked
  rawFiles <- mapM (getFileListItem fileListVal) [0 .. size - 1]
  catMaybes <$> mapM fromJSVal rawFiles

getFileListItem :: JSVal -> Int -> IO JSVal
getFileListItem fileListVal index =
  FFI.callFunction fileListVal "item" [index]

isNilJSVal :: JSVal -> IO Bool
isNilJSVal value = (||) <$> DSL.isNull value <*> DSL.isUndefined value
