module Javascript.Imports.Internal.Object
  ( Object (..),
    jsGetField,
    jsSetField,
    jsEmptyObject,
    getField,
    getObjectField,
    setObjectField,
    checkIfObject,
  )
where

import Data.Text (Text)
import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Primitives (jsIsUndefined, textToJSString)
import Prelude

-- A value that satisfies jsIsObject
newtype Object = Object JSVal

instance ToJSVal Object where
  toJSVal (Object value) = pure value

instance FromJSVal Object where
  fromJSVal = pure . checkIfObject

foreign import javascript unsafe "$1[$2]"
  jsGetField :: Object -> JSString -> IO JSVal

foreign import javascript unsafe "$1[$2] = $3"
  jsSetField :: Object -> JSString -> JSVal -> IO ()

foreign import javascript unsafe "{}"
  jsEmptyObject :: IO Object

foreign import javascript unsafe "$1 !== null && (typeof $1 === 'object')"
  jsIsObject :: JSVal -> Bool

getField :: Object -> JSString -> IO (Maybe JSVal)
getField object field = do
  value <- jsGetField object field
  if jsIsUndefined value
    then pure Nothing
    else pure $ Just value

getObjectField :: (FromJSVal a) => Object -> Text -> IO (Maybe a)
getObjectField object fieldName = do
  maybeValue <- getField object (textToJSString fieldName)
  case maybeValue of
    Nothing -> pure Nothing
    Just value -> fromJSVal value

setObjectField :: (ToJSVal a) => Object -> Text -> a -> IO ()
setObjectField object fieldName value = do
  javascriptValue <- toJSVal value
  jsSetField object (textToJSString fieldName) javascriptValue

checkIfObject :: JSVal -> Maybe Object
checkIfObject javascriptValue =
  if jsIsObject javascriptValue
    then Just $ Object javascriptValue
    else Nothing
