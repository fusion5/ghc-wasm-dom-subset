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
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Miso.String qualified as MS
import Prelude

-- A value that satisfies jsIsObject
newtype Object = Object JSVal

instance ToJSVal Object where
  toJSVal (Object value) = pure value

instance FromJSVal Object where
  fromJSVal = pure . checkIfObject

jsGetField :: Object -> Text -> IO JSVal
jsGetField (Object object) field = FFI.getProperty object (MS.ms field)

jsSetField :: Object -> Text -> JSVal -> IO ()
jsSetField (Object object) field value = DSL.setField object (MS.ms field) value

jsEmptyObject :: IO Object
jsEmptyObject = Object . DSL.unObject <$> DSL.create

foreign import javascript unsafe "$1 !== null && (typeof $1 === 'object')"
  jsIsObject :: JSVal -> Bool

getField :: Object -> Text -> IO (Maybe JSVal)
getField object field = do
  value <- jsGetField object field
  undefinedValue <- DSL.isUndefined value
  if undefinedValue
    then pure Nothing
    else pure $ Just value

getObjectField :: (FromJSVal a) => Object -> Text -> IO (Maybe a)
getObjectField object fieldName = do
  maybeValue <- getField object fieldName
  case maybeValue of
    Nothing -> pure Nothing
    Just value -> fromJSVal value

setObjectField :: (ToJSVal a) => Object -> Text -> a -> IO ()
setObjectField object fieldName value = do
  javascriptValue <- toJSVal value
  jsSetField object fieldName javascriptValue

checkIfObject :: JSVal -> Maybe Object
checkIfObject javascriptValue =
  if jsIsObject javascriptValue
    then Just $ Object javascriptValue
    else Nothing
