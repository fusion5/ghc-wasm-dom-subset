module Javascript.Imports.Internal.Object
  ( JSObject (..),
    jsGetField,
    jsSetField,
    jsEmptyObject,
    jsGetMaybeField,
    jsGetObjectField,
    jsSetObjectField,
    jsCheckIfObject,
  )
where

import Data.Text (Text)
import GHC.Wasm
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Miso.String qualified as MS
import Prelude

-- A value that satisfies jsIsObject
newtype JSObject = JSObject JSVal

instance ToJSVal JSObject where
  toJSVal (JSObject value) = pure value

instance FromJSVal JSObject where
  fromJSVal = pure . jsCheckIfObject

jsGetField :: JSObject -> Text -> IO JSVal
jsGetField (JSObject object) field = FFI.getProperty object (MS.ms field)

jsSetField :: JSObject -> Text -> JSVal -> IO ()
jsSetField (JSObject object) field value = DSL.setField object (MS.ms field) value

jsEmptyObject :: IO JSObject
jsEmptyObject = JSObject . DSL.unObject <$> DSL.create

foreign import javascript unsafe "$1 !== null && (typeof $1 === 'object')"
  jsIsObject :: JSVal -> Bool

jsGetMaybeField :: JSObject -> Text -> IO (Maybe JSVal)
jsGetMaybeField object field = do
  value <- jsGetField object field
  undefinedValue <- DSL.isUndefined value
  if undefinedValue
    then pure Nothing
    else pure $ Just value

jsGetObjectField :: (FromJSVal a) => JSObject -> Text -> IO (Maybe a)
jsGetObjectField object fieldName = do
  maybeValue <- jsGetMaybeField object fieldName
  case maybeValue of
    Nothing -> pure Nothing
    Just value -> fromJSVal value

jsSetObjectField :: (ToJSVal a) => JSObject -> Text -> a -> IO ()
jsSetObjectField object fieldName value = do
  javascriptValue <- toJSVal value
  jsSetField object fieldName javascriptValue

jsCheckIfObject :: JSVal -> Maybe JSObject
jsCheckIfObject javascriptValue =
  if jsIsObject javascriptValue
    then Just $ JSObject javascriptValue
    else Nothing
