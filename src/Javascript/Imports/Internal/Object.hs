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
import Javascript.Imports.Internal.DSL
  ( jsCreateObject,
    jsGetProperty,
    jsSetProperty,
    jsWithGetProperty,
  )
import Javascript.Imports.Internal.Primitives
  ( JSMarshal (..),
    jsCloneJSVal,
    jsIsUndefined,
  )
import Prelude

-- A value that satisfies jsIsObject
newtype JSObject = JSObject JSVal

instance JSMarshal JSObject where
  jsToJSVal (JSObject value) = jsCloneJSVal value
  jsFromJSVal value
    | jsIsObject value = Just . JSObject <$> jsCloneJSVal value
    | otherwise = pure Nothing

jsGetField :: JSObject -> Text -> IO JSVal
jsGetField (JSObject object) = jsGetProperty object

jsSetField :: JSObject -> Text -> JSVal -> IO ()
jsSetField (JSObject object) = jsSetProperty object

jsEmptyObject :: IO JSObject
jsEmptyObject = JSObject <$> jsCreateObject

foreign import javascript unsafe "$1 !== null && (typeof $1 === 'object')"
  jsIsObject :: JSVal -> Bool

jsGetMaybeField :: JSObject -> Text -> IO (Maybe JSVal)
jsGetMaybeField object field = do
  value <- jsGetField object field
  if jsIsUndefined value
    then freeJSVal value >> pure Nothing
    else pure $ Just value

jsGetObjectField :: (JSMarshal a) => JSObject -> Text -> IO (Maybe a)
jsGetObjectField (JSObject object) fieldName =
  jsWithGetProperty object fieldName $ \value ->
    if jsIsUndefined value
      then pure Nothing
      else jsFromJSVal value

jsSetObjectField :: (JSMarshal a) => JSObject -> Text -> a -> IO ()
jsSetObjectField (JSObject object) = jsSetProperty object

jsCheckIfObject :: JSVal -> Maybe JSObject
jsCheckIfObject javascriptValue =
  if jsIsObject javascriptValue
    then Just $ JSObject javascriptValue
    else Nothing
