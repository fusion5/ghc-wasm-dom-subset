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
    jsCheckedWrap,
    jsCloneJSVal,
    jsIsUndefined,
  )
import Prelude

-- A value that satisfies jsIsObject
newtype JSObject = JSObject JSVal

instance JSMarshal JSObject where
  jsToJSVal (JSObject value) = jsCloneJSVal value
  jsFromJSVal = jsCheckedWrap jsIsObject JSObject

jsGetField :: JSObject -> Text -> IO JSVal
jsGetField (JSObject object) = jsGetProperty object

jsSetField :: JSObject -> Text -> JSVal -> IO ()
jsSetField (JSObject object) = jsSetProperty object

jsEmptyObject :: IO JSObject
jsEmptyObject = JSObject <$> jsCreateObject

foreign import javascript unsafe "$1 !== null && (typeof $1 === 'object')"
  jsIsObject :: JSVal -> IO Bool

jsGetMaybeField :: JSObject -> Text -> IO (Maybe JSVal)
jsGetMaybeField object field = do
  value <- jsGetField object field
  undefinedValue <- jsIsUndefined value
  if undefinedValue
    then freeJSVal value >> pure Nothing
    else pure $ Just value

jsGetObjectField :: (JSMarshal a) => JSObject -> Text -> IO (Maybe a)
jsGetObjectField (JSObject object) fieldName =
  jsWithGetProperty object fieldName $ \value -> do
    undefinedValue <- jsIsUndefined value
    if undefinedValue
      then pure Nothing
      else jsFromJSVal value

jsSetObjectField :: (JSMarshal a) => JSObject -> Text -> a -> IO ()
jsSetObjectField (JSObject object) = jsSetProperty object

-- | Views a 'JSVal' as a 'JSObject' if it is a non-null object. The returned
-- 'JSObject' shares the input handle (no clone).
jsCheckIfObject :: JSVal -> IO (Maybe JSObject)
jsCheckIfObject javascriptValue = do
  isObject <- jsIsObject javascriptValue
  pure $ if isObject then Just (JSObject javascriptValue) else Nothing
