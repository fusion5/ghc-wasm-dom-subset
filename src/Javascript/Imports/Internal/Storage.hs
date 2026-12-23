module Javascript.Imports.Internal.Storage
  ( JSStorage (..),
    jsLocalStorage,
    jsSessionStorage,
    jsStorageGet,
    jsStorageSet,
    jsStorageRemove,
    jsStorageClear,
  )
where

import Data.Text (Text)
import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsCallFunction_, jsGetProperty, jsWithCallFunction, jsWithGlobal)
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.Primitives (JSMarshal (..), jsCloneJSVal)
import Prelude

newtype JSStorage = JSStorage {jsStorageToObject :: JSObject}

foreign import javascript unsafe "$1 instanceof Storage"
  jsIsStorage :: JSVal -> Bool

instance JSMarshal JSStorage where
  jsToJSVal (JSStorage obj) = jsToJSVal obj
  jsFromJSVal value
    | jsIsStorage value = Just . JSStorage . JSObject <$> jsCloneJSVal value
    | otherwise = pure Nothing

jsLocalStorage :: IO JSStorage
jsLocalStorage =
  jsWithGlobal "window" $ \window ->
    JSStorage . JSObject <$> jsGetProperty window "localStorage"

jsSessionStorage :: IO JSStorage
jsSessionStorage =
  jsWithGlobal "window" $ \window ->
    JSStorage . JSObject <$> jsGetProperty window "sessionStorage"

jsStorageSet :: JSStorage -> Text -> Text -> IO ()
jsStorageSet (JSStorage (JSObject storage)) key value =
  jsCallFunction_ storage "setItem" (key, value)

jsStorageGet :: JSStorage -> Text -> IO (Maybe Text)
jsStorageGet (JSStorage (JSObject storage)) key =
  jsWithCallFunction storage "getItem" [key] jsFromJSValUnchecked

jsStorageRemove :: JSStorage -> Text -> IO ()
jsStorageRemove (JSStorage (JSObject storage)) key =
  jsCallFunction_ storage "removeItem" [key]

jsStorageClear :: JSStorage -> IO ()
jsStorageClear (JSStorage (JSObject storage)) =
  jsCallFunction_ storage "clear" ()
