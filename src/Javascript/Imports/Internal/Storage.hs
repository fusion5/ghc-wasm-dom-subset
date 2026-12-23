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
import Javascript.Imports.Internal.DSL (jsCallFunction_, jsWithGlobal)
import Javascript.Imports.Internal.Object (JSObject (..))
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.FFI qualified as FFI
import Miso.String qualified as MS
import Prelude

newtype JSStorage = JSStorage {jsStorageToObject :: JSObject}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof Storage"
  jsIsStorage :: JSVal -> Bool

instance FromJSVal JSStorage where
  fromJSVal value =
    pure $
      if jsIsStorage value
        then Just $ JSStorage $ JSObject value
        else Nothing

jsLocalStorage :: IO JSStorage
jsLocalStorage =
  jsWithGlobal "window" $ \window ->
    JSStorage . JSObject <$> FFI.getProperty window "localStorage"

jsSessionStorage :: IO JSStorage
jsSessionStorage =
  jsWithGlobal "window" $ \window ->
    JSStorage . JSObject <$> FFI.getProperty window "sessionStorage"

jsStorageSet :: JSStorage -> Text -> Text -> IO ()
jsStorageSet (JSStorage (JSObject storage)) key value =
  jsCallFunction_ storage "setItem" (MS.ms key, MS.ms value)

jsStorageGet :: JSStorage -> Text -> IO (Maybe Text)
jsStorageGet (JSStorage (JSObject storage)) key =
  FFI.callFunction storage "getItem" [MS.ms key] >>= fromJSVal

jsStorageRemove :: JSStorage -> Text -> IO ()
jsStorageRemove (JSStorage (JSObject storage)) key =
  jsCallFunction_ storage "removeItem" [MS.ms key]

jsStorageClear :: JSStorage -> IO ()
jsStorageClear (JSStorage (JSObject storage)) =
  jsCallFunction_ storage "clear" ()
