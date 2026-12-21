module Javascript.Imports.Internal.Storage
  ( Storage (..),
    jsLocalStorage,
    jsSessionStorage,
    storageGet,
    storageSet,
    storageRemove,
    storageClear,
  )
where

import Data.Text (Text)
import GHC.Wasm
import Javascript.Imports.Internal.DSL (callFunction_, withGlobal)
import Javascript.Imports.Internal.Object (Object (..))
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.FFI qualified as FFI
import Miso.String qualified as MS
import Prelude

newtype Storage = Storage {storageToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof Storage"
  jsIsStorage :: JSVal -> Bool

instance FromJSVal Storage where
  fromJSVal value =
    pure $
      if jsIsStorage value
        then Just $ Storage $ Object value
        else Nothing

jsLocalStorage :: IO Storage
jsLocalStorage =
  withGlobal "window" $ \window ->
    Storage . Object <$> FFI.getProperty window "localStorage"

jsSessionStorage :: IO Storage
jsSessionStorage =
  withGlobal "window" $ \window ->
    Storage . Object <$> FFI.getProperty window "sessionStorage"

storageSet :: Storage -> Text -> Text -> IO ()
storageSet (Storage (Object storage)) key value =
  callFunction_ storage "setItem" (MS.ms key, MS.ms value)

storageGet :: Storage -> Text -> IO (Maybe Text)
storageGet (Storage (Object storage)) key =
  FFI.callFunction storage "getItem" [MS.ms key] >>= fromJSVal

storageRemove :: Storage -> Text -> IO ()
storageRemove (Storage (Object storage)) key =
  callFunction_ storage "removeItem" [MS.ms key]

storageClear :: Storage -> IO ()
storageClear (Storage (Object storage)) =
  callFunction_ storage "clear" ()
