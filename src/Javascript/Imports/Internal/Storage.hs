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
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.Primitives ()
import Miso.DSL qualified as DSL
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
jsLocalStorage = do
  window <- DSL.jsg "window"
  storage <- FFI.getProperty window "localStorage"
  DSL.freeJSVal window
  pure $ Storage $ Object storage

jsSessionStorage :: IO Storage
jsSessionStorage = do
  window <- DSL.jsg "window"
  storage <- FFI.getProperty window "sessionStorage"
  DSL.freeJSVal window
  pure $ Storage $ Object storage

storageSet :: Storage -> Text -> Text -> IO ()
storageSet (Storage (Object storage)) key value =
  DSL.freeJSVal =<< FFI.callFunction storage "setItem" (MS.ms key, MS.ms value)

storageGet :: Storage -> Text -> IO (Maybe Text)
storageGet (Storage (Object storage)) key =
  FFI.callFunction storage "getItem" [MS.ms key] >>= fromJSVal

storageRemove :: Storage -> Text -> IO ()
storageRemove (Storage (Object storage)) key =
  DSL.freeJSVal =<< FFI.callFunction storage "removeItem" [MS.ms key]

storageClear :: Storage -> IO ()
storageClear (Storage (Object storage)) =
  DSL.freeJSVal =<< FFI.callFunction storage "clear" ()
