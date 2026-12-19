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
import Data.Text qualified as T
import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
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

foreign import javascript unsafe "window.localStorage"
  jsLocalStorage :: IO Storage

foreign import javascript unsafe "window.sessionStorage"
  jsSessionStorage :: IO Storage

foreign import javascript unsafe "($1).setItem($2, $3)"
  jsStorageSetItem :: Storage -> JSString -> JSString -> IO ()

foreign import javascript unsafe "($1).getItem($2)"
  jsStorageGetItem :: Storage -> JSString -> IO JSVal

foreign import javascript unsafe "($1).removeItem($2)"
  jsStorageRemoveItem :: Storage -> JSString -> IO ()

foreign import javascript unsafe "($1).clear()"
  jsStorageClear :: Storage -> IO ()

{- CR: `jsIsStorageString` and the manual check in `storageGet` duplicate
`jsIsString` and `FromJSVal Text` from `Javascript.Imports.Internal.Primitives`.
`storageGet` can simply be `jsStorageGetItem storage (toJSString $ T.unpack key) >>= fromJSVal`
(matching `jsGetAttributeString`). -}
foreign import javascript unsafe "typeof $1 === 'string'"
  jsIsStorageString :: JSVal -> Bool

storageSet :: Storage -> Text -> Text -> IO ()
storageSet storage key value =
  jsStorageSetItem storage (toJSString $ T.unpack key) (toJSString $ T.unpack value)

storageGet :: Storage -> Text -> IO (Maybe Text)
storageGet storage key = do
  rawValue <- jsStorageGetItem storage (toJSString $ T.unpack key)
  pure $
    if jsIsStorageString rawValue
      then Just $ T.pack $ fromJSString $ JSString rawValue
      else Nothing

storageRemove :: Storage -> Text -> IO ()
storageRemove storage key =
  jsStorageRemoveItem storage (toJSString $ T.unpack key)

storageClear :: Storage -> IO ()
storageClear = jsStorageClear
