module Javascript.Imports.Internal.File
  ( File (..),
    jsFileStream,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.ReadableStream
import Prelude

newtype File = File {fileToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof File"
  jsIsFile :: JSVal -> Bool

instance FromJSVal File where
  fromJSVal value =
    pure $
      if jsIsFile value
        then Just $ File $ Object value
        else Nothing

foreign import javascript unsafe "$1.stream()"
  jsFileStream :: File -> IO ReadableStream
