module Javascript.Imports.Internal.File
  ( File (..),
    jsFileStream,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.ReadableStream
import Miso.FFI qualified as FFI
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

jsFileStream :: File -> IO ReadableStream
jsFileStream (File (Object file)) =
  ReadableStream . Object <$> FFI.callFunction file "stream" ()
