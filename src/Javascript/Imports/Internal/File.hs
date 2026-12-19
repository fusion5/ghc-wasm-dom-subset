module Javascript.Imports.Internal.File
  ( module Javascript.Imports.Internal.File,
  )
where

import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.ReadableStream
import GHC.Wasm
import Prelude

newtype File = File {unwrapFile :: JSVal}

foreign import javascript unsafe "$1 instanceof File"
  jsIsFile :: JSVal -> Bool

instance ToJSVal File where
  toJSVal = pure . unwrapFile

instance FromJSVal File where
  fromJSVal value =
    pure $
      if jsIsFile value
        then Just (File value)
        else Nothing

foreign import javascript unsafe "$1.stream()"
  jsFileStream :: File -> IO ReadableStream
