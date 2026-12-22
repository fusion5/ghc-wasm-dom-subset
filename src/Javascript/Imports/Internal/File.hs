module Javascript.Imports.Internal.File
  ( File (..),
    jsFileName,
    jsFileType,
    jsFileLastModified,
    jsFileStream,
  )
where

import Control.Exception (evaluate)
import Control.Monad ((>=>))
import Data.Int (Int64)
import Data.Text (Text)
import GHC.Wasm
import Javascript.Imports.Internal.DSL (withGetProperty)
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.ReadableStream
import Miso.DSL (FromJSVal (..), ToJSVal (..))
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

jsFileName :: File -> IO Text
jsFileName (File (Object file)) =
  withGetProperty file "name" (fromJSValUnchecked >=> evaluate)

jsFileType :: File -> IO Text
jsFileType (File (Object file)) =
  withGetProperty file "type" (fromJSValUnchecked >=> evaluate)

jsFileLastModified :: File -> IO Int64
jsFileLastModified (File (Object file)) =
  round <$> withGetProperty file "lastModified" (fromJSValUnchecked @Double)

jsFileStream :: File -> IO ReadableStream
jsFileStream (File (Object file)) =
  ReadableStream . Object <$> FFI.callFunction file "stream" ()
