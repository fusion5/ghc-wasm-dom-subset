module Javascript.Imports.Internal.File
  ( JSFile (..),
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
import Javascript.Imports.Internal.DSL (jsWithGetProperty)
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.ReadableStream
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.FFI qualified as FFI
import Prelude

newtype JSFile = JSFile {jsFileToObject :: JSObject}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof File"
  jsIsFile :: JSVal -> Bool

instance FromJSVal JSFile where
  fromJSVal value =
    pure $
      if jsIsFile value
        then Just $ JSFile $ JSObject value
        else Nothing

jsFileName :: JSFile -> IO Text
jsFileName (JSFile (JSObject file)) =
  jsWithGetProperty file "name" (fromJSValUnchecked >=> evaluate)

jsFileType :: JSFile -> IO Text
jsFileType (JSFile (JSObject file)) =
  jsWithGetProperty file "type" (fromJSValUnchecked >=> evaluate)

jsFileLastModified :: JSFile -> IO Int64
jsFileLastModified (JSFile (JSObject file)) =
  round <$> jsWithGetProperty file "lastModified" (fromJSValUnchecked @Double)

jsFileStream :: JSFile -> IO JSReadableStream
jsFileStream (JSFile (JSObject file)) =
  JSReadableStream . JSObject <$> FFI.callFunction file "stream" ()
