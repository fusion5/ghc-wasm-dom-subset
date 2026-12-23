module Javascript.Imports.Internal.File
  ( JSFile (..),
    jsFileName,
    jsFileType,
    jsFileLastModified,
    jsFileStream,
  )
where

import Data.Int (Int64)
import Data.Text (Text)
import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsCallFunction, jsWithGetProperty)
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.Primitives (JSMarshal (..), jsCloneJSVal)
import Javascript.Imports.Internal.ReadableStream
import Prelude

newtype JSFile = JSFile {jsFileToObject :: JSObject}

foreign import javascript unsafe "$1 instanceof File"
  jsIsFile :: JSVal -> Bool

instance JSMarshal JSFile where
  jsToJSVal (JSFile obj) = jsToJSVal obj
  jsFromJSVal value
    | jsIsFile value = Just . JSFile . JSObject <$> jsCloneJSVal value
    | otherwise = pure Nothing

jsFileName :: JSFile -> IO Text
jsFileName (JSFile (JSObject file)) =
  jsWithGetProperty file "name" jsFromJSValUnchecked

jsFileType :: JSFile -> IO Text
jsFileType (JSFile (JSObject file)) =
  jsWithGetProperty file "type" jsFromJSValUnchecked

jsFileLastModified :: JSFile -> IO Int64
jsFileLastModified (JSFile (JSObject file)) =
  round <$> jsWithGetProperty file "lastModified" (jsFromJSValUnchecked @Double)

jsFileStream :: JSFile -> IO JSReadableStream
jsFileStream (JSFile (JSObject file)) =
  JSReadableStream . JSObject <$> jsCallFunction file "stream" ()
