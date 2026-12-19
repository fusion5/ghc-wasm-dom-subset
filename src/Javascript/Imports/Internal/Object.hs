module Javascript.Imports.Internal.Object
  ( module Javascript.Imports.Internal.Object,
  )
where

import Control.Monad (forM)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Wasm
import Javascript.Imports.Internal.Uint8Array
  ( checkIfUint8Array,
    mkJSUint8Array,
    toByteString,
    unwrapUint8Array,
  )
import Prelude

-- A value that satisfies jsIsObject
newtype Object = Object JSVal

foreign import javascript unsafe "$1[$2]"
  jsGetField :: Object -> JSString -> IO JSVal

foreign import javascript unsafe "$1[$2] = $3"
  jsSetField :: Object -> JSString -> JSVal -> IO ()

foreign import javascript unsafe "{}"
  jsEmptyObject :: IO Object

foreign import javascript unsafe "$1 !== null && (typeof $1 === 'object')"
  jsIsObject :: JSVal -> Bool

foreign import javascript unsafe "$1 === undefined"
  jsIsUndefined :: JSVal -> Bool

getField :: Object -> JSString -> IO (Maybe JSVal)
getField object field = do
  value <- jsGetField object field
  if jsIsUndefined value
    then pure Nothing
    else pure $ Just value

jsGetFieldObject :: Object -> JSString -> IO (Maybe Object)
jsGetFieldObject object field = do
  maybeValue <- getField object field
  pure $ maybeValue >>= checkIfObject

checkIfObject :: JSVal -> Maybe Object
checkIfObject jsValue =
  if jsIsObject jsValue
    then Just $ Object jsValue
    else Nothing

jsGetAttributeArray :: Object -> Text -> IO (Maybe ByteString)
jsGetAttributeArray object attributeName = do
  maybeValue <- getField object (toJSString $ T.unpack attributeName)
  forM (maybeValue >>= checkIfUint8Array) toByteString

jsSetAttributeArray :: Object -> Text -> ByteString -> IO ()
jsSetAttributeArray object attributeName bytes = do
  uint8Array <- mkJSUint8Array bytes
  jsSetField object (toJSString $ T.unpack attributeName) (unwrapUint8Array uint8Array)
