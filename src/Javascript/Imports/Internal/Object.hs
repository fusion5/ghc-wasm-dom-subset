module Javascript.Imports.Internal.Object
  ( module Javascript.Imports.Internal.Object,
  )
where

import Data.Text (Text)
import Data.Text qualified as T
import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Prelude

-- A value that satisfies jsIsObject
newtype Object = Object JSVal

instance ToJSVal Object where
  toJSVal (Object value) = pure value

instance FromJSVal Object where
  fromJSVal = pure . checkIfObject

foreign import javascript unsafe "$1[$2]"
  jsGetField :: Object -> JSString -> IO JSVal

foreign import javascript unsafe "$1[$2] = $3"
  jsSetField :: Object -> JSString -> JSVal -> IO ()

foreign import javascript unsafe "{}"
  jsEmptyObject :: IO Object

foreign import javascript unsafe "$1 !== null && (typeof $1 === 'object')"
  jsIsObject :: JSVal -> Bool

{- CR: Module placement asymmetry: `jsIsUndefined` lives here in `Internal.Object`,
while `jsIsNull` lives in `Internal.hs`. Both belong together (e.g. in `Internal.Primitives`
or `Internal.JSVal` / `Internal.hs`). -}
foreign import javascript unsafe "$1 === undefined"
  jsIsUndefined :: JSVal -> Bool

getField :: Object -> JSString -> IO (Maybe JSVal)
getField object field = do
  value <- jsGetField object field
  if jsIsUndefined value
    then pure Nothing
    else pure $ Just value

getObjectField :: (FromJSVal a) => Object -> Text -> IO (Maybe a)
getObjectField object fieldName = do
  maybeValue <- getField object (toJSString $ T.unpack fieldName)
  case maybeValue of
    Nothing -> pure Nothing
    Just value -> fromJSVal value

setObjectField :: (ToJSVal a) => Object -> Text -> a -> IO ()
setObjectField object fieldName value = do
  javascriptValue <- toJSVal value
  jsSetField object (toJSString $ T.unpack fieldName) javascriptValue

checkIfObject :: JSVal -> Maybe Object
checkIfObject jsValue =
  if jsIsObject jsValue
    then Just $ Object jsValue
    else Nothing
