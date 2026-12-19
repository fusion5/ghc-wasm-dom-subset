module Javascript.Imports.Internal.Object
  ( module Javascript.Imports.Internal.Object,
  )
where

import GHC.Wasm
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
