module Javascript.Imports.Internal.Object
  ( module Javascript.Imports.Internal.Object,
  )
where

import GHC.Wasm
import Prelude

-- A value that satisfies jsIsObject
newtype Object = Object JSVal

foreign import javascript unsafe "$1[$2]"
  jsGetField :: Object -> JSString -> JSVal

foreign import javascript unsafe "$1[$2] = $3"
  jsSetField :: Object -> JSString -> JSVal -> IO ()

foreign import javascript unsafe "{}"
  jsEmptyObject :: IO Object

foreign import javascript unsafe "$1 !== null && (typeof $1 === 'object')"
  jsIsObject :: JSVal -> Bool

foreign import javascript unsafe "$1 === undefined"
  jsIsUndefined :: JSVal -> Bool

getField :: Object -> JSString -> Maybe JSVal
getField obj field =
  if jsIsUndefined x
    then Nothing
    else Just x
  where
    x = jsGetField obj field

jsGetFieldObject :: Object -> JSString -> Maybe Object
jsGetFieldObject o field = getField o field >>= checkIfObject

checkIfObject :: JSVal -> Maybe Object
checkIfObject jsValue =
  if jsIsObject jsValue
    then Just $ Object jsValue
    else Nothing
