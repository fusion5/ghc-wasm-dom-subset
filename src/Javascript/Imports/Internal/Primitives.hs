module Javascript.Imports.Internal.Primitives
  ( module Javascript.Imports.Internal.Primitives,
  )
where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Prelude

foreign import javascript unsafe "typeof $1 === 'string'"
  jsIsString :: JSVal -> Bool

foreign import javascript unsafe "typeof $1 === 'boolean'"
  jsIsBoolean :: JSVal -> Bool

{- CR: `jsToBoolean` is unused anywhere in the project (hidden from
`-Wunused-top-binds` by the module self-export). -}
foreign import javascript unsafe "Boolean($1)"
  jsToBoolean :: JSVal -> Bool

{- CR: Naming is inconsistent with `jsToInt`/`jsToInt64`/`jsToDouble` (likely
because `jsToBoolean` was taken above). Also, these identity coercions on
immutable JS primitives (`jsValToBool`, `jsToInt`, `jsToInt64`, `jsToDouble`)
don't need `IO`. -}
foreign import javascript unsafe "$1"
  jsValToBool :: JSVal -> IO Bool

foreign import javascript unsafe "Boolean($1)"
  jsFromBool :: Bool -> IO JSVal

foreign import javascript unsafe "$1"
  jsFromInt :: Int -> IO JSVal

{- CR: Worth adding a brief comment noting that `Int` is 32-bit on `wasm32`,
since readers on 64-bit native GHC may wonder why `FromJSVal Int` checks the
32-bit signed range. -}
foreign import javascript unsafe "typeof $1 === 'number' && Number.isInteger($1) && $1 >= -2147483648 && $1 <= 2147483647"
  jsIsInt32 :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsToInt :: JSVal -> IO Int

foreign import javascript unsafe "$1"
  jsFromInt64 :: Int64 -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'bigint' && $1 >= -9223372036854775808n && $1 <= 9223372036854775807n"
  jsIsInt64 :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsToInt64 :: JSVal -> IO Int64

foreign import javascript unsafe "$1"
  jsFromDouble :: Double -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'number'"
  jsIsNumber :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsToDouble :: JSVal -> IO Double

instance ToJSVal JSVal where
  toJSVal = pure

instance FromJSVal JSVal where
  fromJSVal = pure . Just

instance ToJSVal JSString where
  toJSVal = pure . unwrapJSString

instance FromJSVal JSString where
  fromJSVal value =
    pure $
      if jsIsString value
        then Just (JSString value)
        else Nothing

instance ToJSVal Text where
  toJSVal text = pure $ unwrapJSString $ toJSString $ T.unpack text

instance FromJSVal Text where
  fromJSVal value =
    pure $
      if jsIsString value
        then Just $ T.pack $ fromJSString $ JSString value
        else Nothing

instance ToJSVal Bool where
  toJSVal = jsFromBool

instance FromJSVal Bool where
  fromJSVal value =
    if jsIsBoolean value
      then Just <$> jsValToBool value
      else pure Nothing

instance ToJSVal Int where
  toJSVal = jsFromInt

instance FromJSVal Int where
  fromJSVal value =
    if jsIsInt32 value
      then Just <$> jsToInt value
      else pure Nothing

instance ToJSVal Int64 where
  toJSVal = jsFromInt64

instance FromJSVal Int64 where
  fromJSVal value =
    if jsIsInt64 value
      then Just <$> jsToInt64 value
      else pure Nothing

instance ToJSVal Double where
  toJSVal = jsFromDouble

instance FromJSVal Double where
  fromJSVal value =
    if jsIsNumber value
      then Just <$> jsToDouble value
      else pure Nothing
