{-# OPTIONS_GHC -Wno-orphans #-}

module Javascript.Imports.Internal.Primitives
  ( textToJSString,
    jsStringToText,
    jsIsUndefined,
  )
where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Prelude

textToJSString :: Text -> JSString
textToJSString = toJSString . T.unpack

jsStringToText :: JSString -> Text
jsStringToText = T.pack . fromJSString

foreign import javascript unsafe "$1 === undefined"
  jsIsUndefined :: JSVal -> Bool

foreign import javascript unsafe "typeof $1 === 'string'"
  jsIsString :: JSVal -> Bool

foreign import javascript unsafe "typeof $1 === 'boolean'"
  jsIsBoolean :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsToBool :: JSVal -> Bool

foreign import javascript unsafe "Boolean($1)"
  jsFromBool :: Bool -> IO JSVal

foreign import javascript unsafe "$1"
  jsFromInt :: Int -> IO JSVal

-- On wasm32, Haskell `Int` is 32-bit signed, so check the signed 32-bit integer range.
foreign import javascript unsafe "typeof $1 === 'number' && Number.isInteger($1) && $1 >= -2147483648 && $1 <= 2147483647"
  jsIsInt32 :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsToInt :: JSVal -> Int

foreign import javascript unsafe "$1"
  jsFromInt64 :: Int64 -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'bigint' && $1 >= -9223372036854775808n && $1 <= 9223372036854775807n"
  jsIsInt64 :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsToInt64 :: JSVal -> Int64

foreign import javascript unsafe "$1"
  jsFromDouble :: Double -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'number'"
  jsIsNumber :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsToDouble :: JSVal -> Double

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
  toJSVal = pure . unwrapJSString . textToJSString

instance FromJSVal Text where
  fromJSVal value =
    pure $
      if jsIsString value
        then Just $ jsStringToText $ JSString value
        else Nothing

instance ToJSVal Bool where
  toJSVal = jsFromBool

instance FromJSVal Bool where
  fromJSVal value =
    pure $
      if jsIsBoolean value
        then Just $ jsToBool value
        else Nothing

instance ToJSVal Int where
  toJSVal = jsFromInt

instance FromJSVal Int where
  fromJSVal value =
    pure $
      if jsIsInt32 value
        then Just $ jsToInt value
        else Nothing

instance ToJSVal Int64 where
  toJSVal = jsFromInt64

instance FromJSVal Int64 where
  fromJSVal value =
    pure $
      if jsIsInt64 value
        then Just $ jsToInt64 value
        else Nothing

instance ToJSVal Double where
  toJSVal = jsFromDouble

instance FromJSVal Double where
  fromJSVal value =
    pure $
      if jsIsNumber value
        then Just $ jsToDouble value
        else Nothing
