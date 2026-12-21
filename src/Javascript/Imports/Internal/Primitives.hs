{-# OPTIONS_GHC -Wno-orphans #-}

module Javascript.Imports.Internal.Primitives
  ( textToJSString,
    jsStringToText,
  )
where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Miso.DSL qualified as DSL
import Prelude

textToJSString :: Text -> JSString
textToJSString = toJSString . T.unpack

jsStringToText :: JSString -> Text
jsStringToText = T.pack . fromJSString

foreign import javascript unsafe "typeof $1 === 'string'"
  jsIsString :: JSVal -> Bool

foreign import javascript unsafe "typeof $1 === 'boolean'"
  jsIsBoolean :: JSVal -> Bool

-- On wasm32, Haskell `Int` is 32-bit signed, so check the signed 32-bit integer range.
foreign import javascript unsafe "typeof $1 === 'number' && Number.isInteger($1) && $1 >= -2147483648 && $1 <= 2147483647"
  jsIsInt32 :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsFromInt64 :: Int64 -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'bigint' && $1 >= -9223372036854775808n && $1 <= 9223372036854775807n"
  jsIsInt64 :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsToInt64 :: JSVal -> Int64

foreign import javascript unsafe "typeof $1 === 'number'"
  jsIsNumber :: JSVal -> Bool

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
  toJSVal = DSL.toJSVal

instance FromJSVal Text where
  fromJSVal value =
    if jsIsString value
      then Just <$> DSL.fromJSValUnchecked value
      else pure Nothing

instance ToJSVal Bool where
  toJSVal = DSL.toJSVal

instance FromJSVal Bool where
  fromJSVal value =
    if jsIsBoolean value
      then Just <$> DSL.fromJSValUnchecked value
      else pure Nothing

instance ToJSVal Int where
  toJSVal = DSL.toJSVal

instance FromJSVal Int where
  fromJSVal value =
    if jsIsInt32 value
      then Just <$> DSL.fromJSValUnchecked value
      else pure Nothing

instance ToJSVal Int64 where
  toJSVal = jsFromInt64

instance FromJSVal Int64 where
  fromJSVal value =
    pure $
      if jsIsInt64 value
        then Just $ jsToInt64 value
        else Nothing

instance ToJSVal Double where
  toJSVal = DSL.toJSVal

instance FromJSVal Double where
  fromJSVal value =
    if jsIsNumber value
      then Just <$> DSL.fromJSValUnchecked value
      else pure Nothing
