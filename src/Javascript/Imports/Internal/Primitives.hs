{-# OPTIONS_GHC -Wno-orphans #-}

module Javascript.Imports.Internal.Primitives
  ( jsTextToJSString,
    jsStringToText,
  )
where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Wasm
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Prelude

jsTextToJSString :: Text -> JSString
jsTextToJSString = toJSString . T.unpack

jsStringToText :: JSString -> Text
jsStringToText = T.pack . fromJSString

foreign import javascript unsafe "$1"
  jsFromInt64 :: Int64 -> IO JSVal

foreign import javascript unsafe "typeof $1 === 'bigint' && $1 >= -9223372036854775808n && $1 <= 9223372036854775807n"
  jsIsInt64 :: JSVal -> Bool

foreign import javascript unsafe "$1"
  jsToInt64 :: JSVal -> Int64

instance ToJSVal Int64 where
  toJSVal = jsFromInt64

instance FromJSVal Int64 where
  fromJSVal value =
    pure $
      if jsIsInt64 value
        then Just $ jsToInt64 value
        else Nothing
