module Javascript.Imports.Internal.JSON
  ( jsAesonToJSONString,
    jsJSONStringToAeson,
    jsJSONParse,
    jsJSONStringify,
    jsAesonToJSVal,
    jsValToAeson,
  )
where

import Data.Aeson qualified as Aeson
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as BSL
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Wasm
import Javascript.Imports.Internal.DSL (jsCallFunction, jsWithGlobal, jsWithJSVal)
import Javascript.Imports.Internal.Primitives
  ( jsIsUndefined,
    jsStringToUtf8ByteString,
    jsUtf8ByteStringToJSString,
  )
import Prelude

-- | Parses a JSON-formatted 'JSString' into a live JavaScript value via @JSON.parse@.
jsJSONParse :: JSString -> IO JSVal
jsJSONParse javascriptString =
  jsWithGlobal "JSON" $ \json ->
    jsCallFunction json "parse" [jsUnwrapJSString javascriptString]

-- | Serializes a live JavaScript value into a JSON-formatted 'JSString' via @JSON.stringify@.
jsJSONStringify :: JSVal -> IO JSString
jsJSONStringify value =
  jsWithGlobal "JSON" $ \json ->
    JSString <$> jsCallFunction json "stringify" [value]

-- | Decodes a JSON-formatted 'JSString' (e.g. from @response.text()@ or @localStorage@)
-- directly into a Haskell value using Aeson, without calling @JSON.parse@ in JavaScript.
jsJSONStringToAeson :: (Aeson.FromJSON a) => JSString -> IO (Either Text a)
jsJSONStringToAeson javascriptString = do
  bytes <- jsStringToUtf8ByteString javascriptString
  pure $ first T.pack $ Aeson.eitherDecodeStrict' bytes

-- | Encodes a Haskell value as a JSON-formatted 'JSString' using Aeson, without
-- calling @JSON.parse@ in JavaScript.
jsAesonToJSONString :: (Aeson.ToJSON a) => a -> IO JSString
jsAesonToJSONString value =
  jsUtf8ByteStringToJSString $ BSL.toStrict $ Aeson.encode value

-- | Converts a Haskell value into a live JavaScript value by encoding it with
-- 'jsAesonToJSONString' and parsing it in JavaScript via 'jsJSONParse'.
jsAesonToJSVal :: (Aeson.ToJSON a) => a -> IO JSVal
jsAesonToJSVal value =
  jsWithJSVal (jsUnwrapJSString <$> jsAesonToJSONString value) $ \rawJsonString ->
    jsJSONParse (JSString rawJsonString)

-- | Converts a live JavaScript value (such as a JS object or array) into a Haskell
-- value by serializing it via 'jsJSONStringify' and decoding with 'jsJSONStringToAeson'.
jsValToAeson :: (Aeson.FromJSON a) => JSVal -> IO (Either Text a)
jsValToAeson javascriptValue =
  jsWithJSVal (jsUnwrapJSString <$> jsJSONStringify javascriptValue) $ \rawJsonString -> do
    undefinedValue <- jsIsUndefined rawJsonString
    if undefinedValue
      then pure $ Left "JSON.stringify returned undefined"
      else jsJSONStringToAeson (JSString rawJsonString)
