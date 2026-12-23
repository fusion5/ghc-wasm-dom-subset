module Javascript.Imports.Internal.Response
  ( JSFetchError (..),
    JSFetchBody (..),
    JSFetchOptions (..),
    jsDefaultFetchOptions,
    JSResponse (..),
    jsFetch,
    jsResponseStatus,
    jsResponseOk,
    jsResponseStatusText,
    jsResponseUrl,
    jsResponseGetHeader,
    jsResponseBody,
    jsResponseText,
    jsResponseBytes,
    jsResponseAeson,
  )
where

import Control.Exception (try)
import Control.Monad (forM_, unless)
import Data.Aeson qualified as Aeson
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Wasm
import Javascript.Imports.Internal.DSL
  ( jsAwaitStrict,
    jsSetProperty,
    jsWithAwait,
    jsWithCallFunction,
    jsWithCallGlobal,
    jsWithCreate,
    jsWithGetProperty,
    jsWithGlobal,
    jsWithNew,
  )
import Javascript.Imports.Internal.JSON (jsJSONStringToAeson)
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.ReadableStream (JSReadableStream)
import Javascript.Imports.Internal.Uint8Array
  ( JSUint8Array (..),
    jsUint8ArrayToByteArray,
  )
import Javascript.Imports.Internal.Primitives (JSMarshal (..), jsCloneJSVal)
import Prelude

newtype JSFetchError = JSFetchError Text
  deriving (Show, Eq)

data JSFetchBody
  = JSBodyText Text
  | JSBodyBytes ByteString
  | JSBodyStream JSReadableStream
  | JSBodyJSVal JSVal

data JSFetchOptions = JSFetchOptions
  { jsFetchMethod :: Text,
    jsFetchHeaders :: [(Text, Text)],
    jsFetchBody :: Maybe JSFetchBody
  }

jsDefaultFetchOptions :: JSFetchOptions
jsDefaultFetchOptions =
  JSFetchOptions
    { jsFetchMethod = "GET",
      jsFetchHeaders = [],
      jsFetchBody = Nothing
    }

newtype JSResponse = JSResponse {jsResponseToObject :: JSObject}

foreign import javascript unsafe "$1 instanceof Response"
  jsIsResponse :: JSVal -> Bool

instance JSMarshal JSResponse where
  jsToJSVal (JSResponse obj) = jsToJSVal obj
  jsFromJSVal value
    | jsIsResponse value = Just . JSResponse . JSObject <$> jsCloneJSVal value
    | otherwise = pure Nothing

populateFetchInit :: JSFetchOptions -> JSVal -> IO ()
populateFetchInit options initObj = do
  jsSetProperty initObj "method" (jsFetchMethod options)
  unless (null (jsFetchHeaders options)) $
    jsWithCreate $ \headersObj -> do
      forM_ (jsFetchHeaders options) $ \(key, value) ->
        jsSetProperty headersObj key value
      jsSetProperty initObj "headers" headersObj
  setFetchBody initObj (jsFetchBody options)

setFetchBody :: JSVal -> Maybe JSFetchBody -> IO ()
setFetchBody _ Nothing = pure ()
setFetchBody initObj (Just (JSBodyText text)) =
  jsSetProperty initObj "body" text
setFetchBody initObj (Just (JSBodyBytes bytes)) =
  jsSetProperty initObj "body" bytes
setFetchBody initObj (Just (JSBodyStream stream)) = do
  jsSetProperty initObj "body" stream
  jsSetProperty initObj "duplex" ("half" :: Text)
setFetchBody initObj (Just (JSBodyJSVal value)) =
  jsSetProperty initObj "body" value

jsFetch :: Text -> JSFetchOptions -> IO (Either JSFetchError JSResponse)
jsFetch url options = do
  result <- try @JSException $
    jsWithCreate $ \initObj -> do
      populateFetchInit options initObj
      jsWithCallGlobal "fetch" (url, initObj) $ \promise ->
        JSResponse . JSObject <$> jsAwaitStrict promise
  pure $ first (JSFetchError . T.pack . show) result

jsResponseStatus :: JSResponse -> IO Int
jsResponseStatus (JSResponse (JSObject rawResponse)) =
  jsWithGetProperty rawResponse "status" jsFromJSValUnchecked

jsResponseOk :: JSResponse -> IO Bool
jsResponseOk (JSResponse (JSObject rawResponse)) =
  jsWithGetProperty rawResponse "ok" jsFromJSValUnchecked

jsResponseStatusText :: JSResponse -> IO Text
jsResponseStatusText (JSResponse (JSObject rawResponse)) =
  jsWithGetProperty rawResponse "statusText" jsFromJSValUnchecked

jsResponseUrl :: JSResponse -> IO Text
jsResponseUrl (JSResponse (JSObject rawResponse)) =
  jsWithGetProperty rawResponse "url" jsFromJSValUnchecked

jsResponseGetHeader :: JSResponse -> Text -> IO (Maybe Text)
jsResponseGetHeader (JSResponse (JSObject rawResponse)) headerName =
  jsWithGetProperty rawResponse "headers" $ \headers ->
    jsWithCallFunction headers "get" [headerName] jsFromJSValUnchecked

jsResponseBody :: JSResponse -> IO (Maybe JSReadableStream)
jsResponseBody (JSResponse (JSObject rawResponse)) =
  jsWithGetProperty rawResponse "body" jsFromJSVal

jsResponseText :: JSResponse -> IO Text
jsResponseText (JSResponse (JSObject rawResponse)) =
  jsWithCallFunction rawResponse "text" () $ \promise ->
    jsWithAwait promise jsFromJSValUnchecked

jsResponseBytes :: JSResponse -> IO ByteString
jsResponseBytes (JSResponse (JSObject rawResponse)) =
  jsWithCallFunction rawResponse "arrayBuffer" () $ \promise ->
    jsWithAwait promise $ \arrayBuffer ->
      jsWithGlobal "Uint8Array" $ \uint8Ctor ->
        jsWithNew uint8Ctor [arrayBuffer] $ \rawUint8 ->
          jsUint8ArrayToByteArray (JSUint8Array (JSObject rawUint8))

jsResponseAeson :: (Aeson.FromJSON a) => JSResponse -> IO (Either Text a)
jsResponseAeson (JSResponse (JSObject rawResponse)) =
  jsWithCallFunction rawResponse "text" () $ \promise ->
    jsWithAwait promise (jsJSONStringToAeson . JSString)
