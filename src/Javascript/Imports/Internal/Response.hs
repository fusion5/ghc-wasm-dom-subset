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
    jsWithJSVal,
    jsWithNew,
  )
import Javascript.Imports.Internal.JSON (jsJSONStringToAeson)
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.ReadableStream (JSReadableStream)
import Javascript.Imports.Internal.Uint8Array
  ( JSUint8Array (..),
    jsByteArrayToJSUint8Array,
    jsUint8ArrayToByteArray,
  )
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.FFI qualified as FFI
import Miso.String qualified as MS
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
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof Response"
  jsIsResponse :: JSVal -> Bool

instance FromJSVal JSResponse where
  fromJSVal value =
    pure $
      if jsIsResponse value
        then Just $ JSResponse $ JSObject value
        else Nothing

populateFetchInit :: JSFetchOptions -> JSVal -> IO ()
populateFetchInit options initObj = do
  jsSetProperty initObj "method" (MS.ms (jsFetchMethod options))
  unless (null (jsFetchHeaders options)) $
    jsWithCreate $ \headersObj -> do
      forM_ (jsFetchHeaders options) $ \(key, value) ->
        jsSetProperty headersObj key (MS.ms value)
      jsSetProperty initObj "headers" headersObj
  setFetchBody initObj (jsFetchBody options)

setFetchBody :: JSVal -> Maybe JSFetchBody -> IO ()
setFetchBody _ Nothing = pure ()
setFetchBody initObj (Just (JSBodyText text)) =
  jsSetProperty initObj "body" (MS.ms text)
setFetchBody initObj (Just (JSBodyBytes bytes)) =
  jsWithJSVal (jsByteArrayToJSUint8Array bytes >>= toJSVal) $ \rawBytes ->
    jsSetProperty initObj "body" rawBytes
setFetchBody initObj (Just (JSBodyStream stream)) = do
  rawStream <- toJSVal stream
  jsSetProperty initObj "body" rawStream
  jsSetProperty initObj "duplex" ("half" :: MS.MisoString)
setFetchBody initObj (Just (JSBodyJSVal value)) =
  jsSetProperty initObj "body" value

jsFetch :: Text -> JSFetchOptions -> IO (Either JSFetchError JSResponse)
jsFetch url options = do
  result <- try @JSException $
    jsWithCreate $ \initObj -> do
      populateFetchInit options initObj
      jsWithCallGlobal "fetch" (MS.ms url, initObj) $ \promise ->
        JSResponse . JSObject <$> jsAwaitStrict promise
  pure $ first (JSFetchError . T.pack . show) result

jsResponseStatus :: JSResponse -> IO Int
jsResponseStatus (JSResponse (JSObject rawResponse)) =
  jsWithGetProperty rawResponse "status" fromJSValUnchecked

jsResponseOk :: JSResponse -> IO Bool
jsResponseOk (JSResponse (JSObject rawResponse)) =
  jsWithGetProperty rawResponse "ok" fromJSValUnchecked

jsResponseStatusText :: JSResponse -> IO Text
jsResponseStatusText (JSResponse (JSObject rawResponse)) =
  FFI.getProperty rawResponse "statusText" >>= fromJSValUnchecked

jsResponseUrl :: JSResponse -> IO Text
jsResponseUrl (JSResponse (JSObject rawResponse)) =
  FFI.getProperty rawResponse "url" >>= fromJSValUnchecked

jsResponseGetHeader :: JSResponse -> Text -> IO (Maybe Text)
jsResponseGetHeader (JSResponse (JSObject rawResponse)) headerName =
  jsWithGetProperty rawResponse "headers" $ \headers ->
    FFI.callFunction headers "get" [MS.ms headerName] >>= fromJSVal

jsResponseBody :: JSResponse -> IO (Maybe JSReadableStream)
jsResponseBody (JSResponse (JSObject rawResponse)) =
  FFI.getProperty rawResponse "body" >>= fromJSVal

jsResponseText :: JSResponse -> IO Text
jsResponseText (JSResponse (JSObject rawResponse)) =
  jsWithCallFunction rawResponse "text" () $ \promise ->
    jsAwaitStrict promise >>= fromJSValUnchecked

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
