module Javascript.Imports.Internal.Response
  ( FetchError (..),
    FetchBody (..),
    FetchOptions (..),
    defaultFetchOptions,
    Response (..),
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
  ( awaitStrict,
    jsSetProperty,
    withAwait,
    withCallFunction,
    withCallGlobal,
    withCreate,
    withGetProperty,
    withGlobal,
    withJSVal,
    withNew,
  )
import Javascript.Imports.Internal.JSON (decodeJSString)
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.ReadableStream (ReadableStream)
import Javascript.Imports.Internal.Uint8Array
  ( JSUint8Array (..),
    byteStringToJSUint8Array,
    jsUint8ArrayToByteString,
  )
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.FFI qualified as FFI
import Miso.String qualified as MS
import Prelude

newtype FetchError = FetchError Text
  deriving (Show, Eq)

data FetchBody
  = BodyText Text
  | BodyBytes ByteString
  | BodyStream ReadableStream
  | BodyJSVal JSVal

data FetchOptions = FetchOptions
  { fetchMethod :: Text,
    fetchHeaders :: [(Text, Text)],
    fetchBody :: Maybe FetchBody
  }

defaultFetchOptions :: FetchOptions
defaultFetchOptions =
  FetchOptions
    { fetchMethod = "GET",
      fetchHeaders = [],
      fetchBody = Nothing
    }

newtype Response = Response {responseToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof Response"
  jsIsResponse :: JSVal -> Bool

instance FromJSVal Response where
  fromJSVal value =
    pure $
      if jsIsResponse value
        then Just $ Response $ Object value
        else Nothing

populateFetchInit :: FetchOptions -> JSVal -> IO ()
populateFetchInit options initObj = do
  jsSetProperty initObj "method" (MS.ms (fetchMethod options))
  unless (null (fetchHeaders options)) $
    withCreate $ \headersObj -> do
      forM_ (fetchHeaders options) $ \(key, value) ->
        jsSetProperty headersObj key (MS.ms value)
      jsSetProperty initObj "headers" headersObj
  setFetchBody initObj (fetchBody options)

setFetchBody :: JSVal -> Maybe FetchBody -> IO ()
setFetchBody _ Nothing = pure ()
setFetchBody initObj (Just (BodyText text)) =
  jsSetProperty initObj "body" (MS.ms text)
setFetchBody initObj (Just (BodyBytes bytes)) =
  withJSVal (byteStringToJSUint8Array bytes >>= toJSVal) $ \rawBytes ->
    jsSetProperty initObj "body" rawBytes
setFetchBody initObj (Just (BodyStream stream)) = do
  rawStream <- toJSVal stream
  jsSetProperty initObj "body" rawStream
  jsSetProperty initObj "duplex" ("half" :: MS.MisoString)
setFetchBody initObj (Just (BodyJSVal value)) =
  jsSetProperty initObj "body" value

jsFetch :: Text -> FetchOptions -> IO (Either FetchError Response)
jsFetch url options = do
  result <- try @JSException $
    withCreate $ \initObj -> do
      populateFetchInit options initObj
      withCallGlobal "fetch" (MS.ms url, initObj) $ \promise ->
        Response . Object <$> awaitStrict promise
  pure $ first (FetchError . T.pack . show) result

jsResponseStatus :: Response -> IO Int
jsResponseStatus (Response (Object rawResponse)) =
  withGetProperty rawResponse "status" fromJSValUnchecked

jsResponseOk :: Response -> IO Bool
jsResponseOk (Response (Object rawResponse)) =
  withGetProperty rawResponse "ok" fromJSValUnchecked

jsResponseStatusText :: Response -> IO Text
jsResponseStatusText (Response (Object rawResponse)) =
  FFI.getProperty rawResponse "statusText" >>= fromJSValUnchecked

jsResponseUrl :: Response -> IO Text
jsResponseUrl (Response (Object rawResponse)) =
  FFI.getProperty rawResponse "url" >>= fromJSValUnchecked

jsResponseGetHeader :: Response -> Text -> IO (Maybe Text)
jsResponseGetHeader (Response (Object rawResponse)) headerName =
  withGetProperty rawResponse "headers" $ \headers ->
    FFI.callFunction headers "get" [MS.ms headerName] >>= fromJSVal

jsResponseBody :: Response -> IO (Maybe ReadableStream)
jsResponseBody (Response (Object rawResponse)) =
  FFI.getProperty rawResponse "body" >>= fromJSVal

jsResponseText :: Response -> IO Text
jsResponseText (Response (Object rawResponse)) =
  withCallFunction rawResponse "text" () $ \promise ->
    awaitStrict promise >>= fromJSValUnchecked

jsResponseBytes :: Response -> IO ByteString
jsResponseBytes (Response (Object rawResponse)) =
  withCallFunction rawResponse "arrayBuffer" () $ \promise ->
    withAwait promise $ \arrayBuffer ->
      withGlobal "Uint8Array" $ \uint8Ctor ->
        withNew uint8Ctor [arrayBuffer] $ \rawUint8 ->
          jsUint8ArrayToByteString (JSUint8Array (Object rawUint8))

jsResponseAeson :: (Aeson.FromJSON a) => Response -> IO (Either Text a)
jsResponseAeson (Response (Object rawResponse)) =
  withCallFunction rawResponse "text" () $ \promise ->
    withAwait promise (decodeJSString . JSString)
