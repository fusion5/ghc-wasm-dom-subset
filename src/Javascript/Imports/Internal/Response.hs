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

import Control.Exception (evaluate, finally, try)
import Control.Monad (forM_, unless)
import Data.Aeson qualified as Aeson
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Wasm
import Javascript.Imports.Internal.JSON (decodeJSString)
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.ReadableStream (ReadableStream)
import Javascript.Imports.Internal.Uint8Array
  ( JSUint8Array (..),
    byteStringToJSUint8Array,
    jsUint8ArrayToByteString,
  )
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.DSL qualified as DSL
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

buildFetchInit :: FetchOptions -> IO DSL.Object
buildFetchInit options = do
  initObj <- DSL.create
  DSL.setProp "method" (MS.ms (fetchMethod options)) initObj
  unless (null (fetchHeaders options)) $ do
    headersObj <- DSL.create
    forM_ (fetchHeaders options) $ \(key, value) ->
      DSL.setProp (MS.ms key) (MS.ms value) headersObj
    DSL.setProp "headers" (DSL.unObject headersObj) initObj
    DSL.freeJSVal (DSL.unObject headersObj)
  case fetchBody options of
    Nothing -> pure ()
    Just (BodyText text) ->
      DSL.setProp "body" (MS.ms text) initObj
    Just (BodyBytes bytes) -> do
      uint8Array <- byteStringToJSUint8Array bytes
      rawBytes <- toJSVal uint8Array
      DSL.setProp "body" rawBytes initObj
      DSL.freeJSVal rawBytes
    Just (BodyStream stream) -> do
      rawStream <- toJSVal stream
      DSL.setProp "body" rawStream initObj
      DSL.setProp "duplex" ("half" :: MS.MisoString) initObj
    Just (BodyJSVal value) ->
      DSL.setProp "body" value initObj
  pure initObj

awaitStrict :: JSVal -> IO JSVal
awaitStrict promise = (DSL.await promise >>= evaluate) `finally` DSL.freeJSVal promise

jsFetch :: Text -> FetchOptions -> IO (Either FetchError Response)
jsFetch url options = do
  initObj <- buildFetchInit options
  result <- try @JSException $ do
    promise <-
      DSL.jsg2 "fetch" (MS.ms url) (DSL.unObject initObj)
        `finally` DSL.freeJSVal (DSL.unObject initObj)
    rawResponse <- awaitStrict promise
    pure $ Response $ Object rawResponse
  pure $ first (FetchError . T.pack . show) result

jsResponseStatus :: Response -> IO Int
jsResponseStatus (Response (Object rawResponse)) = do
  statusVal <- FFI.getProperty rawResponse "status"
  status <- DSL.fromJSValUnchecked statusVal
  DSL.freeJSVal statusVal
  pure status

jsResponseOk :: Response -> IO Bool
jsResponseOk (Response (Object rawResponse)) = do
  okVal <- FFI.getProperty rawResponse "ok"
  ok <- DSL.fromJSValUnchecked okVal
  DSL.freeJSVal okVal
  pure ok

jsResponseStatusText :: Response -> IO Text
jsResponseStatusText (Response (Object rawResponse)) =
  FFI.getProperty rawResponse "statusText" >>= DSL.fromJSValUnchecked

jsResponseUrl :: Response -> IO Text
jsResponseUrl (Response (Object rawResponse)) =
  FFI.getProperty rawResponse "url" >>= DSL.fromJSValUnchecked

jsResponseGetHeader :: Response -> Text -> IO (Maybe Text)
jsResponseGetHeader (Response (Object rawResponse)) headerName = do
  headers <- FFI.getProperty rawResponse "headers"
  headerVal <- FFI.callFunction headers "get" [MS.ms headerName] `finally` DSL.freeJSVal headers
  fromJSVal headerVal

jsResponseBody :: Response -> IO (Maybe ReadableStream)
jsResponseBody (Response (Object rawResponse)) =
  FFI.getProperty rawResponse "body" >>= fromJSVal

jsResponseText :: Response -> IO Text
jsResponseText (Response (Object rawResponse)) = do
  promise <- FFI.callFunction rawResponse "text" ()
  textVal <- awaitStrict promise
  DSL.fromJSValUnchecked textVal

jsResponseBytes :: Response -> IO ByteString
jsResponseBytes (Response (Object rawResponse)) = do
  promise <- FFI.callFunction rawResponse "arrayBuffer" ()
  arrayBuffer <- awaitStrict promise
  uint8Ctor <- DSL.jsg "Uint8Array"
  rawUint8 <-
    DSL.new uint8Ctor [arrayBuffer]
      `finally` (DSL.freeJSVal uint8Ctor >> DSL.freeJSVal arrayBuffer)
  jsUint8ArrayToByteString (JSUint8Array (Object rawUint8))
    `finally` DSL.freeJSVal rawUint8

jsResponseAeson :: (Aeson.FromJSON a) => Response -> IO (Either Text a)
jsResponseAeson (Response (Object rawResponse)) = do
  promise <- FFI.callFunction rawResponse "text" ()
  textVal <- awaitStrict promise
  decodeJSString (JSString textVal) `finally` DSL.freeJSVal textVal
