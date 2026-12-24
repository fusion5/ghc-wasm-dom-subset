module Javascript.Imports.Internal.ReadableStream
  ( JSStreamError (..),
    JSReadableStream (..),
    jsCreateStream,
    jsReadableStreamReader,
    jsCancelStream,
    jsWithReadableStream,
    jsWithJSStream,
  )
where

import Control.Exception (SomeException, bracket, catch, evaluate, finally, try)
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Data.ByteString (ByteString)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Wasm
import Javascript.Imports.Internal.DSL
  ( jsAsyncCallback1,
    jsCallFunction,
    jsCallFunction_,
    jsNew,
    jsWithAwait,
    jsWithCallFunction,
    jsWithCreateWith,
    jsWithGetProperty,
    jsWithGlobal,
    jsWithJSVal,
  )
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.Primitives (JSMarshal (..), jsCheckedWrap)
import Javascript.Imports.Internal.StreamReader
  ( JSStreamReader (..),
    jsReaderRead,
    jsReaderReleaseLock,
  )
import Javascript.Imports.Internal.StreamReaderResult
  ( jsStreamReaderResultDone,
    jsStreamReaderResultValue,
  )
import Javascript.Imports.Internal.Uint8Array (JSUint8Array (..), jsByteArrayToJSUint8Array)
import Streaming.Prelude (Of, Stream, next, yield)
import Prelude

newtype JSStreamError = JSStreamError Text
  deriving (Show, Eq)

newtype JSReadableStream = JSReadableStream {jsReadableStreamToObject :: JSObject}

foreign import javascript unsafe "$1 instanceof ReadableStream"
  jsIsReadableStream :: JSVal -> IO Bool

instance JSMarshal JSReadableStream where
  jsToJSVal (JSReadableStream obj) = jsToJSVal obj
  jsFromJSVal = jsCheckedWrap jsIsReadableStream (JSReadableStream . JSObject)

jsCreateStream :: JSVal -> JSVal -> IO JSReadableStream
jsCreateStream jsPull jsCancel =
  jsWithCreateWith [("pull", jsPull), ("cancel", jsCancel)] $ \underlyingSource ->
    jsWithGlobal "ReadableStream" $ \readableStreamCtor ->
      JSReadableStream . JSObject <$> jsNew readableStreamCtor [underlyingSource]

jsReadableStreamReader :: JSReadableStream -> IO JSStreamReader
jsReadableStreamReader (JSReadableStream (JSObject readableStream)) =
  JSStreamReader . JSObject <$> jsCallFunction readableStream "getReader" ()

jsCancelStream :: JSReadableStream -> IO ()
jsCancelStream (JSReadableStream (JSObject readableStream)) =
  jsWithCallFunction readableStream "cancel" () $ \promise ->
    jsWithAwait promise (const (pure ()))

jsCancelStreamIfUnlocked :: JSReadableStream -> IO ()
jsCancelStreamIfUnlocked readableStream@(JSReadableStream (JSObject rawStream)) = do
  locked <- jsWithGetProperty rawStream "locked" jsFromJSValUnchecked
  unless locked $ jsCancelStream readableStream

jsEnqueue :: JSVal -> JSUint8Array -> IO ()
jsEnqueue controller (JSUint8Array (JSObject chunk)) =
  jsCallFunction_ controller "enqueue" [chunk]

jsClose :: JSVal -> IO ()
jsClose controller =
  jsCallFunction_ controller "close" ()

jsError :: JSVal -> JSVal -> IO ()
jsError controller err =
  jsCallFunction_ controller "error" [err]

jsNewError :: Text -> IO JSVal
jsNewError message =
  jsWithGlobal "Error" $ \errorCtor ->
    jsNew errorCtor [message]

readNextChunk :: JSStreamReader -> IO (Either JSException (Maybe JSVal))
readNextChunk reader = try @JSException $ do
  result <- jsReaderRead reader
  isDone <- jsStreamReaderResultDone result
  if isDone
    then pure Nothing
    else Just <$> jsStreamReaderResultValue result

-- | Acquires a reader lock on a 'JSReadableStream', passes its chunks as a
-- Haskell 'Stream' to the callback, and always releases the reader lock when
-- the callback exits (including on early termination such as @S.take@ or
-- exceptions).
jsWithReadableStream ::
  JSReadableStream ->
  (Stream (Of ByteString) (ExceptT JSStreamError IO) () -> IO a) ->
  IO a
jsWithReadableStream readableStream action =
  bracket acquireReader releaseReader (\readerResult -> action (buildStream readerResult) >>= evaluate)
  where
    acquireReader = try @JSException $ jsReadableStreamReader readableStream

    releaseReader (Left _exception) = pure ()
    releaseReader (Right reader) = jsReaderReleaseLock reader

    buildStream (Left exception) =
      lift $ throwE $ JSStreamError $ "buildStream: " <> T.pack (show exception)
    buildStream (Right reader) = readStreamChunks reader

    readStreamChunks reader =
      liftIO (readNextChunk reader) >>= handleReadResult reader

    handleReadResult _reader (Left exception) =
      lift $ throwE $ JSStreamError $ "handleReadResult: " <> T.pack (show exception)
    handleReadResult _reader (Right Nothing) = pure ()
    handleReadResult reader (Right (Just rawValue)) =
      liftIO (jsWithJSVal (pure rawValue) (jsFromJSVal @ByteString)) >>= handleChunk reader

    handleChunk _reader Nothing =
      lift $ throwE $ JSStreamError "ReadableStream yielded a non-Uint8Array chunk"
    handleChunk reader (Just chunk) = do
      yield chunk
      readStreamChunks reader

streamToJSStream :: Stream (Of ByteString) (ExceptT JSStreamError IO) () -> IO JSReadableStream
streamToJSStream initialStream = do
  streamRef <- newIORef initialStream
  callbacksRef <- newIORef Nothing
  jsPull <- jsAsyncCallback1 $ pullNextChunk streamRef callbacksRef
  jsCancel <- jsAsyncCallback1 $ \_reason -> releaseStreamCallbacks streamRef callbacksRef
  writeIORef callbacksRef $ Just [jsPull, jsCancel]
  jsCreateStream jsPull jsCancel
  where
    releaseStreamCallbacks streamRef callbacksRef = do
      writeIORef streamRef (pure ())
      maybeCallbacks <- atomicModifyIORef' callbacksRef (Nothing,)
      mapM_ (mapM_ freeJSVal) maybeCallbacks

    pullNextChunk streamRef callbacksRef controller =
      stepStream streamRef callbacksRef controller
        `catch` handleUnexpectedException streamRef callbacksRef controller

    stepStream streamRef callbacksRef controller = do
      currentStream <- readIORef streamRef
      stepResult <- runExceptT $ next currentStream
      handleStepResult streamRef callbacksRef controller stepResult

    handleStepResult streamRef callbacksRef controller (Left streamError) =
      (mkJSErrorValue streamError >>= jsError controller)
        `finally` releaseStreamCallbacks streamRef callbacksRef
    handleStepResult streamRef callbacksRef controller (Right (Left ())) =
      jsClose controller
        `finally` releaseStreamCallbacks streamRef callbacksRef
    handleStepResult streamRef _callbacksRef controller (Right (Right (chunk, nextStream))) = do
      jsByteArrayToJSUint8Array chunk >>= jsEnqueue controller
      writeIORef streamRef nextStream

    handleUnexpectedException ::
      IORef (Stream (Of ByteString) (ExceptT JSStreamError IO) ()) ->
      IORef (Maybe [JSVal]) ->
      JSVal ->
      SomeException ->
      IO ()
    handleUnexpectedException streamRef callbacksRef controller exception =
      ( mkJSErrorValue
          (JSStreamError ("handleUnexpectedException" <> T.pack (show exception)))
          >>= jsError controller
      )
        `finally` releaseStreamCallbacks streamRef callbacksRef

    mkJSErrorValue :: JSStreamError -> IO JSVal
    mkJSErrorValue (JSStreamError message) = jsNewError message

-- | Creates a JavaScript 'JSReadableStream' from a Haskell 'Stream' and ensures
-- it is cancelled (if not locked) when the callback exits or throws, freeing
-- the underlying JSFFI callbacks.
jsWithJSStream ::
  Stream (Of ByteString) (ExceptT JSStreamError IO) () ->
  (JSReadableStream -> IO a) ->
  IO a
jsWithJSStream stream action =
  bracket (streamToJSStream stream) cancelStreamQuietly (\readableStream -> action readableStream >>= evaluate)
  where
    cancelStreamQuietly readableStream =
      jsCancelStreamIfUnlocked readableStream `catch` ignoreJSException

    ignoreJSException :: JSException -> IO ()
    ignoreJSException _exception = pure ()
