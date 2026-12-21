module Javascript.Imports.Internal.ReadableStream
  ( StreamError (..),
    ReadableStream (..),
    jsCreateStream,
    jsReadableStreamReader,
    jsCancelStream,
    jsStreamToStream,
    streamToJSStream,
    withReadableStream,
    withJSStream,
  )
where

import Control.Exception (SomeException, bracket, catch, finally, try)
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Data.ByteString (ByteString)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.StreamReader
  ( StreamReader (..),
    jsReaderRead,
    jsReaderReleaseLock,
  )
import Javascript.Imports.Internal.StreamReaderResult
  ( jsStreamReaderResultDone,
    jsStreamReaderResultValue,
  )
import Javascript.Imports.Internal.Uint8Array (JSUint8Array (..), byteStringToJSUint8Array)
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Miso.String qualified as MS
import Prelude
import Streaming.Prelude (Of, Stream, next, yield)

newtype StreamError = StreamError Text
  deriving (Show, Eq)

newtype ReadableStream = ReadableStream {readableStreamToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof ReadableStream"
  jsIsReadableStream :: JSVal -> Bool

instance FromJSVal ReadableStream where
  fromJSVal value =
    pure $
      if jsIsReadableStream value
        then Just $ ReadableStream $ Object value
        else Nothing

jsCreateStream :: JSVal -> JSVal -> IO ReadableStream
jsCreateStream jsPull jsCancel = do
  underlyingSource <- DSL.createWith [("pull", jsPull), ("cancel", jsCancel)]
  readableStreamCtor <- DSL.jsg "ReadableStream"
  stream <- DSL.new readableStreamCtor [DSL.unObject underlyingSource]
  DSL.freeJSVal readableStreamCtor
  DSL.freeJSVal (DSL.unObject underlyingSource)
  pure $ ReadableStream $ Object stream

jsReadableStreamReader :: ReadableStream -> IO StreamReader
jsReadableStreamReader (ReadableStream (Object readableStream)) =
  StreamReader . Object <$> FFI.callFunction readableStream "getReader" ()

jsCancelStream :: ReadableStream -> IO ()
jsCancelStream (ReadableStream (Object readableStream)) = do
  promise <- FFI.callFunction readableStream "cancel" ()
  result <- DSL.await promise `finally` DSL.freeJSVal promise
  DSL.freeJSVal result

jsCancelStreamIfUnlocked :: ReadableStream -> IO ()
jsCancelStreamIfUnlocked readableStream@(ReadableStream (Object rawStream)) = do
  lockedVal <- FFI.getProperty rawStream "locked"
  locked <- DSL.fromJSValUnchecked lockedVal
  DSL.freeJSVal lockedVal
  unless locked $ jsCancelStream readableStream

jsEnqueue :: JSVal -> JSUint8Array -> IO ()
jsEnqueue controller (JSUint8Array (Object chunk)) =
  DSL.freeJSVal =<< FFI.callFunction controller "enqueue" [chunk]

jsClose :: JSVal -> IO ()
jsClose controller =
  DSL.freeJSVal =<< FFI.callFunction controller "close" ()

jsError :: JSVal -> JSVal -> IO ()
jsError controller err =
  DSL.freeJSVal =<< FFI.callFunction controller "error" [err]

jsNewError :: Text -> IO JSVal
jsNewError message = do
  errorCtor <- DSL.jsg "Error"
  err <- DSL.new errorCtor [MS.ms message]
  DSL.freeJSVal errorCtor
  pure err

readNextChunk :: StreamReader -> IO (Either JSException (Maybe JSVal))
readNextChunk reader = try @JSException $ do
  result <- jsReaderRead reader
  isDone <- jsStreamReaderResultDone result
  if isDone
    then pure Nothing
    else Just <$> jsStreamReaderResultValue result

-- | Converts a JavaScript 'ReadableStream' of @Uint8Array@ chunks into a Haskell
-- 'Stream'.
--
-- The returned stream must be drained to completion (or until it errors) so
-- that 'jsReaderReleaseLock' is called; for early termination (e.g. @S.take@)
-- or exception safety, prefer 'withReadableStream'.
jsStreamToStream :: ReadableStream -> Stream (Of ByteString) (ExceptT StreamError IO) ()
jsStreamToStream readableStream =
  liftIO (try @JSException $ jsReadableStreamReader readableStream)
    >>= either failWithJSException readStreamChunks
  where
    readStreamChunks reader =
      liftIO (readNextChunk reader) >>= handleReadResult reader

    handleReadResult reader (Left exception) = do
      liftIO $ jsReaderReleaseLock reader
      failWithJSException exception
    handleReadResult reader (Right Nothing) =
      liftIO $ jsReaderReleaseLock reader
    handleReadResult reader (Right (Just rawValue)) =
      liftIO (fromJSVal @ByteString rawValue) >>= handleChunk reader

    handleChunk reader Nothing = do
      liftIO $ jsReaderReleaseLock reader
      lift $ throwE $ StreamError "ReadableStream yielded a non-Uint8Array chunk"
    handleChunk reader (Just chunk) = do
      yield chunk
      readStreamChunks reader

    failWithJSException exception =
      lift $ throwE $ StreamError $ T.pack $ show exception

-- | Acquires a reader lock on a 'ReadableStream', passes its chunks as a
-- Haskell 'Stream' to the callback, and always releases the reader lock when
-- the callback exits (including on early termination such as @S.take@ or
-- exceptions).
withReadableStream ::
  ReadableStream ->
  (Stream (Of ByteString) (ExceptT StreamError IO) () -> IO a) ->
  IO a
withReadableStream readableStream action =
  bracket acquireReader releaseReader (action . buildStream)
  where
    acquireReader = try @JSException $ jsReadableStreamReader readableStream

    releaseReader (Left _exception) = pure ()
    releaseReader (Right reader) = jsReaderReleaseLock reader

    buildStream (Left exception) =
      lift $ throwE $ StreamError $ T.pack $ show exception
    buildStream (Right reader) = readStreamChunks reader

    readStreamChunks reader =
      liftIO (readNextChunk reader) >>= handleReadResult reader

    handleReadResult _reader (Left exception) =
      lift $ throwE $ StreamError $ T.pack $ show exception
    handleReadResult _reader (Right Nothing) = pure ()
    handleReadResult reader (Right (Just rawValue)) =
      liftIO (fromJSVal @ByteString rawValue) >>= handleChunk reader

    handleChunk _reader Nothing =
      lift $ throwE $ StreamError "ReadableStream yielded a non-Uint8Array chunk"
    handleChunk reader (Just chunk) = do
      yield chunk
      readStreamChunks reader

streamToJSStream :: Stream (Of ByteString) (ExceptT StreamError IO) () -> IO ReadableStream
streamToJSStream initialStream = do
  streamRef <- newIORef initialStream
  callbacksRef <- newIORef Nothing
  jsPull <- DSL.asyncCallback1 $ pullNextChunk streamRef callbacksRef
  jsCancel <- DSL.asyncCallback1 $ \_reason -> releaseStreamCallbacks streamRef callbacksRef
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
      byteStringToJSUint8Array chunk >>= jsEnqueue controller
      writeIORef streamRef nextStream

    handleUnexpectedException ::
      IORef (Stream (Of ByteString) (ExceptT StreamError IO) ()) ->
      IORef (Maybe [JSVal]) ->
      JSVal ->
      SomeException ->
      IO ()
    handleUnexpectedException streamRef callbacksRef controller exception =
      (mkJSErrorValue (StreamError (T.pack (show exception))) >>= jsError controller)
        `finally` releaseStreamCallbacks streamRef callbacksRef

    mkJSErrorValue :: StreamError -> IO JSVal
    mkJSErrorValue (StreamError message) = jsNewError message

-- | Creates a JavaScript 'ReadableStream' from a Haskell 'Stream' and ensures
-- it is cancelled (if not locked) when the callback exits or throws, freeing
-- the underlying JSFFI callbacks.
withJSStream ::
  Stream (Of ByteString) (ExceptT StreamError IO) () ->
  (ReadableStream -> IO a) ->
  IO a
withJSStream stream =
  bracket (streamToJSStream stream) cancelStreamQuietly
  where
    cancelStreamQuietly readableStream =
      jsCancelStreamIfUnlocked readableStream `catch` ignoreJSException

    ignoreJSException :: JSException -> IO ()
    ignoreJSException _exception = pure ()
