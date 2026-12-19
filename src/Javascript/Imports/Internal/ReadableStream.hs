module Javascript.Imports.Internal.ReadableStream
  ( StreamError (..),
    ReadableStream (..),
    jsCreateStream,
    jsReadableStreamReader,
    jsCancelStream,
    jsStreamToStream,
    streamToJSStream,
  )
where

import Control.Exception (SomeException, catch, try)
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
import Javascript.Imports.Internal.Uint8Array (JSUint8Array (..), mkJSUint8Array)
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

foreign import javascript unsafe "new ReadableStream({ pull: $1, cancel: $2 })"
  jsCreateStream :: JSVal -> JSVal -> IO ReadableStream

foreign import javascript unsafe "$1.getReader()"
  jsReadableStreamReader :: ReadableStream -> IO StreamReader

foreign import javascript safe "await $1.cancel()"
  jsCancelStreamRaw :: ReadableStream -> IO ()

-- GHC WASM `safe` JSFFI imports return a lazy Promise thunk; pattern-matching
-- on `()` forces the thunk so the JS Promise is actually awaited before returning.
jsCancelStream :: ReadableStream -> IO ()
jsCancelStream readableStream = do
  () <- jsCancelStreamRaw readableStream
  pure ()

{- CR: Consider writing `safe` explicitly (as `EventListener.hs` does) so it is
obvious to readers that these callbacks are async and may await Promises. -}
foreign import javascript "wrapper"
  mkCallback :: (JSVal -> IO ()) -> IO JSVal

foreign import javascript unsafe "$1.enqueue($2)"
  jsEnqueue :: JSVal -> JSUint8Array -> IO ()

foreign import javascript unsafe "$1.close()"
  jsClose :: JSVal -> IO ()

foreign import javascript unsafe "$1.error($2)"
  jsError :: JSVal -> JSVal -> IO ()

{- CR: If a consumer stops consuming this stream early (e.g. `S.take 1`) or
throws an exception while consuming, `jsReaderReleaseLock` is never called and
the underlying `ReadableStream` remains permanently locked. Document that the
stream must be drained to completion, or manage the reader lock with a bracket/finalizer. -}
jsStreamToStream :: ReadableStream -> Stream (Of ByteString) (ExceptT StreamError IO) ()
jsStreamToStream readableStream =
  liftIO (try @JSException $ jsReadableStreamReader readableStream)
    >>= either failWithJSException readStreamChunks
  where
    readStreamChunks reader =
      liftIO (readNextValue reader) >>= handleReadResult reader

    readNextValue reader = try @JSException $ do
      result <- jsReaderRead reader
      isDone <- jsStreamReaderResultDone result
      if isDone
        then pure Nothing
        else Just <$> jsStreamReaderResultValue result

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

streamToJSStream :: Stream (Of ByteString) (ExceptT StreamError IO) () -> IO ReadableStream
streamToJSStream initialStream = do
  streamRef <- newIORef initialStream
  callbacksRef <- newIORef Nothing
  jsPull <- mkCallback $ pullNextChunk streamRef callbacksRef
  jsCancel <- mkCallback $ \_reason -> releaseStreamCallbacks streamRef callbacksRef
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

    handleStepResult streamRef callbacksRef controller (Left streamError) = do
      jsError controller $ mkJSErrorValue streamError
      releaseStreamCallbacks streamRef callbacksRef
    handleStepResult streamRef callbacksRef controller (Right (Left ())) = do
      jsClose controller
      releaseStreamCallbacks streamRef callbacksRef
    handleStepResult streamRef _callbacksRef controller (Right (Right (chunk, nextStream))) = do
      mkJSUint8Array chunk >>= jsEnqueue controller
      writeIORef streamRef nextStream

    {- CR: If `jsError controller ...` itself throws (e.g., the stream was
    cancelled or closed concurrently while `stepStream` was awaiting),
    `releaseStreamCallbacks` will be skipped and the JSFFI callbacks will leak.
    Using `finally` ensures callbacks are always freed. -}
    handleUnexpectedException ::
      IORef (Stream (Of ByteString) (ExceptT StreamError IO) ()) ->
      IORef (Maybe [JSVal]) ->
      JSVal ->
      SomeException ->
      IO ()
    handleUnexpectedException streamRef callbacksRef controller exception = do
      jsError controller $ mkJSErrorValue $ StreamError $ T.pack $ show exception
      releaseStreamCallbacks streamRef callbacksRef

    {- CR: Using `show` passes `"StreamError \"...\""` as a plain JS string
    rather than an `Error` instance (or the unwrapped `Text` message), which
    also double-wraps the error when caught back in `jsStreamToStream`. -}
    mkJSErrorValue :: StreamError -> JSVal
    mkJSErrorValue = unwrapJSString . toJSString . show
