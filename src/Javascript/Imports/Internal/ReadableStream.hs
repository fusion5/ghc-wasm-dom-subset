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

newtype ReadableStream = ReadableStream
  { unwrapReadableStream :: JSVal
  }

foreign import javascript unsafe "$1 instanceof ReadableStream"
  jsIsReadableStream :: JSVal -> Bool

instance ToJSVal ReadableStream where
  toJSVal = pure . unwrapReadableStream

instance FromJSVal ReadableStream where
  fromJSVal value =
    pure $
      if jsIsReadableStream value
        then Just (ReadableStream value)
        else Nothing

foreign import javascript unsafe "new ReadableStream({ pull: $1, cancel: $2 })"
  jsCreateStream :: JSVal -> JSVal -> IO ReadableStream

foreign import javascript unsafe "$1.getReader()"
  jsReadableStreamReader :: ReadableStream -> IO StreamReader

foreign import javascript safe "await $1.cancel()"
  jsCancelStream :: ReadableStream -> IO ()

foreign import javascript "wrapper"
  mkCallback :: (JSVal -> IO ()) -> IO JSVal

foreign import javascript unsafe "$1.enqueue($2)"
  jsEnqueue :: JSVal -> JSUint8Array -> IO ()

foreign import javascript unsafe "$1.close()"
  jsClose :: JSVal -> IO ()

foreign import javascript unsafe "$1.error($2)"
  jsError :: JSVal -> JSVal -> IO ()

jsStreamToStream :: ReadableStream -> Stream (Of ByteString) (ExceptT StreamError IO) ()
jsStreamToStream readableStream =
  liftIO (try @JSException $ jsReadableStreamReader readableStream)
    >>= either failWithJSException readStreamChunks

readStreamChunks :: StreamReader -> Stream (Of ByteString) (ExceptT StreamError IO) ()
readStreamChunks reader =
  liftIO (readNextValue reader) >>= handleReadResult reader

readNextValue :: StreamReader -> IO (Either JSException (Maybe JSVal))
readNextValue reader = try @JSException $ do
  result <- jsReaderRead reader
  isDone <- jsStreamReaderResultDone result
  if isDone
    then pure Nothing
    else Just <$> jsStreamReaderResultValue result

handleReadResult ::
  StreamReader ->
  Either JSException (Maybe JSVal) ->
  Stream (Of ByteString) (ExceptT StreamError IO) ()
handleReadResult reader (Left exception) = do
  liftIO $ jsReaderReleaseLock reader
  failWithJSException exception
handleReadResult reader (Right Nothing) =
  liftIO $ jsReaderReleaseLock reader
handleReadResult reader (Right (Just rawValue)) =
  liftIO (fromJSVal @ByteString rawValue) >>= handleChunk reader

handleChunk ::
  StreamReader ->
  Maybe ByteString ->
  Stream (Of ByteString) (ExceptT StreamError IO) ()
handleChunk reader Nothing = do
  liftIO $ jsReaderReleaseLock reader
  lift $ throwE $ StreamError "ReadableStream yielded a non-Uint8Array chunk"
handleChunk reader (Just chunk) = do
  yield chunk
  readStreamChunks reader

failWithJSException :: JSException -> Stream (Of ByteString) (ExceptT StreamError IO) ()
failWithJSException exception =
  lift $ throwE $ StreamError $ T.pack $ show exception

streamToJSStream :: Stream (Of ByteString) (ExceptT StreamError IO) () -> IO ReadableStream
streamToJSStream initialStream = do
  streamRef <- newIORef initialStream
  callbacksRef <- newIORef Nothing
  jsPull <- mkCallback $ pullNextChunk streamRef callbacksRef
  jsCancel <- mkCallback $ \_reason -> releaseStreamCallbacks callbacksRef
  writeIORef callbacksRef $ Just [jsPull, jsCancel]
  jsCreateStream jsPull jsCancel

releaseStreamCallbacks :: IORef (Maybe [JSVal]) -> IO ()
releaseStreamCallbacks callbacksRef = do
  maybeCallbacks <- atomicModifyIORef' callbacksRef (Nothing,)
  mapM_ (mapM_ freeJSVal) maybeCallbacks

pullNextChunk ::
  IORef (Stream (Of ByteString) (ExceptT StreamError IO) ()) ->
  IORef (Maybe [JSVal]) ->
  JSVal ->
  IO ()
pullNextChunk streamRef callbacksRef controller =
  stepStream streamRef callbacksRef controller
    `catch` handleUnexpectedException callbacksRef controller

stepStream ::
  IORef (Stream (Of ByteString) (ExceptT StreamError IO) ()) ->
  IORef (Maybe [JSVal]) ->
  JSVal ->
  IO ()
stepStream streamRef callbacksRef controller = do
  currentStream <- readIORef streamRef
  stepResult <- runExceptT $ next currentStream
  handleStepResult streamRef callbacksRef controller stepResult

handleStepResult ::
  IORef (Stream (Of ByteString) (ExceptT StreamError IO) ()) ->
  IORef (Maybe [JSVal]) ->
  JSVal ->
  Either StreamError (Either () (ByteString, Stream (Of ByteString) (ExceptT StreamError IO) ())) ->
  IO ()
handleStepResult _streamRef callbacksRef controller (Left streamError) = do
  jsError controller $ mkJSErrorValue streamError
  releaseStreamCallbacks callbacksRef
handleStepResult _streamRef callbacksRef controller (Right (Left ())) = do
  jsClose controller
  releaseStreamCallbacks callbacksRef
handleStepResult streamRef _callbacksRef controller (Right (Right (chunk, nextStream))) = do
  mkJSUint8Array chunk >>= jsEnqueue controller
  writeIORef streamRef nextStream

handleUnexpectedException :: IORef (Maybe [JSVal]) -> JSVal -> SomeException -> IO ()
handleUnexpectedException callbacksRef controller exception = do
  jsError controller $ mkJSErrorValue $ StreamError $ T.pack $ show exception
  releaseStreamCallbacks callbacksRef

mkJSErrorValue :: StreamError -> JSVal
mkJSErrorValue = unwrapJSString . toJSString . show
