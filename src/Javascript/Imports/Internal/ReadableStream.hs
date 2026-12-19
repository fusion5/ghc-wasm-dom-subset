module Javascript.Imports.Internal.ReadableStream
  ( module Javascript.Imports.Internal.ReadableStream,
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
jsStreamToStream readableStream = do
  readerResult <- liftIO $ try @JSException $ jsReadableStreamReader readableStream
  case readerResult of
    Left exception ->
      lift $ throwE $ StreamError $ T.pack $ show exception
    Right reader ->
      go reader
  where
    go reader = do
      stepResult <- liftIO $ try @JSException $ do
        result <- jsReaderRead reader
        isDone <- jsStreamReaderResultDone result
        if isDone
          then pure Nothing
          else Just <$> jsStreamReaderResultValue result
      case stepResult of
        Left exception -> do
          liftIO $ jsReaderReleaseLock reader
          lift $ throwE $ StreamError $ T.pack $ show exception
        Right Nothing ->
          liftIO $ jsReaderReleaseLock reader
        Right (Just rawValue) -> do
          maybeChunk <- liftIO $ fromJSVal @ByteString rawValue
          case maybeChunk of
            Nothing -> do
              liftIO $ jsReaderReleaseLock reader
              lift $ throwE $ StreamError "ReadableStream yielded a non-Uint8Array chunk"
            Just chunk -> do
              yield chunk
              go reader

streamToJSStream :: Stream (Of ByteString) (ExceptT StreamError IO) () -> IO ReadableStream
streamToJSStream initialStream = do
  streamRef <- newIORef initialStream
  callbacksRef <- newIORef (Nothing :: Maybe [JSVal])
  let releaseCallbacks = do
        maybeCallbacks <- atomicModifyIORef' callbacksRef (Nothing,)
        mapM_ (mapM_ freeJSVal) maybeCallbacks
  jsPull <- mkCallback $ pullCallback streamRef releaseCallbacks
  jsCancel <- mkCallback $ \_reason -> releaseCallbacks
  writeIORef callbacksRef $ Just [jsPull, jsCancel]
  jsCreateStream jsPull jsCancel
  where
    pullCallback ::
      IORef (Stream (Of ByteString) (ExceptT StreamError IO) ()) ->
      IO () ->
      JSVal ->
      IO ()
    pullCallback streamRef releaseCallbacks controller =
      step `catch` \(exception :: SomeException) -> do
        jsError controller $ mkJSErrorValue $ StreamError $ T.pack $ show exception
        releaseCallbacks
      where
        step = do
          currentStream <- readIORef streamRef
          stepResult <- runExceptT $ next currentStream
          case stepResult of
            Left streamError -> do
              jsError controller $ mkJSErrorValue streamError
              releaseCallbacks
            Right (Left ()) -> do
              jsClose controller
              releaseCallbacks
            Right (Right (chunk, nextStream)) -> do
              mkJSUint8Array chunk >>= jsEnqueue controller
              writeIORef streamRef nextStream
    mkJSErrorValue :: StreamError -> JSVal
    mkJSErrorValue = unwrapJSString . toJSString . show
