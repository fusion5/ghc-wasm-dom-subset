module LeakSpec
  ( leakSpec,
  )
where

import Control.Monad
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (IORef, mkWeakIORef, newIORef, readIORef)
import Data.Maybe (isNothing)
import Data.Word (Word8)
import Javascript.Imports
import Prelude
import Streaming.Prelude (Of, Stream)
import Streaming.Prelude qualified as S
import System.Mem (performMajorGC)
import System.Mem.Weak (Weak, deRefWeak)
import Test.Hspec

getLiveJSVals :: IO Int
getLiveJSVals = withCallGlobal "__liveJSVals" () fromJSValUnchecked

getWasmMemoryBytes :: IO Int
getWasmMemoryBytes = withCallGlobal "__wasmMemoryBytes" () fromJSValUnchecked

shouldNotLeakJSVals :: Int -> IO () -> Expectation
shouldNotLeakJSVals iterations action = do
  action
  performMajorGC
  performMajorGC
  beforeHandles <- getLiveJSVals
  replicateM_ iterations action
  performMajorGC
  performMajorGC
  afterHandles <- getLiveJSVals
  -- Allow a small tolerance (<= 20) for transient handles whose JS finalizers
  -- have not yet run; a real per-stream leak over 200 cycles would retain
  -- hundreds of handles.
  (afterHandles - beforeHandles) `shouldSatisfy` (<= 20)

leakSpec :: Spec
leakSpec = describe "Web Streams memory leaks" $ do
  it "does not leak JSVal handles across repeated stream completions, errors, and cancellations" $
    shouldNotLeakJSVals 200 runStreamLifecycleCycle

  it "collects Haskell closures captured by streamToJSStream on completion, error, and cancellation" $ do
    weakCompleted <- runStreamWithSentinel CompleteStream
    weakErrored <- runStreamWithSentinel ErrorStream
    weakCancelled <- runStreamWithSentinel CancelStream
    weakBracketed <- runBracketedEarlyExitSentinel
    performMajorGC
    performMajorGC
    completedRef <- deRefWeak weakCompleted
    erroredRef <- deRefWeak weakErrored
    cancelledRef <- deRefWeak weakCancelled
    bracketedRef <- deRefWeak weakBracketed
    isNothing completedRef `shouldBe` True
    isNothing erroredRef `shouldBe` True
    isNothing cancelledRef `shouldBe` True
    isNothing bracketedRef `shouldBe` True

  it "keeps WASM linear memory bounded across repeated large streams" $ do
    streamLargeChunk largeChunkSize 0
    performMajorGC
    beforeMemory <- getWasmMemoryBytes
    forM_ ([1 .. 200] :: [Word8]) $ \byteValue -> do
      streamLargeChunk largeChunkSize byteValue
      performMajorGC
    afterMemory <- getWasmMemoryBytes
    (afterMemory - beforeMemory) `shouldSatisfy` (< 16 * 1024 * 1024)

  it "does not leak JSVal handles across repeated jsFetch calls" $
    shouldNotLeakJSVals 50 runFetchCycle

  it "does not leak JSVal handles across repeated SubtleCrypto derivations" $
    shouldNotLeakJSVals 50 runSubtleCycle
  where
    largeChunkSize = 256 * 1024

    runFetchCycle = do
      res <- jsFetch "/api/text" defaultFetchOptions
      case res of
        Left _ -> pure ()
        Right response -> do
          _ <- jsResponseStatus response
          _ <- jsResponseBytes response
          pure ()

    runSubtleCycle = do
      crypto <- jsCrypto
      subtle <- jsCryptoSubtle crypto
      keyMaterial <- jsSubtleImportKeyRaw subtle ("password" :: ByteString) ImportPBKDF2 False [KeyDeriveKey]
      key <-
        jsSubtleDeriveKey
          subtle
          (DerivePBKDF2 (PBKDF2Params SHA256 ("salt" :: ByteString) 16))
          keyMaterial
          (DerivedHMAC SHA256 (Just 256))
          True
          [KeySign]
      _ :: ByteString <- jsSubtleExportKeyRaw subtle key
      pure ()

data StreamLifecycle
  = CompleteStream
  | ErrorStream
  | CancelStream

runStreamLifecycleCycle :: IO ()
runStreamLifecycleCycle = do
  completedStream <- streamToJSStream (S.each (["a", "b"] :: [ByteString]))
  _ <- runExceptT $ S.toList_ $ jsStreamToStream completedStream

  erroredStream <- streamToJSStream $ do
    S.yield ("partial" :: ByteString)
    lift $ throwE $ StreamError "boom"
  _ <- runExceptT $ S.toList_ $ jsStreamToStream erroredStream

  cancelledStream <- streamToJSStream (S.each (["x", "y"] :: [ByteString]))
  jsCancelStream cancelledStream

-- | Allocates a fresh sentinel 'IORef', captures it inside a Haskell 'Stream',
-- runs that stream through 'streamToJSStream' to completion/error/cancellation,
-- and returns only a 'Weak' pointer to the sentinel.
--
-- Because the strong reference to @sentinel@ goes out of scope when this
-- function returns, a subsequent 'performMajorGC' can collect it if and only if
-- 'streamToJSStream' freed its JSFFI callback 'StablePtr's and dropped the
-- 'Stream' closure.
runStreamWithSentinel :: StreamLifecycle -> IO (Weak (IORef ()))
runStreamWithSentinel lifecycle = do
  sentinel <- newIORef ()
  weakSentinel <- mkWeakIORef sentinel (pure ())
  readableStream <- streamToJSStream (buildSentinelStream lifecycle sentinel)
  finishSentinelStream lifecycle readableStream
  pure weakSentinel

buildSentinelStream ::
  StreamLifecycle ->
  IORef () ->
  Stream (Of ByteString) (ExceptT StreamError IO) ()
buildSentinelStream CompleteStream sentinel = do
  liftIO $ readIORef sentinel
  S.yield ("chunk" :: ByteString)
buildSentinelStream ErrorStream sentinel = do
  liftIO $ readIORef sentinel
  lift $ throwE $ StreamError "boom"
buildSentinelStream CancelStream sentinel = do
  liftIO $ readIORef sentinel
  S.yield ("chunk1" :: ByteString)
  S.yield ("chunk2" :: ByteString)

finishSentinelStream :: StreamLifecycle -> ReadableStream -> IO ()
finishSentinelStream CancelStream readableStream =
  jsCancelStream readableStream
finishSentinelStream _otherLifecycle readableStream = do
  void $ runExceptT $ S.toList_ $ jsStreamToStream readableStream

streamLargeChunk :: Int -> Word8 -> IO ()
streamLargeChunk chunkSize byteValue = do
  readableStream <- streamToJSStream (S.yield (BS.replicate chunkSize byteValue))
  result <- runExceptT $ S.toList_ $ jsStreamToStream readableStream
  fmap (sum . map BS.length) result `shouldBe` Right chunkSize

runBracketedEarlyExitSentinel :: IO (Weak (IORef ()))
runBracketedEarlyExitSentinel = do
  sentinel <- newIORef ()
  weakSentinel <- mkWeakIORef sentinel (pure ())
  withJSStream (buildSentinelStream CancelStream sentinel) $ \readableStream ->
    withReadableStream readableStream $ \stream ->
      void $ runExceptT $ S.toList_ $ S.take 1 stream
  pure weakSentinel
