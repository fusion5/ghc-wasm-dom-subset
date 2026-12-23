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
getLiveJSVals = jsWithCallGlobal "__liveJSVals" () jsFromJSValUnchecked

getWasmMemoryBytes :: IO Int
getWasmMemoryBytes = jsWithCallGlobal "__wasmMemoryBytes" () jsFromJSValUnchecked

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

  it "collects Haskell closures captured by jsWithJSStream on completion, error, and cancellation" $ do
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
      res <- jsFetch "/api/text" jsDefaultFetchOptions
      case res of
        Left _ -> pure ()
        Right response -> do
          _ <- jsResponseStatus response
          _ <- jsResponseBytes response
          pure ()

    runSubtleCycle = do
      crypto <- jsCrypto
      subtle <- jsCryptoSubtle crypto
      keyMaterial <- jsSubtleImportKeyRaw subtle ("password" :: ByteString) JSImportPBKDF2 False [JSKeyDeriveKey]
      key <-
        jsSubtleDeriveKey
          subtle
          (JSDerivePBKDF2 (JSPBKDF2Params JSSHA256 ("salt" :: ByteString) 16))
          keyMaterial
          (JSDerivedHMAC JSSHA256 (Just 256))
          True
          [JSKeySign]
      _ :: ByteString <- jsSubtleExportKeyRaw subtle key
      pure ()

data StreamLifecycle
  = CompleteStream
  | ErrorStream
  | CancelStream

runStreamLifecycleCycle :: IO ()
runStreamLifecycleCycle = do
  jsWithJSStream (S.each (["a", "b"] :: [ByteString])) $ \completedStream ->
    void $ jsWithReadableStream completedStream (runExceptT . S.toList_)

  let failingStream = do
        S.yield ("partial" :: ByteString)
        lift $ throwE $ JSStreamError "boom"
  jsWithJSStream failingStream $ \erroredStream ->
    void $ jsWithReadableStream erroredStream (runExceptT . S.toList_)

  jsWithJSStream (S.each (["x", "y"] :: [ByteString])) jsCancelStream

-- | Allocates a fresh sentinel 'IORef', captures it inside a Haskell 'Stream',
-- runs that stream through 'jsWithJSStream' to completion/error/cancellation,
-- and returns only a 'Weak' pointer to the sentinel.
--
-- Because the strong reference to @sentinel@ goes out of scope when this
-- function returns, a subsequent 'performMajorGC' can collect it if and only if
-- 'jsWithJSStream' freed its JSFFI callback 'StablePtr's and dropped the
-- 'Stream' closure.
runStreamWithSentinel :: StreamLifecycle -> IO (Weak (IORef ()))
runStreamWithSentinel lifecycle = do
  sentinel <- newIORef ()
  weakSentinel <- mkWeakIORef sentinel (pure ())
  jsWithJSStream (buildSentinelStream lifecycle sentinel) (finishSentinelStream lifecycle)
  pure weakSentinel

buildSentinelStream ::
  StreamLifecycle ->
  IORef () ->
  Stream (Of ByteString) (ExceptT JSStreamError IO) ()
buildSentinelStream CompleteStream sentinel = do
  liftIO $ readIORef sentinel
  S.yield ("chunk" :: ByteString)
buildSentinelStream ErrorStream sentinel = do
  liftIO $ readIORef sentinel
  lift $ throwE $ JSStreamError "boom"
buildSentinelStream CancelStream sentinel = do
  liftIO $ readIORef sentinel
  S.yield ("chunk1" :: ByteString)
  S.yield ("chunk2" :: ByteString)

finishSentinelStream :: StreamLifecycle -> JSReadableStream -> IO ()
finishSentinelStream CancelStream readableStream =
  jsCancelStream readableStream
finishSentinelStream _otherLifecycle readableStream =
  void $ jsWithReadableStream readableStream (runExceptT . S.toList_)

streamLargeChunk :: Int -> Word8 -> IO ()
streamLargeChunk chunkSize byteValue =
  jsWithJSStream (S.yield (BS.replicate chunkSize byteValue)) $ \readableStream -> do
    result <- jsWithReadableStream readableStream (runExceptT . S.toList_)
    fmap (sum . map BS.length) result `shouldBe` Right chunkSize

runBracketedEarlyExitSentinel :: IO (Weak (IORef ()))
runBracketedEarlyExitSentinel = do
  sentinel <- newIORef ()
  weakSentinel <- mkWeakIORef sentinel (pure ())
  jsWithJSStream (buildSentinelStream CancelStream sentinel) $ \readableStream ->
    jsWithReadableStream readableStream $ \stream ->
      void $ runExceptT $ S.toList_ $ S.take 1 stream
  pure weakSentinel
