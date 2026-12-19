module Spec
  ( spec,
  )
where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM_, replicateM_)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (runExceptT, throwE)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.IORef (IORef, mkWeakIORef, newIORef, readIORef)
import Data.Int (Int64)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.UUID.Types qualified as UUID
import Data.Word (Word16, Word8)
import GHC.Generics (Generic)
import GHC.Wasm
import Javascript.Imports
import Prelude
import Streaming.Prelude qualified as S
import System.Mem (performMajorGC)
import System.Mem.Weak (Weak, deRefWeak)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Arbitrary (..), Property, ioProperty, (===))
import Test.QuickCheck.Arbitrary.Generic (genericArbitrary, genericShrink)
import Test.QuickCheck.Instances.ByteString ()
import Test.QuickCheck.Instances.Text ()

-- Test-only DOM fixture helpers

foreign import javascript unsafe "document.body.innerHTML = $1"
  setBodyHTML :: JSString -> IO ()

foreign import javascript unsafe "localStorage.clear(); sessionStorage.clear();"
  clearStorage :: IO ()

foreign import javascript unsafe "document.getElementById($1).dispatchEvent(new Event($2, { cancelable: true }))"
  dispatchEventById :: JSString -> JSString -> IO Bool

foreign import javascript unsafe "window.__liveJSVals()"
  getLiveJSVals :: IO Int

foreign import javascript unsafe "window.__wasmMemoryBytes()"
  getWasmMemoryBytes :: IO Int

spec :: Spec
spec = before_ (setBodyHTML "" >> clearStorage) $ do
  describe "DOM queries and elements" $ do
    it "finds an element by id and returns Nothing when missing" $ do
      setBodyHTML "<div id='app'>hello</div>"
      doc <- jsDocument
      found <- jsGetElementById doc "app"
      missing <- jsGetElementById doc "does-not-exist"
      isJust found `shouldBe` True
      isNothing missing `shouldBe` True

    it "finds elements by class name" $ do
      setBodyHTML "<div id='root'><span class='item'>1</span><span class='item'>2</span><p class='other'>3</p></div>"
      doc <- jsDocument
      Just root <- jsGetElementById doc "root"
      items <- jsGetElementsByClass root "item"
      length items `shouldBe` 2

    it "sets innerHTML on an element" $ do
      setBodyHTML "<div id='container'></div>"
      doc <- jsDocument
      Just container <- jsGetElementById doc "container"
      jsHTMLElementInnerHTML container "<p id='injected'>ok</p>"
      injected <- jsGetElementById doc "injected"
      isJust injected `shouldBe` True

    it "distinguishes HTMLFormElement from other HTMLElements" $ do
      setBodyHTML "<form id='f'></form><div id='d'></div>"
      doc <- jsDocument
      Just formEl <- jsGetElementById doc "f"
      Just divEl <- jsGetElementById doc "d"
      isJust (checkIfHTMLFormElement formEl) `shouldBe` True
      isNothing (checkIfHTMLFormElement divEl) `shouldBe` True

  describe "Attributes and properties" $ do
    it "reads string attributes and returns Nothing when absent" $ do
      setBodyHTML "<div id='el' data-name='hello'></div>"
      doc <- jsDocument
      Just el <- jsGetElementById doc "el"
      jsGetAttributeString el "data-name" `shouldBe` Just ("hello" :: Text)
      jsGetAttributeString el "data-missing" `shouldBe` Nothing

    it "reads and writes boolean string attributes" $ do
      setBodyHTML "<div id='el' data-flag='true'></div>"
      doc <- jsDocument
      Just el1 <- jsGetElementById doc "el"
      jsGetBoolAttributeString el1 "data-flag" `shouldBe` Just True
      jsSetBoolAttributeString el1 "data-flag" False
      Just el2 <- jsGetElementById doc "el"
      jsGetBoolAttributeString el2 "data-flag" `shouldBe` Just False
      jsGetBoolAttributeString el2 "data-missing" `shouldBe` Nothing

    it "reads checkbox checked state" $ do
      setBodyHTML "<input id='cb1' type='checkbox' checked /><input id='cb2' type='checkbox' />"
      doc <- jsDocument
      Just cb1 <- jsGetElementById doc "cb1"
      Just cb2 <- jsGetElementById doc "cb2"
      jsGetChecked cb1 `shouldBe` True
      jsGetChecked cb2 `shouldBe` False

    it "decodes base64 attributes" $ do
      -- "hello" in base64 is "aGVsbG8="
      setBodyHTML "<div id='el' data-b64='aGVsbG8='></div>"
      doc <- jsDocument
      Just el <- jsGetElementById doc "el"
      jsGetAttributeBase64String el "data-b64" `shouldBe` Just ("hello" :: ByteString)

    it "parses UUID attributes" $ do
      let expected = UUID.fromString "550e8400-e29b-41d4-a716-446655440000"
      setBodyHTML "<div id='el' data-id='550e8400-e29b-41d4-a716-446655440000'></div>"
      doc <- jsDocument
      Just el <- jsGetElementById doc "el"
      jsGetUUIDAttributeASCIIString el "data-id" `shouldBe` expected

  describe "Web Storage" $ do
    it "sets, gets, and removes localStorage entries" $ do
      localStoreGet "k" `shouldReturn` Nothing
      localStoreSet "k" "value-1"
      localStoreGet "k" `shouldReturn` Just "value-1"
      localStoreRemove "k"
      localStoreGet "k" `shouldReturn` Nothing

    it "sets, gets, and removes sessionStorage entries" $ do
      sessionStoreGet "k" `shouldReturn` Nothing
      sessionStoreSet "k" "value-2"
      sessionStoreGet "k" `shouldReturn` Just "value-2"
      sessionStoreRemove "k"
      sessionStoreGet "k" `shouldReturn` Nothing

  describe "Events" $ do
    it "invokes a registered EventListener when an event is dispatched" $ do
      setBodyHTML "<button id='btn'>Click</button>"
      doc <- jsDocument
      Just btn <- jsGetElementById doc "btn"
      fired <- newEmptyMVar
      listener <- mkEventListener $ \_ev -> putMVar fired True
      jsHTMLElementAddEventListener btn "click" listener
      _ <- dispatchEventById "btn" "click"
      takeMVar fired `shouldReturn` True

  describe "Binary, Crypto, Arrays, and JSON" $ do
    prop "round-trips arbitrary ByteStrings through JSUint8Array" $
      \bytes  -> ioProperty $ do
        uint8Array <- mkJSUint8Array bytes
        roundTripped <- toByteString uint8Array
        pure $ roundTripped === bytes

    it "generates random bytes of requested length" $ do
      emptyBytes :: ByteString <- getRandomBytes 0
      BS.length emptyBytes `shouldBe` 0
      bytes :: ByteString <- getRandomBytes 32
      BS.length bytes `shouldBe` 32
      maxBytes :: ByteString <- getRandomBytes (maxBound :: Word16)
      BS.length maxBytes `shouldBe` fromIntegral (maxBound :: Word16)

    it "generates distinct random UUIDs" $ do
      u1 <- randomUUID
      u2 <- randomUUID
      u1 `shouldNotBe` u2

    it "round-trips JS arrays" $ do
      let vals = [unwrapJSString "a", unwrapJSString "b", unwrapJSString "c"]
      jsArr <- listToJSArray vals
      out <- jsArrayToList jsArr
      map jsValToString out `shouldBe` ["a", "b", "c"]

    it "parses Aeson values into JS objects" $ do
      jsObj <- aesonToJSValIO (Aeson.object ["greeting" Aeson..= ("hi" :: Text)])
      property <- jsProperty jsObj "greeting"
      jsValToString property `shouldBe` "hi"

    it "reads updated object fields across mutations" $ do
      outerObject <- jsEmptyObject
      innerObject <- jsEmptyObject
      beforeMutation <- getObjectField @Object outerObject "nested"
      isNothing beforeMutation `shouldBe` True
      setObjectField outerObject "nested" innerObject
      afterMutation <- getObjectField @Object outerObject "nested"
      isJust afterMutation `shouldBe` True

    it "reads and writes typed fields via setObjectField and getObjectField" $ do
      containerObject <- jsEmptyObject
      setObjectField containerObject "notBytes" (5 :: Int)
      getObjectField @ByteString containerObject "missing" `shouldReturn` Nothing
      getObjectField @ByteString containerObject "notBytes" `shouldReturn` Nothing
      let expectedBytes = BS.pack [10, 20, 30, 255]
      setObjectField containerObject "bytes" expectedBytes
      getObjectField @ByteString containerObject "bytes" `shouldReturn` Just expectedBytes

  describe "ToJSVal / FromJSVal round-trips" $ do
    prop "round-trips Bool" $ roundTripJSVal @Bool
    prop "round-trips Int" $ roundTripJSVal @Int
    prop "round-trips Int64" $ roundTripJSVal @Int64
    prop "round-trips Double" $ \(floating :: Double) -> ioProperty $ do
      roundTripped <- toJSVal floating >>= fromJSVal
      pure $
        if isNaN floating
          then fmap isNaN roundTripped === Just True
          else roundTripped === Just floating
    prop "round-trips Text" $ roundTripJSVal @Text
    prop "round-trips ByteString" $ roundTripJSVal @ByteString
    prop "round-trips [Int]" $ roundTripJSVal @[Int]

  describe "Web Streams" $ do
    it "round-trips chunks through streamToJSStream and jsStreamToStream and releases reader lock" $ do
      let chunks = ["chunk1-", "chunk2-", "chunk3"] :: [ByteString]
      readableStream <- streamToJSStream (S.each chunks)
      firstRead <- runExceptT $ S.toList_ $ jsStreamToStream readableStream
      fmap BS.concat firstRead `shouldBe` Right "chunk1-chunk2-chunk3"
      -- Reader lock must have been released so acquiring a new reader succeeds
      secondRead <- runExceptT $ S.toList_ $ jsStreamToStream readableStream
      secondRead `shouldBe` Right []

    it "propagates stream errors into Left StreamError instead of throwing" $ do
      let failingStream = do
            S.yield ("partial" :: ByteString)
            lift $ throwE $ StreamError "boom"
      readableStream <- streamToJSStream failingStream
      result <- runExceptT $ S.toList_ $ jsStreamToStream readableStream
      isLeft result `shouldBe` True

    it "cancels a streamToJSStream cleanly" $ do
      readableStream <- streamToJSStream (S.each (["one", "two"] :: [ByteString]))
      jsCancelStream readableStream
      readAfterCancel <- runExceptT $ S.toList_ $ jsStreamToStream readableStream
      readAfterCancel `shouldBe` Right []

    it "does not leak JSVal handles across repeated stream completions, errors, and cancellations" $ do
      runStreamLifecycleCycle
      performMajorGC
      performMajorGC
      beforeHandles <- getLiveJSVals
      replicateM_ 200 runStreamLifecycleCycle
      performMajorGC
      performMajorGC
      afterHandles <- getLiveJSVals
      (afterHandles - beforeHandles) `shouldSatisfy` (<= 20)

    it "collects Haskell closures captured by streamToJSStream on completion, error, and cancellation" $ do
      weakCompleted <- runStreamWithSentinel CompleteStream
      weakErrored <- runStreamWithSentinel ErrorStream
      weakCancelled <- runStreamWithSentinel CancelStream
      performMajorGC
      performMajorGC
      completedRef <- deRefWeak weakCompleted
      erroredRef <- deRefWeak weakErrored
      cancelledRef <- deRefWeak weakCancelled
      isNothing completedRef `shouldBe` True
      isNothing erroredRef `shouldBe` True
      isNothing cancelledRef `shouldBe` True

    it "keeps WASM linear memory bounded across repeated large streams" $ do
      let chunkSize = 256 * 1024
      streamLargeChunk chunkSize 0
      performMajorGC
      beforeMemory <- getWasmMemoryBytes
      forM_ ([1 .. 200] :: [Word8]) $ \byteValue -> do
        streamLargeChunk chunkSize byteValue
        performMajorGC
      afterMemory <- getWasmMemoryBytes
      (afterMemory - beforeMemory) `shouldSatisfy` (< 16 * 1024 * 1024)

  describe "GHC.Wasm JSON JSString encoding" $ do
    prop "round-trips Int values" $ roundTripJSON @Int
    prop "round-trips Text values" $ roundTripJSON @Text
    prop "round-trips structured JSON payloads" $ roundTripJSON @TestPayload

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

runStreamWithSentinel :: StreamLifecycle -> IO (Weak (IORef ()))
runStreamWithSentinel lifecycle = do
  sentinel <- newIORef ()
  weakSentinel <- mkWeakIORef sentinel (pure ())
  let streamWithSentinel = case lifecycle of
        CompleteStream -> do
          liftIO $ readIORef sentinel
          S.yield ("chunk" :: ByteString)
        ErrorStream -> do
          liftIO $ readIORef sentinel
          lift $ throwE $ StreamError "boom"
        CancelStream -> do
          liftIO $ readIORef sentinel
          S.yield ("chunk1" :: ByteString)
          S.yield ("chunk2" :: ByteString)
  readableStream <- streamToJSStream streamWithSentinel
  case lifecycle of
    CancelStream -> jsCancelStream readableStream
    _ -> do
      _ <- runExceptT $ S.toList_ $ jsStreamToStream readableStream
      pure ()
  pure weakSentinel

streamLargeChunk :: Int -> Word8 -> IO ()
streamLargeChunk chunkSize byteValue = do
  let payload = BS.replicate chunkSize byteValue
  readableStream <- streamToJSStream (S.yield payload)
  result <- runExceptT $ S.toList_ $ jsStreamToStream readableStream
  fmap (sum . map BS.length) result `shouldBe` Right chunkSize

roundTripJSVal ::
  forall a.
  (ToJSVal a, FromJSVal a, Eq a, Show a) =>
  a ->
  Property
roundTripJSVal value = ioProperty $ do
  roundTripped <- toJSVal value >>= fromJSVal
  pure $ roundTripped === Just value

roundTripJSON ::
  forall a.
  (Aeson.ToJSON a, Aeson.FromJSON a, Eq a, Show a) =>
  a ->
  Property
roundTripJSON value = ioProperty $ do
  encoded <- encodeJSString value
  decoded <- decodeJSString encoded
  pure $ decoded === Right value

data TestPayload = TestPayload
  { tpInt :: Int,
    tpBool :: Bool,
    tpText :: Text,
    tpList :: [Maybe Int]
  }
  deriving (Eq, Show, Generic)

instance Aeson.ToJSON TestPayload

instance Aeson.FromJSON TestPayload

instance Arbitrary TestPayload where
  arbitrary = genericArbitrary
  shrink = genericShrink
