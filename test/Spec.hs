module Spec
  ( spec,
  )
where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad.Trans.Except (runExceptT)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.UUID.Types qualified as UUID
import GHC.Generics (Generic)
import GHC.Wasm
import Javascript.Imports
import Prelude
import Streaming.Prelude qualified as S
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Arbitrary (..), ioProperty, (===))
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
      bytes :: ByteString <- getRandomBytes 32
      BS.length bytes `shouldBe` 32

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
      outerValue <- aesonToJSValIO (Aeson.object [])
      innerValue <- aesonToJSValIO (Aeson.object ["key" Aeson..= ("value" :: Text)])
      Just outerObject <- pure $ checkIfObject outerValue
      beforeMutation <- jsGetFieldObject outerObject "nested"
      isNothing beforeMutation `shouldBe` True
      jsSetField outerObject "nested" innerValue
      afterMutation <- jsGetFieldObject outerObject "nested"
      isJust afterMutation `shouldBe` True

    it "reads and writes Uint8Array fields via jsSetAttributeArray and jsGetAttributeArray" $ do
      containerValue <- aesonToJSValIO (Aeson.object ["notBytes" Aeson..= (5 :: Int)])
      Just containerObject <- pure $ checkIfObject containerValue
      jsGetAttributeArray containerObject "missing" `shouldReturn` Nothing
      jsGetAttributeArray containerObject "notBytes" `shouldReturn` Nothing
      let expectedBytes = BS.pack [10, 20, 30, 255]
      jsSetAttributeArray containerObject "bytes" expectedBytes
      jsGetAttributeArray containerObject "bytes" `shouldReturn` Just expectedBytes

  describe "Web Streams" $ do
    it "round-trips chunks through streamToJSStream and jsStreamToStream" $ do
      let chunks = ["chunk1-", "chunk2-", "chunk3"] :: [ByteString]
      jsStream <- streamToJSStream (S.each chunks)
      res <- runExceptT $ S.toList_ $ jsStreamToStream jsStream
      fmap BS.concat res `shouldBe` Right "chunk1-chunk2-chunk3"

  describe "GHC.Wasm JSON JSString encoding" $ do
    prop "round-trips Int values" $ \(integer :: Int) -> ioProperty $ do
      encoded <- encodeJSString integer
      decoded <- decodeJSString encoded
      pure $ decoded === Right integer

    prop "round-trips Text values" $ \(text :: Text) -> ioProperty $ do
      encoded <- encodeJSString text
      decoded <- decodeJSString encoded
      pure $ decoded === Right text

    prop "round-trips structured JSON payloads" $ \(payload :: TestPayload) -> ioProperty $ do
      encoded <- encodeJSString payload
      decoded <- decodeJSString encoded
      pure $ decoded === Right payload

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
