module Spec
  ( spec,
  )
where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM, forM_, void)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (runExceptT, throwE)
import Data.Aeson qualified as Aeson
import Data.ByteArray (ByteArray, ByteArrayAccess, ScrubbedBytes)
import Data.ByteArray qualified as BA
import Data.ByteArray.Encoding qualified as BAE
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word16)
import GHC.Generics (Generic)
import Javascript.Imports
import LeakSpec (leakSpec)
import Prelude
import Streaming.Prelude qualified as S
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Arbitrary (..), Property, ioProperty, (.&&.), (===))
import Test.QuickCheck.Arbitrary.Generic (genericArbitrary, genericShrink)
import Test.QuickCheck.Instances.ByteString ()
import Test.QuickCheck.Instances.Text ()
import TestUtils (shouldBeJust, shouldBeLeft, shouldBeRight)

-- Test-only DOM fixture helpers

foreign import javascript unsafe "new ReadableStream({ start(c) { c.enqueue(new Uint8Array([1, 2, 3])); c.enqueue(new Uint8Array([4, 5])); c.close(); } })"
  newTestJSStream :: IO JSReadableStream

foreign import javascript safe "await new Response($1).blob();"
  consumeStreamAsBlob :: JSReadableStream -> IO ()

setBodyHTML :: JSString -> IO ()
setBodyHTML html =
  jsWithGlobal "document" $ \document ->
    jsWithGetProperty document "body" $ \body ->
      jsSetProperty body "innerHTML" (jsUnwrapJSString html)

dispatchEventById :: JSString -> JSString -> IO Bool
dispatchEventById elementId eventName =
  jsWithGlobal "document" $ \document ->
    jsWithCallFunction document "getElementById" [jsUnwrapJSString elementId] $ \element ->
      jsWithCreateWith [("cancelable", True)] $ \opts ->
        jsWithNewEvent (jsUnwrapJSString eventName, opts) $ \event ->
          jsWithCallFunction element "dispatchEvent" [event] jsFromJSValUnchecked

mkTestFileWithOptions :: JSVal -> JSString -> Text -> Int64 -> IO JSVal
mkTestFileWithOptions content name mimeType lastModified =
  jsWithGlobal "File" $ \fileCtor ->
    jsWithToJSVal [content] $ \parts ->
      jsWithCreate $ \opts -> do
        jsSetProperty opts "type" (jsUnwrapJSString (jsTextToJSString mimeType))
        jsSetProperty opts "lastModified" (fromIntegral lastModified :: Double)
        jsNew fileCtor (parts, jsUnwrapJSString name, opts)

setInputFiles :: JSHTMLInputElement -> [JSVal] -> IO ()
setInputFiles input rawFiles =
  jsWithGlobal "DataTransfer" $ \dtCtor ->
    jsWithNew dtCtor () $ \dt ->
      jsWithGetProperty dt "items" $ \items -> do
        forM_ rawFiles $ \file -> jsCallFunction_ items "add" [file]
        jsWithGetProperty dt "files" $ \fileList -> do
          rawInput <- jsToJSVal input
          jsSetProperty rawInput "files" fileList

clearStorage :: IO ()
clearStorage = do
  jsLocalStorage >>= jsStorageClear
  jsSessionStorage >>= jsStorageClear

spec :: Spec
spec = before_ (setBodyHTML "" >> clearStorage) $ do
  describe "DOM queries and elements" $ do
    it "treats document as a JSDocument and not a JSHTMLElement" $ do
      document <- jsDocument
      rawDocument <- jsToJSVal document
      asDocument <- jsFromJSVal @JSDocument rawDocument
      asElement <- jsFromJSVal @JSHTMLElement rawDocument
      isJust asDocument `shouldBe` True
      isNothing asElement `shouldBe` True

    it "finds an element by id and returns Nothing when missing" $ do
      setBodyHTML "<div id='app'>hello</div>"
      doc <- jsDocument
      found <- jsGetElementById doc "app"
      missing <- jsGetElementById doc "does-not-exist"
      isJust found `shouldBe` True
      isNothing missing `shouldBe` True

    it "finds JSHTMLElements by class name on both JSDocument and JSHTMLElement and skips non-HTML elements" $ do
      setBodyHTML "<span class='item'>0</span><div id='root'><span class='item'>1</span><svg class='item'></svg><span class='item'>2</span><p class='other'>3</p></div>"
      document <- jsDocument
      docItems <- jsDocumentGetElementsByClass document "item"
      length docItems `shouldBe` 3
      missingDocItems <- jsDocumentGetElementsByClass document "non-existent"
      length missingDocItems `shouldBe` 0
      root <- jsGetElementById document "root" >>= shouldBeJust
      items <- jsGetElementsByClass root "item"
      length items `shouldBe` 2

    it "gets and sets innerHTML on an element" $ do
      setBodyHTML "<div id='container'></div>"
      document <- jsDocument
      container <- jsGetElementById document "container" >>= shouldBeJust
      jsSetHTMLElementInnerHTML container "<p id=\"injected\">ok</p>"
      injected <- jsGetElementById document "injected"
      isJust injected `shouldBe` True
      jsGetHTMLElementInnerHTML container `shouldReturn` "<p id=\"injected\">ok</p>"

    it "distinguishes JSHTMLFormElement from other JSHTMLElements" $ do
      setBodyHTML "<form id='f'></form><div id='d'></div>"
      document <- jsDocument
      formElement <- jsGetElementById document "f" >>= shouldBeJust
      divElement <- jsGetElementById document "d" >>= shouldBeJust
      (isJust <$> jsCheckIfHTMLFormElement formElement) `shouldReturn` True
      (isNothing <$> jsCheckIfHTMLFormElement divElement) `shouldReturn` True

    it "distinguishes JSHTMLInputElement from other JSHTMLElements" $ do
      setBodyHTML "<input id='i' /><div id='d'></div>"
      document <- jsDocument
      inputElement <- jsGetElementById document "i" >>= shouldBeJust
      divElement <- jsGetElementById document "d" >>= shouldBeJust
      (isJust <$> jsCheckIfHTMLInputElement inputElement) `shouldReturn` True
      (isNothing <$> jsCheckIfHTMLInputElement divElement) `shouldReturn` True

  describe "Attributes and properties" $ do
    it "reads, writes, and removes string attributes" $ do
      setBodyHTML "<div id='el' data-name='hello'></div>"
      document <- jsDocument
      element <- jsGetElementById document "el" >>= shouldBeJust
      jsGetAttributeString element "data-name" `shouldReturn` Just ("hello" :: Text)
      jsGetAttributeString element "data-missing" `shouldReturn` Nothing
      jsSetAttributeString element "data-name" "updated"
      jsGetAttributeString element "data-name" `shouldReturn` Just ("updated" :: Text)
      jsRemoveAttribute element "data-name"
      jsGetAttributeString element "data-name" `shouldReturn` Nothing

    it "reads and writes boolean string attributes" $ do
      setBodyHTML "<div id='el' data-flag='true'></div>"
      document <- jsDocument
      element <- jsGetElementById document "el" >>= shouldBeJust
      jsGetBoolAttributeString element "data-flag" `shouldReturn` Just True
      jsSetBoolAttributeString element "data-flag" False
      jsGetBoolAttributeString element "data-flag" `shouldReturn` Just False
      jsGetBoolAttributeString element "data-missing" `shouldReturn` Nothing

    it "reads and writes checkbox checked state" $ do
      setBodyHTML "<input id='cb1' type='checkbox' checked /><input id='cb2' type='checkbox' />"
      document <- jsDocument
      checkedElement <- jsGetElementById document "cb1" >>= shouldBeJust
      uncheckedElement <- jsGetElementById document "cb2" >>= shouldBeJust
      checkedBox <- jsCheckIfHTMLInputElement checkedElement >>= shouldBeJust
      uncheckedBox <- jsCheckIfHTMLInputElement uncheckedElement >>= shouldBeJust
      jsGetChecked checkedBox `shouldReturn` True
      jsGetChecked uncheckedBox `shouldReturn` False
      jsSetChecked uncheckedBox True
      jsGetChecked uncheckedBox `shouldReturn` True

    it "reads files from a file input and returns [] for empty or non-file inputs" $ do
      setBodyHTML "<input id='file-input' type='file' multiple /><input id='text-input' type='text' />"
      document <- jsDocument
      fileEl <- jsGetElementById document "file-input" >>= shouldBeJust
      fileInput <- jsCheckIfHTMLInputElement fileEl >>= shouldBeJust
      textEl <- jsGetElementById document "text-input" >>= shouldBeJust
      textInput <- jsCheckIfHTMLInputElement textEl >>= shouldBeJust

      (length <$> jsGetFiles fileInput) `shouldReturn` 0
      (length <$> jsGetFiles textInput) `shouldReturn` 0

      raw1 <- jsToJSVal ("first-file" :: ByteString)
      raw2 <- jsToJSVal ("second-file" :: ByteString)
      f1 <- mkTestFileWithOptions raw1 "a.txt" "text/plain" 1_700_000_000_001
      f2 <- mkTestFileWithOptions raw2 "b.txt" "" 1_700_000_000_002
      setInputFiles fileInput [f1, f2]

      files <- jsGetFiles fileInput
      length files `shouldBe` 2
      contents <- forM files $ \file -> do
        stream <- jsFileStream file
        chunks <- jsWithReadableStream stream (runExceptT . S.toList_) >>= shouldBeRight
        pure $ BS.concat chunks
      contents `shouldBe` ["first-file", "second-file"]

    it "encodes and decodes base64 attributes and returns Nothing for invalid or missing values" $ do
      -- "hello" in base64 is "aGVsbG8="
      setBodyHTML "<div id='el' data-b64='aGVsbG8=' data-bad='!!!not-base64!!!'></div>"
      document <- jsDocument
      element <- jsGetElementById document "el" >>= shouldBeJust
      jsGetAttributeBase64String element "data-b64" `shouldReturn` Just ("hello" :: ByteString)
      jsGetAttributeBase64String element "data-bad" `shouldReturn` Nothing
      jsGetAttributeBase64String element "data-missing" `shouldReturn` Nothing
      jsSetAttributeBase64String element "data-written" "world"
      jsGetAttributeBase64String element "data-written" `shouldReturn` Just ("world" :: ByteString)

    prop "round-trips arbitrary Text values through jsSetAttributeString and jsGetAttributeString" $
      \(value :: Text) -> ioProperty $ do
        setBodyHTML "<div id='el'></div>"
        document <- jsDocument
        element <- jsGetElementById document "el" >>= shouldBeJust
        jsSetAttributeString element "data-prop" value
        readBack <- jsGetAttributeString element "data-prop"
        pure $ readBack === Just value

    prop "round-trips arbitrary ByteStrings through jsSetAttributeBase64String and jsGetAttributeBase64String" $
      \(bytes :: ByteString) -> ioProperty $ do
        setBodyHTML "<div id='el'></div>"
        document <- jsDocument
        element <- jsGetElementById document "el" >>= shouldBeJust
        jsSetAttributeBase64String element "data-b64-prop" bytes
        readBack <- jsGetAttributeBase64String element "data-b64-prop"
        pure $ readBack === Just bytes

  describe "Web Storage" $
    forM_ [("localStorage", jsLocalStorage), ("sessionStorage", jsSessionStorage)] $
      \(storageName, getStorage) ->
        describe storageName $ do
          prop "sets, gets, and removes arbitrary Text keys and values" $
            \(key :: Text, value :: Text) -> ioProperty $ do
              storage <- getStorage
              jsStorageSet storage key value
              stored <- jsStorageGet storage key
              jsStorageRemove storage key
              afterRemove <- jsStorageGet storage key
              pure $ (stored === Just value) .&&. (afterRemove === Nothing)

          it "clears stored entries" $ do
            storage <- getStorage
            jsStorageSet storage "first" "one"
            jsStorageSet storage "second" "two"
            jsStorageClear storage
            jsStorageGet storage "first" `shouldReturn` Nothing
            jsStorageGet storage "second" `shouldReturn` Nothing

  describe "Events" $ do
    it "invokes a registered JSEventListener when an event is dispatched" $ do
      setBodyHTML "<button id='btn'>Click</button>"
      document <- jsDocument
      button <- jsGetElementById document "btn" >>= shouldBeJust
      fired <- newEmptyMVar
      listener <- jsMkEventListener $ \_event -> putMVar fired True
      jsHTMLElementAddEventListener button "click" listener
      notPrevented <- dispatchEventById "btn" "click"
      notPrevented `shouldBe` True
      takeMVar fired `shouldReturn` True
      jsHTMLElementRemoveEventListener button "click" listener
      jsFreeEventListener listener

    it "synchronously calls preventDefault and invokes async handler via jsMkPreventDefaultEventListener" $ do
      setBodyHTML "<form id='form'></form>"
      document <- jsDocument
      form <- jsGetElementById document "form" >>= shouldBeJust
      handled <- newEmptyMVar
      listener <- jsMkPreventDefaultEventListener $ \_event -> do
        -- Exercise an async stream call inside the handler to verify async works
        result <- jsWithJSStream (S.yield ("ok" :: ByteString)) $ \readableStream ->
          jsWithReadableStream readableStream (runExceptT . S.toList_)
        putMVar handled (fmap BS.concat result)
      jsHTMLElementAddEventListener form "submit" listener
      -- dispatchEvent returns False iff preventDefault() was called synchronously
      notPrevented <- dispatchEventById "form" "submit"
      notPrevented `shouldBe` False
      takeMVar handled `shouldReturn` Right "ok"
      jsHTMLElementRemoveEventListener form "submit" listener
      jsFreeEventListener listener

  describe "Binary, Crypto, Arrays, and JSON" $ do
    prop "round-trips arbitrary ByteStrings through JSUint8Array" $
      \(bytes :: ByteString) -> ioProperty $ do
        uint8Array <- jsByteArrayToJSUint8Array bytes
        roundTripped <- jsUint8ArrayToByteArray uint8Array
        pure $ roundTripped === bytes

    it "generates random bytes of requested length" $ do
      crypto <- jsCrypto
      emptyBytes :: ByteString <- jsGetRandomBytes crypto 0
      BS.length emptyBytes `shouldBe` 0
      bytes :: ByteString <- jsGetRandomBytes crypto 32
      BS.length bytes `shouldBe` 32
      maxBytes :: ByteString <- jsGetRandomBytes crypto (maxBound :: Word16)
      BS.length maxBytes `shouldBe` fromIntegral (maxBound :: Word16)

    it "generates distinct random UUID strings" $ do
      crypto <- jsCrypto
      firstUuid <- jsRandomUUID crypto
      secondUuid <- jsRandomUUID crypto
      T.length firstUuid `shouldBe` 36
      T.length secondUuid `shouldBe` 36
      firstUuid `shouldNotBe` secondUuid

    it "derives PBKDF2-SHA256 keys and bits and computes SHA-256 digests via JSSubtleCrypto" $ do
      let pbkdf2Hash ::
            (ByteArrayAccess d, ByteArrayAccess s, ByteArray out) =>
            Int ->
            Int ->
            d ->
            s ->
            IO out
          pbkdf2Hash numIterations numBytes inputData salt
            | numBytes <= 0 = pure BA.empty
            | numIterations <= 0 = pure (BA.zero numBytes)
            | otherwise = do
                crypto <- jsCrypto
                subtle <- jsCryptoSubtle crypto
                keyMaterial <- jsSubtleImportKeyRaw subtle inputData JSImportPBKDF2 False [JSKeyDeriveKey]
                key <-
                  jsSubtleDeriveKey
                    subtle
                    (JSDerivePBKDF2 (JSPBKDF2Params JSSHA256 salt numIterations))
                    keyMaterial
                    (JSDerivedHMAC JSSHA256 (Just (numBytes * 8)))
                    True
                    [JSKeySign]
                jsSubtleExportKeyRaw subtle key

          toHex :: (ByteArrayAccess b) => b -> ByteString
          toHex = BAE.convertToBase BAE.Base16

          expectedRfc6070Hex =
            "c5e478d59288c841aa530db6845c4c8d962893a001ce4e11a4963873aa98134a" :: ByteString

      derived :: ByteString <- pbkdf2Hash 4096 32 ("password" :: ByteString) ("salt" :: ByteString)
      toHex derived `shouldBe` expectedRfc6070Hex

      let scrubbedPassword = BA.convert ("password" :: ByteString) :: ScrubbedBytes
          scrubbedSalt = BA.convert ("salt" :: ByteString) :: ScrubbedBytes
      derivedScrubbed :: ScrubbedBytes <- pbkdf2Hash 4096 32 scrubbedPassword scrubbedSalt
      toHex derivedScrubbed `shouldBe` expectedRfc6070Hex

      (pbkdf2Hash 4096 0 ("password" :: ByteString) ("salt" :: ByteString) :: IO ByteString)
        `shouldReturn` ""
      (pbkdf2Hash 0 16 ("password" :: ByteString) ("salt" :: ByteString) :: IO ByteString)
        `shouldReturn` BS.replicate 16 0

      crypto <- jsCrypto
      subtle <- jsCryptoSubtle crypto
      bitsKey <- jsSubtleImportKeyRaw subtle ("password" :: ByteString) JSImportPBKDF2 False [JSKeyDeriveBits]
      derivedBits :: ByteString <-
        jsSubtleDeriveBits
          subtle
          (JSDerivePBKDF2 (JSPBKDF2Params JSSHA256 ("salt" :: ByteString) 4096))
          bitsKey
          (32 * 8)
      toHex derivedBits `shouldBe` expectedRfc6070Hex

      digest :: ByteString <- jsSubtleDigest subtle JSSHA256 ("abc" :: ByteString)
      toHex digest `shouldBe` "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"

    it "round-trips JS arrays" $ do
      let values = ["a", "b", "c"] :: [Text]
      javascriptArray <- jsToJSVal values
      jsFromJSVal @[Text] javascriptArray `shouldReturn` Just values

    it "round-trips Aeson values through JS objects" $ do
      let expected = Aeson.object ["greeting" Aeson..= ("hi" :: Text)]
      rawObject <- jsAesonToJSVal expected
      object <- jsFromJSVal @JSObject rawObject >>= shouldBeJust
      jsGetObjectField @Text object "greeting" `shouldReturn` Just "hi"
      decoded <- jsValToAeson rawObject >>= shouldBeRight
      decoded `shouldBe` expected

    it "reads updated object fields across mutations" $ do
      outerObject <- jsEmptyObject
      innerObject <- jsEmptyObject
      beforeMutation <- jsGetObjectField @JSObject outerObject "nested"
      isNothing beforeMutation `shouldBe` True
      jsSetObjectField outerObject "nested" innerObject
      afterMutation <- jsGetObjectField @JSObject outerObject "nested"
      isJust afterMutation `shouldBe` True

    it "reads and writes typed fields via jsSetObjectField and jsGetObjectField" $ do
      containerObject <- jsEmptyObject
      jsSetObjectField containerObject "notBytes" (5 :: Int)
      jsGetObjectField @ByteString containerObject "missing" `shouldReturn` Nothing
      jsGetObjectField @ByteString containerObject "notBytes" `shouldReturn` Nothing
      let expectedBytes = BS.pack [10, 20, 30, 255]
      jsSetObjectField containerObject "bytes" expectedBytes
      jsGetObjectField @ByteString containerObject "bytes" `shouldReturn` Just expectedBytes

  describe "ToJSVal / FromJSVal round-trips" $ do
    prop "round-trips Text through jsTextToJSString and jsStringToText" $
      \(text :: Text) -> jsStringToText (jsTextToJSString text) === text
    prop "round-trips JSString" $ \(text :: Text) -> ioProperty $ do
      roundTripped <- jsToJSVal (jsTextToJSString text) >>= jsFromJSVal @JSString
      pure $ fmap jsStringToText roundTripped === Just text
    prop "round-trips Bool" $ roundTripJSVal @Bool
    prop "round-trips Int" $ roundTripJSVal @Int
    prop "round-trips Int64" $ roundTripJSVal @Int64
    prop "round-trips Double" $ \(floating :: Double) -> ioProperty $ do
      roundTripped <- jsToJSVal floating >>= jsFromJSVal
      pure $
        if isNaN floating
          then fmap isNaN roundTripped === Just True
          else roundTripped === Just floating
    prop "round-trips Text" $ roundTripJSVal @Text
    prop "round-trips ByteString" $ roundTripJSVal @ByteString
    prop "round-trips [Int]" $ roundTripJSVal @[Int]
    prop "round-trips [Text]" $ roundTripJSVal @[Text]
    prop "round-trips [[Int]]" $ roundTripJSVal @[[Int]]

  describe "JSMarshal wrapper instances" $ do
    it "round-trips DOM element wrappers and rejects wrong types" $ do
      setBodyHTML "<div id='d'></div><form id='f'></form><input id='i' />"
      document <- jsDocument
      wrongValue <- jsToJSVal (42 :: Int)
      divElement <- jsGetElementById document "d" >>= shouldBeJust
      formElement <- jsGetElementById document "f" >>= shouldBeJust >>= jsCheckIfHTMLFormElement >>= shouldBeJust
      inputElement <- jsGetElementById document "i" >>= shouldBeJust >>= jsCheckIfHTMLInputElement >>= shouldBeJust
      shouldRoundTripWrapper divElement wrongValue
      shouldRoundTripWrapper formElement wrongValue
      shouldRoundTripWrapper inputElement wrongValue
      -- Also verify cross-subtype rejection
      rawDiv <- jsToJSVal divElement
      (isNothing <$> jsFromJSVal @JSHTMLFormElement rawDiv) `shouldReturn` True
      (isNothing <$> jsFromJSVal @JSHTMLInputElement rawDiv) `shouldReturn` True

    it "round-trips JSStorage, JSCrypto, JSSubtleCrypto, JSCryptoKey, JSUint8Array, and JSReadableStream wrappers" $ do
      wrongValue <- jsToJSVal (42 :: Int)
      localStorage <- jsLocalStorage
      sessionStorage <- jsSessionStorage
      crypto <- jsCrypto
      subtle <- jsCryptoSubtle crypto
      cryptoKey <- jsSubtleImportKeyRaw subtle ("key" :: ByteString) JSImportPBKDF2 False [JSKeyDeriveBits]
      uint8Array <- jsByteArrayToJSUint8Array ("abc" :: ByteString)
      shouldRoundTripWrapper localStorage wrongValue
      shouldRoundTripWrapper sessionStorage wrongValue
      shouldRoundTripWrapper crypto wrongValue
      shouldRoundTripWrapper subtle wrongValue
      shouldRoundTripWrapper cryptoKey wrongValue
      shouldRoundTripWrapper uint8Array wrongValue
      jsWithJSStream (S.yield ("x" :: ByteString)) $ \readableStream ->
        shouldRoundTripWrapper readableStream wrongValue

    it "round-trips JSEvent wrapper from a JSEventListener callback" $ do
      setBodyHTML "<button id='btn'>Click</button>"
      document <- jsDocument
      button <- jsGetElementById document "btn" >>= shouldBeJust
      capturedEvent <- newEmptyMVar
      listener <- jsMkEventListener $ putMVar capturedEvent
      jsHTMLElementAddEventListener button "click" listener
      _ <- dispatchEventById "btn" "click"
      event <- takeMVar capturedEvent
      wrongValue <- jsToJSVal (42 :: Int)
      shouldRoundTripWrapper event wrongValue
      jsHTMLElementRemoveEventListener button "click" listener
      jsFreeEventListener listener

    it "round-trips JSFile wrapper, reads metadata, and streams its contents via jsFileStream" $ do
      let content = "hello file stream" :: ByteString
          expectedLastModified = 1_734_864_573_123 :: Int64
      rawBytes <- jsToJSVal content
      rawFile <- mkTestFileWithOptions rawBytes "report.json" "application/json" expectedLastModified
      file <- jsFromJSVal @JSFile rawFile >>= shouldBeJust
      wrongValue <- jsToJSVal (42 :: Int)
      shouldRoundTripWrapper file wrongValue
      jsFileName file `shouldReturn` "report.json"
      jsFileType file `shouldReturn` "application/json"
      jsFileLastModified file `shouldReturn` expectedLastModified
      fileStream <- jsFileStream file
      chunks <- jsWithReadableStream fileStream (runExceptT . S.toList_) >>= shouldBeRight
      BS.concat chunks `shouldBe` content

  describe "Web Streams" $ do
    it "round-trips chunks through jsWithJSStream and jsWithReadableStream and releases reader lock" $ do
      let chunks = ["chunk1-", "chunk2-", "chunk3"] :: [ByteString]
      jsWithJSStream (S.each chunks) $ \readableStream -> do
        firstRead <- jsWithReadableStream readableStream (runExceptT . S.toList_) >>= shouldBeRight
        BS.concat firstRead `shouldBe` "chunk1-chunk2-chunk3"
        -- Reader lock must have been released so acquiring a new reader succeeds
        secondRead <- jsWithReadableStream readableStream (runExceptT . S.toList_) >>= shouldBeRight
        secondRead `shouldBe` []

    prop "round-trips arbitrary ByteString chunk lists through jsWithJSStream and jsWithReadableStream" $
      \(chunks :: [ByteString]) -> ioProperty $ do
        jsWithJSStream (S.each chunks) $ \readableStream -> do
          result <- jsWithReadableStream readableStream (runExceptT . S.toList_)
          pure $ result === Right chunks

    it "propagates stream errors into Left JSStreamError instead of throwing" $ do
      let failingStream = do
            S.yield ("partial" :: ByteString)
            lift $ throwE $ JSStreamError "boom"
      jsWithJSStream failingStream $ \readableStream -> do
        JSStreamError errorMessage <- jsWithReadableStream readableStream (runExceptT . S.toList_) >>= shouldBeLeft
        errorMessage `shouldSatisfy` T.isInfixOf "boom"
        errorMessage `shouldSatisfy` (not . T.isInfixOf "JSStreamError")

    it "cancels a jsWithJSStream cleanly" $ do
      jsWithJSStream (S.each (["one", "two"] :: [ByteString])) $ \readableStream -> do
        jsCancelStream readableStream
        readAfterCancel <- jsWithReadableStream readableStream (runExceptT . S.toList_)
        readAfterCancel `shouldBe` Right []

    it "releases the reader lock on early termination with jsWithReadableStream" $ do
      jsWithJSStream (S.each (["first", "second", "third"] :: [ByteString])) $ \readableStream -> do
        firstChunk <- jsWithReadableStream readableStream $ \stream ->
          runExceptT (S.toList_ $ S.take 1 stream) >>= shouldBeRight
        firstChunk `shouldBe` ["first"]
        -- Lock was released, so a second reader can consume the remaining chunks
        remaining <- jsWithReadableStream readableStream $ \stream ->
          runExceptT (S.toList_ stream) >>= shouldBeRight
        remaining `shouldBe` ["second", "third"]

    it "releases the reader lock and cancels cleanly when an exception is thrown inside jsWithJSStream/jsWithReadableStream" $ do
      let action =
            jsWithJSStream (S.each (["one", "two"] :: [ByteString])) $ \readableStream ->
              jsWithReadableStream readableStream $ \_stream ->
                error "abort mid-stream" :: IO ()
      action `shouldThrow` anyErrorCall

    it "transforms a JS ReadableStream through jsWithReadableStream and jsWithJSStream and consumes it via Response.blob()" $ do
      jsReader <- newTestJSStream
      jsWithReadableStream jsReader $ \inStream ->
        jsWithJSStream (S.map (BS.map (+ 1)) inStream) $ \outStream ->
          consumeStreamAsBlob outStream
      -- Reader lock on jsReader must be released (and stream drained) after the nested pipeline exits
      remaining <- jsWithReadableStream jsReader (runExceptT . S.toList_) >>= shouldBeRight
      remaining `shouldBe` []

  describe "Fetch and Response" $ do
    it "fetches text and exposes status, ok, statusText, url, and headers" $ do
      response <- jsFetch "/api/text" jsDefaultFetchOptions >>= shouldBeRight
      jsResponseStatus response `shouldReturn` 200
      jsResponseOk response `shouldReturn` True
      jsResponseStatusText response `shouldReturn` "OK"
      url <- jsResponseUrl response
      url `shouldSatisfy` T.isSuffixOf "/api/text"
      jsResponseGetHeader response "X-Test-Header" `shouldReturn` Just "hello-header"
      jsResponseGetHeader response "X-Missing-Header" `shouldReturn` Nothing
      jsResponseText response `shouldReturn` "hello from server"

    it "POSTs text and binary bodies with custom headers" $ do
      let textOpts =
            jsDefaultFetchOptions
              { jsFetchMethod = "POST",
                jsFetchHeaders = [("X-Custom", "from-haskell")],
                jsFetchBody = Just (JSBodyText "echo-text")
              }
      textResp <- jsFetch "/api/echo" textOpts >>= shouldBeRight
      jsResponseGetHeader textResp "X-Echo-Method" `shouldReturn` Just "POST"
      jsResponseGetHeader textResp "X-Echo-Header" `shouldReturn` Just "from-haskell"
      jsResponseText textResp `shouldReturn` "echo-text"

      let payloadBytes = BS.pack [0, 1, 2, 254, 255]
          bytesOpts =
            jsDefaultFetchOptions
              { jsFetchMethod = "POST",
                jsFetchBody = Just (JSBodyBytes payloadBytes)
              }
      bytesResp <- jsFetch "/api/echo" bytesOpts >>= shouldBeRight
      jsResponseBytes bytesResp `shouldReturn` payloadBytes

    it "decodes JSON responses via jsResponseAeson" $ do
      response <- jsFetch "/api/json" jsDefaultFetchOptions >>= shouldBeRight
      decoded <- jsResponseAeson @TestPayload response >>= shouldBeRight
      decoded `shouldBe` TestPayload 42 True "fetched" [Just 1, Nothing, Just 3]

    it "preserves non-2xx status and error body instead of throwing" $ do
      response <- jsFetch "/api/status/404" jsDefaultFetchOptions >>= shouldBeRight
      jsResponseStatus response `shouldReturn` 404
      jsResponseOk response `shouldReturn` False
      jsResponseText response `shouldReturn` "missing resource body"

    it "streams response body via jsResponseBody and jsWithReadableStream" $ do
      response <- jsFetch "/api/stream" jsDefaultFetchOptions >>= shouldBeRight
      bodyStream <- jsResponseBody response >>= shouldBeJust
      chunks <- jsWithReadableStream bodyStream (runExceptT . S.toList_) >>= shouldBeRight
      BS.concat chunks `shouldBe` "part-1-part-2-part-3"

    it "returns Left JSFetchError on network failure" $ do
      result <- jsFetch "http://127.0.0.1:1/unreachable" jsDefaultFetchOptions
      void $ shouldBeLeft (void result)

    it "round-trips JSResponse wrapper and rejects wrong types" $ do
      response <- jsFetch "/api/text" jsDefaultFetchOptions >>= shouldBeRight
      wrongValue <- jsToJSVal (42 :: Int)
      shouldRoundTripWrapper response wrongValue

  leakSpec

  describe "GHC.Wasm JSON JSString encoding" $ do
    prop "round-trips Int values" $ roundTripJSON @Int
    prop "round-trips Text values" $ roundTripJSON @Text
    prop "round-trips structured JSON payloads" $ roundTripJSON @TestPayload
    prop "round-trips structured JSON payloads through jsAesonToJSVal and jsValToAeson" $
      \(payload :: TestPayload) -> ioProperty $ do
        javascriptValue <- jsAesonToJSVal payload
        decoded <- jsValToAeson @TestPayload javascriptValue
        pure $ decoded === Right payload
    it "returns Left when jsValToAeson is given undefined" $ do
      result <- jsWithGlobal "undefined" (jsValToAeson @TestPayload)
      void $ shouldBeLeft result

roundTripJSVal ::
  forall a.
  (JSMarshal a, Eq a, Show a) =>
  a ->
  Property
roundTripJSVal value = ioProperty $ do
  roundTripped <- jsToJSVal value >>= jsFromJSVal
  pure $ roundTripped === Just value

shouldRoundTripWrapper ::
  forall a.
  (JSMarshal a) =>
  a ->
  JSVal ->
  IO ()
shouldRoundTripWrapper value wrongValue = do
  rawValue <- jsToJSVal value
  matched <- jsFromJSVal @a rawValue
  mismatched <- jsFromJSVal @a wrongValue
  isJust matched `shouldBe` True
  isNothing mismatched `shouldBe` True

roundTripJSON ::
  forall a.
  (Aeson.ToJSON a, Aeson.FromJSON a, Eq a, Show a) =>
  a ->
  Property
roundTripJSON value = ioProperty $ do
  encoded <- jsAesonToJSONString value
  decoded <- jsJSONStringToAeson encoded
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
