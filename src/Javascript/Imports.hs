module Javascript.Imports
  ( -- * Basic WASM/JS types & helpers
    module GHC.Wasm,

    -- * JavaScript value conversion
    ToJSVal (..),
    FromJSVal (..),
    textToJSString,
    jsStringToText,

    -- * Objects
    Object(..),
    jsEmptyObject,
    getObjectField,
    setObjectField,
    checkIfObject,

    -- * Binary data

    -- The constructor of JSUint8Array is required to fix errors of type
    -- "`JSUint8Array' cannot be marshalled in a foreign call because its data constructor is not
    -- in scope when checking declaration: `foreign export javascript...'
    JSUint8Array (..),
    byteArrayToJSUint8Array,
    jsUint8ArrayToByteArray,
    byteStringToJSUint8Array,
    jsUint8ArrayToByteString,

    -- * DOM
    Document,
    documentToObject,
    jsDocument,
    jsGetElementById,
    jsDocumentGetElementsByClass,
    HTMLElement,
    htmlElementToObject,
    jsGetElementsByClass,
    jsGetAttributeString,
    jsSetAttributeString,
    jsRemoveAttribute,
    jsGetAttributeBase64String,
    jsSetAttributeBase64String,
    jsGetBoolAttributeString,
    jsSetBoolAttributeString,
    jsGetHTMLElementInnerHTML,
    jsSetHTMLElementInnerHTML,
    jsHTMLElementAddEventListener,
    jsHTMLElementRemoveEventListener,
    HTMLFormElement,
    htmlFormElementToHTMLElement,
    checkIfHTMLFormElement,
    jsHTMLFormElementSubmit,
    HTMLInputElement,
    htmlInputElementToHTMLElement,
    checkIfHTMLInputElement,
    jsGetChecked,
    jsSetChecked,
    jsGetFiles,

    -- * Events
    Event,
    eventToObject,
    jsEventPreventDefault,
    EventListener,
    mkEventListener,
    mkPreventDefaultEventListener,
    freeEventListener,

    -- * Files & Web Streams
    File,
    fileToObject,
    jsFileName,
    jsFileType,
    jsFileLastModified,
    jsFileStream,
    StreamError (..),
    ReadableStream (..),
    jsCancelStream,
    jsStreamToStream,
    streamToJSStream,
    withReadableStream,
    withJSStream,

    -- * Fetch & Response
    FetchError (..),
    FetchBody (..),
    FetchOptions (..),
    defaultFetchOptions,
    Response,
    responseToObject,
    jsFetch,
    jsResponseStatus,
    jsResponseOk,
    jsResponseStatusText,
    jsResponseUrl,
    jsResponseGetHeader,
    jsResponseBody,
    jsResponseText,
    jsResponseBytes,
    jsResponseAeson,

    -- * Web Storage
    Storage,
    storageToObject,
    jsLocalStorage,
    jsSessionStorage,
    storageGet,
    storageSet,
    storageRemove,
    storageClear,

    -- * Web Crypto
    Crypto,
    cryptoToObject,
    SubtleCrypto,
    subtleCryptoToObject,
    CryptoKey,
    cryptoKeyToObject,
    CryptoHash (..),
    KeyUsage (..),
    ImportKeyAlgorithm (..),
    PBKDF2Params (..),
    HKDFParams (..),
    DeriveAlgorithm (..),
    DerivedKeyAlgorithm (..),
    jsCrypto,
    jsCryptoSubtle,
    getRandomBytes,
    randomUUID,
    jsSubtleDigest,
    jsSubtleImportKeyRaw,
    jsSubtleDeriveKey,
    jsSubtleDeriveBits,
    jsSubtleExportKeyRaw,

    -- * JSON / Aeson
    decodeJSString,
    encodeJSString,
    jsJSONParse,
    jsJSONStringify,
    aesonToJSValIO,
    aesonToJSValString,
    jsValToAeson,

    -- * Runtime & JSVal lifecycle helpers
    withJSVal,
    withGlobal,
    withCallGlobal,
    withGetProperty,
    withCallFunction,
    callFunction_,
    withCreate,
    withCreateWith,
    withNew,
    withNewEvent,
    withToJSVal,
    withAwait,
    jsSetProperty,
    jsNew,
    jsAwait,
    jsLog,
    logToConsole,
  )
where

import Data.Aeson qualified as Aeson
import Data.ByteArray.Encoding qualified as BAE
import Data.ByteString (ByteString)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import GHC.Wasm
import Javascript.Imports.Internal
import Prelude

logToConsole :: Text -> IO ()
logToConsole = jsConsoleLog . unwrapJSString . textToJSString

jsGetElementsByClass :: HTMLElement -> Text -> IO [HTMLElement]
jsGetElementsByClass element className = do
  collection <- jsGetElementsByClassName element (textToJSString className)
  rawElements <- htmlCollectionToList collection
  catMaybes <$> mapM fromJSVal rawElements

jsGetAttributeString :: HTMLElement -> Text -> IO (Maybe Text)
jsGetAttributeString element attributeName =
  jsGetHTMLElementAttribute element (textToJSString attributeName) >>= fromJSVal

jsSetAttributeString :: HTMLElement -> Text -> Text -> IO ()
jsSetAttributeString element attributeName value =
  jsSetHTMLElementAttribute element (textToJSString attributeName) (textToJSString value)

jsRemoveAttribute :: HTMLElement -> Text -> IO ()
jsRemoveAttribute element attributeName =
  jsRemoveHTMLElementAttribute element (textToJSString attributeName)

jsGetAttributeBase64String :: HTMLElement -> Text -> IO (Maybe ByteString)
jsGetAttributeBase64String element attributeName = do
  maybeAttribute <- jsGetAttributeString element attributeName
  pure $ maybeAttribute >>= decodeBase64
  where
    decodeBase64 text =
      either (const Nothing) Just $ BAE.convertFromBase BAE.Base64 $ encodeUtf8 text

jsSetAttributeBase64String :: HTMLElement -> Text -> ByteString -> IO ()
jsSetAttributeBase64String element attributeName bytes =
  jsSetAttributeString element attributeName (decodeUtf8 (BAE.convertToBase BAE.Base64 bytes))

-- Return Nothing if the attribute doesn't exist; otherwise return True for
-- "true" and False for any other string value.
jsGetBoolAttributeString :: HTMLElement -> Text -> IO (Maybe Bool)
jsGetBoolAttributeString element attributeName =
  fmap (== "true") <$> jsGetAttributeString element attributeName

jsSetBoolAttributeString :: HTMLElement -> Text -> Bool -> IO ()
jsSetBoolAttributeString element attributeName truth =
  jsSetHTMLElementAttribute element (textToJSString attributeName) (boolToJSString truth)
  where
    boolToJSString True = "true"
    boolToJSString False = "false"

-- Parses the Aeson value into a JavaScript value via JSON.parse.
aesonToJSValIO :: (Aeson.ToJSON a) => a -> IO JSVal
aesonToJSValIO value = encodeJSString value >>= jsJSONParse

-- Encodes the Aeson value as a JSON-formatted JavaScript string.
aesonToJSValString :: (Aeson.ToJSON a) => a -> IO JSVal
aesonToJSValString value = unwrapJSString <$> encodeJSString value
