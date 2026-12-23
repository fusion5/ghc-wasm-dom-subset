module Javascript.Imports
  ( -- * Basic WASM/JS types & helpers
    module GHC.Wasm,

    -- * JavaScript value conversion
    ToJSVal (..),
    FromJSVal (..),
    jsTextToJSString,
    jsStringToText,

    -- * Objects
    JSObject (..),
    jsEmptyObject,
    jsGetObjectField,
    jsSetObjectField,
    jsCheckIfObject,

    -- * Binary data

    -- The constructor of JSUint8Array is required to fix errors of type
    -- "`JSUint8Array' cannot be marshalled in a foreign call because its data constructor is not
    -- in scope when checking declaration: `foreign export javascript...'
    JSUint8Array (..),
    jsByteArrayToJSUint8Array,
    jsUint8ArrayToByteArray,

    -- * DOM
    JSDocument,
    jsDocumentToObject,
    jsDocument,
    jsGetElementById,
    jsDocumentGetElementsByClass,
    JSHTMLElement,
    jsHTMLElementToObject,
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
    JSHTMLFormElement,
    jsHTMLFormElementToHTMLElement,
    jsCheckIfHTMLFormElement,
    jsHTMLFormElementSubmit,
    JSHTMLInputElement,
    jsHTMLInputElementToHTMLElement,
    jsCheckIfHTMLInputElement,
    jsGetChecked,
    jsSetChecked,
    jsGetFiles,

    -- * Events
    JSEvent,
    jsEventToObject,
    jsEventPreventDefault,
    JSEventListener,
    jsMkEventListener,
    jsMkPreventDefaultEventListener,
    jsFreeEventListener,

    -- * Files & Web Streams
    JSFile (..),
    jsFileName,
    jsFileType,
    jsFileLastModified,
    jsFileStream,
    JSStreamError (..),
    JSReadableStream (..),
    jsCancelStream,
    jsWithReadableStream,
    jsWithJSStream,

    -- * Fetch & Response
    JSFetchError (..),
    JSFetchBody (..),
    JSFetchOptions (..),
    jsDefaultFetchOptions,
    JSResponse,
    jsResponseToObject,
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
    JSStorage,
    jsStorageToObject,
    jsLocalStorage,
    jsSessionStorage,
    jsStorageGet,
    jsStorageSet,
    jsStorageRemove,
    jsStorageClear,

    -- * Web Crypto
    JSCrypto,
    jsCryptoToObject,
    JSSubtleCrypto,
    jsSubtleCryptoToObject,
    JSCryptoKey,
    jsCryptoKeyToObject,
    JSCryptoHash (..),
    JSKeyUsage (..),
    JSImportKeyAlgorithm (..),
    JSPBKDF2Params (..),
    JSHKDFParams (..),
    JSDeriveAlgorithm (..),
    JSDerivedKeyAlgorithm (..),
    jsCrypto,
    jsCryptoSubtle,
    jsGetRandomBytes,
    jsRandomUUID,
    jsSubtleDigest,
    jsSubtleImportKeyRaw,
    jsSubtleDeriveKey,
    jsSubtleDeriveBits,
    jsSubtleExportKeyRaw,

    -- * JSON / Aeson
    jsDecodeJSString,
    jsEncodeJSString,
    jsJSONParse,
    jsJSONStringify,
    jsAesonToJSValIO,
    jsAesonToJSValString,
    jsValToAeson,

    -- * Runtime & JSVal lifecycle helpers
    jsWithJSVal,
    jsWithGlobal,
    jsWithCallGlobal,
    jsWithGetProperty,
    jsWithCallFunction,
    jsCallFunction_,
    jsWithCreate,
    jsWithCreateWith,
    jsWithNew,
    jsWithNewEvent,
    jsWithToJSVal,
    jsWithAwait,
    jsSetProperty,
    jsNew,
    jsAwait,
    jsLog,
    jsLogToConsole,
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

jsLogToConsole :: Text -> IO ()
jsLogToConsole = jsConsoleLog . jsUnwrapJSString . jsTextToJSString

jsGetElementsByClass :: JSHTMLElement -> Text -> IO [JSHTMLElement]
jsGetElementsByClass element className = do
  collection <- jsGetElementsByClassName element (jsTextToJSString className)
  rawElements <- jsHTMLCollectionToList collection
  catMaybes <$> mapM fromJSVal rawElements

jsGetAttributeString :: JSHTMLElement -> Text -> IO (Maybe Text)
jsGetAttributeString element attributeName =
  jsGetHTMLElementAttribute element (jsTextToJSString attributeName) >>= fromJSVal

jsSetAttributeString :: JSHTMLElement -> Text -> Text -> IO ()
jsSetAttributeString element attributeName value =
  jsSetHTMLElementAttribute element (jsTextToJSString attributeName) (jsTextToJSString value)

jsRemoveAttribute :: JSHTMLElement -> Text -> IO ()
jsRemoveAttribute element attributeName =
  jsRemoveHTMLElementAttribute element (jsTextToJSString attributeName)

jsGetAttributeBase64String :: JSHTMLElement -> Text -> IO (Maybe ByteString)
jsGetAttributeBase64String element attributeName = do
  maybeAttribute <- jsGetAttributeString element attributeName
  pure $ maybeAttribute >>= decodeBase64
  where
    decodeBase64 text =
      either (const Nothing) Just $ BAE.convertFromBase BAE.Base64 $ encodeUtf8 text

jsSetAttributeBase64String :: JSHTMLElement -> Text -> ByteString -> IO ()
jsSetAttributeBase64String element attributeName bytes =
  jsSetAttributeString element attributeName (decodeUtf8 (BAE.convertToBase BAE.Base64 bytes))

-- Return Nothing if the attribute doesn't exist; otherwise return True for
-- "true" and False for any other string value.
jsGetBoolAttributeString :: JSHTMLElement -> Text -> IO (Maybe Bool)
jsGetBoolAttributeString element attributeName =
  fmap (== "true") <$> jsGetAttributeString element attributeName

jsSetBoolAttributeString :: JSHTMLElement -> Text -> Bool -> IO ()
jsSetBoolAttributeString element attributeName truth =
  jsSetHTMLElementAttribute element (jsTextToJSString attributeName) (boolToJSString truth)
  where
    boolToJSString True = "true"
    boolToJSString False = "false"

-- Parses the Aeson value into a JavaScript value via JSON.parse.
jsAesonToJSValIO :: (Aeson.ToJSON a) => a -> IO JSVal
jsAesonToJSValIO value = jsEncodeJSString value >>= jsJSONParse

-- Encodes the Aeson value as a JSON-formatted JavaScript string.
jsAesonToJSValString :: (Aeson.ToJSON a) => a -> IO JSVal
jsAesonToJSValString value = jsUnwrapJSString <$> jsEncodeJSString value
