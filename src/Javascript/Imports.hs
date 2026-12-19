module Javascript.Imports
  ( JSUint8Array,
    StreamError (..),
    ReadableStream,
    File,
    HTMLElement,
    HTMLFormElement,
    Object,
    Event,
    Array,
    aesonToJSValIO,
    aesonToJSValString,
    checkIfHTMLFormElement,
    decodeJSString,
    encodeJSString,
    htmlFormElement,
    jsHTMLFormElementSubmit,
    getRandomBytes,
    jsAwait,
    jsDocument,
    jsEventPreventDefault,
    jsFileStream,
    ToJSVal (..),
    FromJSVal (..),
    getObjectField,
    setObjectField,
    jsCancelStream,
    jsEmptyObject,
    jsGetAttributeBase64String,
    jsGetAttributeString,
    jsGetChecked,
    jsGetElementById,
    jsGetElementsByClass,
    jsGetUUIDAttributeASCIIString,
    jsHTMLElementAddEventListener,
    jsHTMLElementToObject,
    jsHTMLElementInnerHTML,
    jsJSONParse,
    jsStreamToStream,
    jsLog,
    Storage,
    jsLocalStorage,
    jsSessionStorage,
    storageGet,
    storageSet,
    storageRemove,
    storageClear,
    logErrorAndReturnNull,
    logToConsole,
    mkEventListener,
    mkJSUint8Array,
    randomUUID,
    streamToJSStream,
    toByteString,
    jsGetBoolAttributeString,
    jsSetBoolAttributeString,
  )
where

{- CR: Architectural decomposition: this single module currently mixes DOM
   manipulation, Web Storage (`localStorage`/`sessionStorage`), Web Streams,
   Web Crypto, Aeson/JSON interop.
   Splitting into focused public modules (`Javascript.DOM.*`,
   `Javascript.Streams`, `Javascript.Storage`, `Javascript.Crypto`,
   `Javascript.JSON`) with `Javascript.Imports` optionally re-exporting them
   will make the API clearer and easier to evolve. -}

-- This exposes higher-level javascript imports and other glue code without JS* types

import Data.Aeson qualified as Aeson
import Data.ByteArray qualified as BA
import Data.ByteArray.Encoding qualified as BAE
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B8
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.UUID.Types qualified as UUID
import Data.Word (Word16)
import GHC.Wasm
import Javascript.Imports.Internal
import Prelude

getRandomBytes :: (BA.ByteArray a) => Word16 -> IO a
getRandomBytes size =
  let byteCount = fromIntegral size
   in BA.create byteCount $ \bufferPointer -> jsGetRandom bufferPointer byteCount

randomUUID :: IO UUID.UUID
randomUUID = do
  uuidString <- jsRandomUUID
  case UUID.fromASCIIBytes $ B8.pack $ fromJSString uuidString of
    Nothing -> error "the impossible happened, javascript generated an invalid UUID"
    Just uuid -> pure uuid

logToConsole :: Text -> IO ()
logToConsole = jsLog . unwrapJSString . toJSString . T.unpack

logErrorAndReturnNull :: Text -> IO JSVal
logErrorAndReturnNull errorMessage = logToConsole errorMessage >> pure jsNull

jsGetElementById :: HTMLElement -> Text -> IO (Maybe HTMLElement)
jsGetElementById e elementId =
  jsGetElementByIdJSVal e (toJSString $ T.unpack elementId) >>= mkHTMLElement

jsGetElementsByClass :: HTMLElement -> Text -> IO [HTMLElement]
jsGetElementsByClass element className =
  htmlCollectionToList =<< jsGetElementsByClassName element (toJSString $ T.unpack className)

jsGetAttributeString :: HTMLElement -> Text -> IO (Maybe Text)
jsGetAttributeString element attributeName =
  jsGetHTMLElementAttribute element (toJSString $ T.unpack attributeName) >>= fromJSVal

jsGetUUIDAttributeASCIIString :: HTMLElement -> Text -> IO (Maybe UUID.UUID)
jsGetUUIDAttributeASCIIString element attributeName =
  (>>= UUID.fromText) <$> jsGetAttributeString element attributeName

jsGetAttributeBase64String :: HTMLElement -> Text -> IO (Maybe ByteString)
jsGetAttributeBase64String element attributeName = do
  maybeAttribute <- jsGetAttributeString element attributeName
  pure $ maybeAttribute >>= decodeBase64
  where
    decodeBase64 text =
      either (const Nothing) Just $ BAE.convertFromBase BAE.Base64 $ encodeUtf8 text

-- Return Nothing if the element doesn't exist, otherwise return the truth value.
jsGetBoolAttributeString :: HTMLElement -> Text -> IO (Maybe Bool)
jsGetBoolAttributeString element attributeName =
  fmap (== "true") <$> jsGetAttributeString element attributeName

jsSetBoolAttributeString :: HTMLElement -> Text -> Bool -> IO ()
jsSetBoolAttributeString element attributeName truth =
  jsSetHTMLElementAttribute element (toJSString $ T.unpack attributeName) (unwrapJSString $ boolToJSString truth)
  where
    boolToJSString True = "true"
    boolToJSString False = "false"

jsGetChecked :: HTMLElement -> IO Bool
jsGetChecked element = do
  checkedValue <- jsChecked element
  pure $ jsIsBoolean checkedValue && jsToBoolean checkedValue

-- This parses the Aeson value into a js object
aesonToJSValIO :: (Aeson.ToJSON a) => a -> IO JSVal
aesonToJSValIO value = encodeJSString value >>= jsJSONParse

-- This leaves the Aeson value as a hard-coded Javascript string
aesonToJSValString :: (Aeson.ToJSON a) => a -> IO JSVal
aesonToJSValString value = unwrapJSString <$> encodeJSString value
