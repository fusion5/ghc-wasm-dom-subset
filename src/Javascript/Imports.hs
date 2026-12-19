module Javascript.Imports
  ( JSUint8Array,
    StreamError (..),
    ReadableStream,
    Crypto,
    Document,
    File,
    HTMLElement,
    HTMLFormElement,
    HTMLInputElement,
    Object,
    Event,
    Array,
    aesonToJSValIO,
    aesonToJSValString,
    checkIfHTMLFormElement,
    checkIfHTMLInputElement,
    decodeJSString,
    encodeJSString,
    htmlFormElement,
    htmlInputElement,
    jsCrypto,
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
    jsHTMLElementAddEventListener,
    jsHTMLElementRemoveEventListener,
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
    EventListener,
    mkEventListener,
    mkPreventDefaultEventListener,
    freeEventListener,
    mkJSUint8Array,
    randomUUID,
    streamToJSStream,
    toByteString,
    jsGetBoolAttributeString,
    jsSetBoolAttributeString,
  )
where

{- CR: Naming and export symmetry issues in the public API above:
1. Inconsistent `js` prefix, even within the same subsystem: `jsLocalStorage`/`jsSessionStorage`
   vs `storageGet`/`storageSet`, `jsEmptyObject` vs `getObjectField`/`setObjectField`,
   `jsCrypto` vs `getRandomBytes`/`randomUUID`, `jsGetAttributeString` vs `getObjectField`.
2. Inconsistent upcast exports: `jsHTMLElementToObject`, `htmlFormElement`, and
   `htmlInputElement` are exported, while other `Object`-backed wrappers (`Document`,
   `Crypto`, `Event`, `File`, `Array`, `Storage`, `ReadableStream`, `JSUint8Array`)
   define `<type>ToObject` internally but don't export it. -}
import Data.Aeson qualified as Aeson
import Data.ByteArray.Encoding qualified as BAE
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import GHC.Wasm
import Javascript.Imports.Internal
import Prelude

{- CR: `jsLog` calls `JSON.stringify`, so `logToConsole "hello"` logs `"hello"`
with extra JSON quotes, and `jsLog` will throw on circular DOM objects or BigInts
(`Int64`). Consider a dedicated `console.log($1)` import for `logToConsole`. -}
logToConsole :: Text -> IO ()
logToConsole = jsLog . unwrapJSString . toJSString . T.unpack

{- CR: This helper feels application-specific and out of place in a general DOM
subset library; it also returns `jsNull`, which isn't exported itself. -}
logErrorAndReturnNull :: Text -> IO JSVal
logErrorAndReturnNull errorMessage = logToConsole errorMessage >> pure jsNull

jsGetElementsByClass :: HTMLElement -> Text -> IO [HTMLElement]
jsGetElementsByClass element className =
  htmlCollectionToList =<< jsGetElementsByClassName element (toJSString $ T.unpack className)

{- CR: Missing `jsSetAttributeString` (and `jsSetAttributeBase64String` /
`jsRemoveAttribute`) counterparts, even though `jsGetBoolAttributeString` has
`jsSetBoolAttributeString` and `jsSetHTMLElementAttribute` already exists internally. -}
jsGetAttributeString :: HTMLElement -> Text -> IO (Maybe Text)
jsGetAttributeString element attributeName =
  jsGetHTMLElementAttribute element (toJSString $ T.unpack attributeName) >>= fromJSVal

jsGetAttributeBase64String :: HTMLElement -> Text -> IO (Maybe ByteString)
jsGetAttributeBase64String element attributeName = do
  maybeAttribute <- jsGetAttributeString element attributeName
  pure $ maybeAttribute >>= decodeBase64
  where
    decodeBase64 text =
      either (const Nothing) Just $ BAE.convertFromBase BAE.Base64 $ encodeUtf8 text

{- CR: Comment typo: should say "if the attribute doesn't exist" (not "element").
Also, `(== "true")` treats any non-"true" string (including invalid values) as
`Just False` — worth clarifying whether that's intentional or if only `"true"`/`"false"`
should be accepted. -}
-- Return Nothing if the attribute doesn't exist, otherwise return the truth value.
jsGetBoolAttributeString :: HTMLElement -> Text -> IO (Maybe Bool)
jsGetBoolAttributeString element attributeName =
  fmap (== "true") <$> jsGetAttributeString element attributeName

{- CR: `toJSString $ T.unpack ...` (and `T.pack . fromJSString`) is repeated
across many modules (`Document`, `Object`, `Storage`, `Primitives`, here).
A small shared `textToJSString` / `jsStringToText` helper would cut down boilerplate. -}
jsSetBoolAttributeString :: HTMLElement -> Text -> Bool -> IO ()
jsSetBoolAttributeString element attributeName truth =
  jsSetHTMLElementAttribute element (toJSString $ T.unpack attributeName) (unwrapJSString $ boolToJSString truth)
  where
    boolToJSString True = "true"
    boolToJSString False = "false"

{- CR: One-way Aeson -> `JSVal` conversion with no `jsValToAeson` counterpart
(similarly, `jsJSONParse` is exported without `jsJSONStringify`). -}
-- This parses the Aeson value into a js object
aesonToJSValIO :: (Aeson.ToJSON a) => a -> IO JSVal
aesonToJSValIO value = encodeJSString value >>= jsJSONParse

{- CR: "hard-coded Javascript string" is misleading — this returns a JSON-encoded
JavaScript string. -}
-- This leaves the Aeson value as a hard-coded Javascript string
aesonToJSValString :: (Aeson.ToJSON a) => a -> IO JSVal
aesonToJSValString value = unwrapJSString <$> encodeJSString value
