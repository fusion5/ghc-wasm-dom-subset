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
    checkIfObject,
    checkIfHTMLFormElement,
    htmlFormElement,
    jsHTMLFormElementSubmit,
    getRandomBytes,
    getRandomBytesArray,
    jsArrayToList,
    jsAwait,
    jsDocument,
    jsEmptyArray,
    jsEventPreventDefault,
    jsFileStream,
    jsGetAttributeBase64String,
    jsGetAttributeString,
    jsGetAttributeArray,
    jsGetChecked,
    jsGetElementById,
    jsGetElementsByClass,
    jsGetFieldObject,
    jsGetUUIDAttributeASCIIString,
    jsHTMLElementAddEventListener,
    jsHTMLElementToObject,
    jsHTMLElementInnerHTML,
    jsInt64Property,
    jsJSONParse,
    jsLeftObject,
    jsPair,
    jsPointer,
    jsProperty,
    jsPush,
    jsRightObject,
    jsStreamToStream,
    jsToPointer,
    jsToString,
    jsValToString,
    -- For debugging:
    jsLog,
    jsSetField,
    listToJSArray,
    localStoreGet,
    localStoreRemove,
    localStoreSet,
    logErrorAndReturnNull,
    logToConsole,
    mkEventListener,
    mkJSUint8Array,
    randomUUID,
    sessionStoreGet,
    sessionStoreRemove,
    sessionStoreSet,
    streamToJSStream,
    toByteString,
    jsGetBoolAttributeString,
    jsSetBoolAttributeString,
  )
where

{- CR: Architectural decomposition: this single module currently mixes DOM
   manipulation, Web Storage (`localStorage`/`sessionStorage`), Web Streams,
   Web Crypto, Aeson/JSON interop, and app-specific glue (`hash`,
   `jsLeftObject`/`jsRightObject`/`jsPair`, `logErrorAndReturnNull`).
   Splitting into focused public modules (`Javascript.DOM.*`,
   `Javascript.Streams`, `Javascript.Storage`, `Javascript.Crypto`,
   `Javascript.JSON`) with `Javascript.Imports` optionally re-exporting them
   will make the API clearer and easier to evolve. -}
-- This exposes higher-level javascript imports and other glue code without JS* types

import Control.Monad (forM)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import Data.Aeson qualified as Aeson
import Data.ByteArray qualified as BA
import Data.ByteArray.Encoding qualified as BAE
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Unsafe qualified as BSU
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.UUID.Types qualified as UUID
import Foreign.Ptr (castPtr)
import GHC.Wasm
import Javascript.Imports.Internal
import Prelude
import Streaming.Prelude hiding (elem, map, mapMaybe, show, take)

newtype StreamError = StreamError Text
  deriving (Show, Eq)

{-
-- Naming scheme for getters: provide information in the name that's not available in the
-- type signature
--
-- jsGet<Thing><Javascript type?>
-- examples:
-- `jsGetChecked :: HTMLElement -> Bool' doesn't have a Javascript type because it's HTMLElement
-- which is already in the type.
--
-- `jsGetAttributeUint8Array :: Object -> Text -> IO (Maybe ByteString)` has a Javascript type
-- because it's important information: the JS value must be of type Uint8Array, otherwise it won't
-- work.
-}

{- CR: Orphan instance — move to `GHC.Wasm` (or `GHC.Wasm.Prim`) so `-Wno-orphans`
   is not required and downstream consumers don't depend on importing this module
   for `IsString JSString`. -}
instance IsString JSString where
  fromString = toJSString

toByteString :: JSUint8Array -> IO ByteString
toByteString jsArrayBuffer = do
  -- It might be more correct to use a stable pointer to avoid an edge case in which the pointer
  -- becomes invalid, since this is not an atomic operation across the js/wasm boundary, and
  -- wasm might resize its memory.buffer making this an operation with unknown consequences
  size <- jsUint8ArrayLength jsArrayBuffer
  BSI.create size $ jsCopyUint8ArrayToRTS jsArrayBuffer

mkJSUint8Array :: ByteString -> IO JSUint8Array
mkJSUint8Array bs =
  BSU.unsafeUseAsCStringLen bs $ \(ptr, size) ->
    jsCopyRTSToUint8Array (castPtr ptr) size

{- CR: Two issues with `localStore*` and `sessionStore*`:
   1. `B8.unpack` / `B8.pack` treats bytes as Latin-1 chars, which corrupts
      UTF-8 or arbitrary binary `ByteString` values across JS UTF-16 strings.
      Prefer `Text` (or Base64-encoded `ByteString`).
   2. `localStore*` and `sessionStore*` are duplicated; unify them behind a
      `Storage` newtype (`localStorage` / `sessionStorage`) with `storageGet`,
      `storageSet`, `storageRemove`. -}
localStoreSet :: Text -> ByteString -> IO ()
localStoreSet key value =
  jsLocalStoreSet (toJSString $ T.unpack key) (toJSString (B8.unpack value))

localStoreGet :: Text -> IO (Maybe ByteString)
localStoreGet key = do
  jsVal <- jsLocalStoreGet (toJSString $ T.unpack key)
  if jsIsString jsVal
    then pure $ Just $ B8.pack $ jsValToString jsVal
    else pure Nothing

jsValToJSString :: JSVal -> Maybe JSString
jsValToJSString jsValue =
  if jsIsString jsValue
    then Just $ JSString jsValue
    else Nothing

jsValToTextMaybe :: JSVal -> Maybe Text
jsValToTextMaybe = fmap (T.pack . fromJSString) . jsValToJSString

localStoreRemove :: Text -> IO ()
localStoreRemove = jsLocalStoreRemove . toJSString . T.unpack

-- Casts the JSVal to a String constructor. deprecated, use the safer jsValToJSString
jsValToString :: JSVal -> String
jsValToString = fromJSString . jsToString

sessionStoreSet :: Text -> ByteString -> IO ()
sessionStoreSet key value =
  jsSessionStoreSet (toJSString $ T.unpack key) (toJSString (B8.unpack value))

sessionStoreGet :: Text -> IO (Maybe ByteString)
sessionStoreGet key = do
  jsVal <- jsSessionStoreGet (toJSString $ T.unpack key)
  if jsIsString jsVal
    then pure $ Just $ B8.pack $ jsValToString jsVal
    else pure Nothing

sessionStoreRemove :: Text -> IO ()
sessionStoreRemove = jsSessionStoreRemove . toJSString . T.unpack

{- CR: `getRandomBytes` and `getRandomBytesArray` are identical duplicates —
   remove one. Also chunk requests into <= 65536-byte slices since
   `crypto.getRandomValues` throws `QuotaExceededError` above 65536 bytes. -}
getRandomBytes :: (BA.ByteArray a) => Int -> IO a
getRandomBytes size = BA.create size $ \ptr -> jsGetRandom ptr size

getRandomBytesArray :: (BA.ByteArray a) => Int -> IO a
getRandomBytesArray size = BA.create size $ \ptr -> jsGetRandom ptr size

{- CR: `jsStreamToStream` never releases the reader lock (`reader.releaseLock()`)
   on completion/exception, and never catches `JSException` into `ExceptT
   StreamError IO` (so a rejected `reader.read()` escapes as an unhandled
   exception rather than `Left (StreamError ...)`). -}
jsStreamToStream :: ReadableStream -> Stream (Of ByteString) (ExceptT StreamError IO) ()
jsStreamToStream jsReadableStream =
  liftIO (jsReadableStreamReader jsReadableStream) >>= go
  where
    go jsReader = do
      result <- liftIO $ jsReaderRead jsReader
      done <- liftIO $ jsStreamReaderResultDone result
      if done
        then pure ()
        else do
          chunk <- liftIO $ toByteString =<< jsStreamReaderResultValue result
          yield chunk
          go jsReader

randomUUID :: IO UUID.UUID
randomUUID = do
  uuidString <- jsRandomUUID
  case UUID.fromASCIIBytes $ B8.pack $ fromJSString uuidString of
    Nothing -> error "the impossible happened, javascript generated an invalid UUID"
    Just uuid -> pure uuid

{- CR: Memory leak: `jsStart`, `jsPull`, and `jsCancel` are JSFFI `"wrapper"`
   callbacks that retain Haskell closures (and the `IORef`) forever unless
   explicitly freed with `freeJSVal` (e.g. on `jsClose`, `jsError`, and inside
   `cancelCallback`). -}
streamToJSStream :: Stream (Of ByteString) (ExceptT StreamError IO) () -> IO ReadableStream
streamToJSStream initialStream = do
  st <- newIORef initialStream
  jsStart <- mkCallback startCallback
  jsPull <- mkCallback $ pullCallback st
  jsCancel <- mkCallback cancelCallback
  jsCreateStream jsStart jsPull jsCancel
  where
    startCallback _controller = pure ()
    pullCallback :: IORef (Stream (Of ByteString) (ExceptT StreamError IO) ()) -> JSVal -> IO ()
    pullCallback st controller = do
      currentStream <- readIORef st
      stepResult <- runExceptT $ next currentStream
      case stepResult of
        Left streamError -> do
          logToConsole $ T.unwords ["Stream error!", T.pack (show streamError)]
          jsError controller $ mkJSErrorValue streamError
        Right (Left ()) -> jsClose controller
        Right (Right (chunk, nextStream)) -> do
          mkJSUint8Array chunk >>= jsEnqueue controller
          writeIORef st nextStream
    cancelCallback _reason = pure ()
    mkJSErrorValue :: StreamError -> JSVal
    mkJSErrorValue = unwrapJSString . toJSString . show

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

{- CR: All of these DOM/Object getters (`jsGetAttributeString`,
   `jsGetUUIDAttributeASCIIString`, `jsGetAttributeBase64String`,
   `jsGetBoolAttributeString`, `jsGetChecked`) read mutable DOM state without
   `IO`, breaking referential transparency. Once the underlying FFI imports
   return `IO`, lift these into `IO` as well. -}
jsGetAttributeString :: HTMLElement -> Text -> Maybe Text
jsGetAttributeString e attributeName =
  jsValToTextMaybe $ jsGetHTMLElementAttribute e (toJSString $ T.unpack attributeName)

jsGetUUIDAttributeASCIIString :: HTMLElement -> Text -> Maybe UUID.UUID
jsGetUUIDAttributeASCIIString e attributeName = do
  bs <-
    B8.pack
      . fromJSString
      <$> jsValToJSString (jsGetHTMLElementAttribute e (toJSString $ T.unpack attributeName))
  UUID.fromASCIIBytes bs

jsGetAttributeBase64String :: HTMLElement -> Text -> Maybe ByteString
jsGetAttributeBase64String e attributeName = do
  raw <- encodeUtf8 <$> jsGetAttributeString e attributeName
  either (const Nothing) Just $ BAE.convertFromBase BAE.Base64 raw

{- CR: Validate the field with `checkIfUint8Array` instead of calling
   `jsCastToJSUint8Array` (which copies via `new Uint8Array(...)` and throws on
   non-iterable JS values). -}
jsGetAttributeArray :: Object -> Text -> IO (Maybe ByteString)
jsGetAttributeArray o attributeName =
  forM uint8Array $ toByteString . jsCastToJSUint8Array
  where
    uint8Array = getField o (toJSString $ T.unpack attributeName)

-- Return Nothing if the element doesn't exist, otherwise return the truth value.
jsGetBoolAttributeString :: HTMLElement -> Text -> Maybe Bool
jsGetBoolAttributeString e attributeName = fmap ((==) "true" . jsValToString) notNullValue
  where
    notNullValue =
      checkNotNull $ jsGetHTMLElementAttribute e (toJSString $ T.unpack attributeName)

jsSetBoolAttributeString :: HTMLElement -> Text -> Bool -> IO ()
jsSetBoolAttributeString e attributeName truth = do
  jsSetHTMLElementAttribute e (toJSString $ T.unpack attributeName) (unwrapJSString $ getVal truth)
  where
    getVal True = "true"
    getVal False = "false"

jsGetChecked :: HTMLElement -> Bool
jsGetChecked e =
  jsIsBoolean isChecked && jsToBoolean isChecked
  where
    isChecked = jsChecked e

-- This parses the Aeson value into a js object
aesonToJSValIO :: (Aeson.ToJSON a) => a -> IO JSVal
aesonToJSValIO = jsJSONParse . encodeJSString

-- This leaves the Aeson value as a hard-coded Javascript string
aesonToJSValString :: (Aeson.ToJSON a) => a -> JSVal
aesonToJSValString = unwrapJSString . encodeJSString
