module Javascript.Imports.Internal.Crypto
  ( JSCrypto (..),
    JSSubtleCrypto (..),
    JSCryptoKey (..),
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
  )
where

import Control.Exception (evaluate)
import Control.Monad (forM_, (>=>))
import Data.ByteArray qualified as BA
import Data.Text (Text)
import Data.Word (Word16, Word8)
import Foreign.Ptr (Ptr)
import GHC.Wasm
import Javascript.Imports.Internal.DSL
  ( jsAwaitStrict,
    jsSetProperty,
    jsWithAwait,
    jsWithCallFunction,
    jsWithCreate,
    jsWithGlobal,
    jsWithJSVal,
    jsWithNew,
    jsWithToJSVal,
  )
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.Uint8Array
  ( JSUint8Array (..),
    jsByteArrayToJSUint8Array,
    jsUint8ArrayToByteArray,
  )
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Miso.String qualified as MS
import Prelude

newtype JSCrypto = JSCrypto {jsCryptoToObject :: JSObject}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof Crypto"
  jsIsCrypto :: JSVal -> Bool

instance FromJSVal JSCrypto where
  fromJSVal value =
    pure $
      if jsIsCrypto value
        then Just $ JSCrypto $ JSObject value
        else Nothing

newtype JSSubtleCrypto = JSSubtleCrypto {jsSubtleCryptoToObject :: JSObject}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof SubtleCrypto"
  jsIsSubtleCrypto :: JSVal -> Bool

instance FromJSVal JSSubtleCrypto where
  fromJSVal value =
    pure $
      if jsIsSubtleCrypto value
        then Just $ JSSubtleCrypto $ JSObject value
        else Nothing

newtype JSCryptoKey = JSCryptoKey {jsCryptoKeyToObject :: JSObject}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof CryptoKey"
  jsIsCryptoKey :: JSVal -> Bool

instance FromJSVal JSCryptoKey where
  fromJSVal value =
    pure $
      if jsIsCryptoKey value
        then Just $ JSCryptoKey $ JSObject value
        else Nothing

data JSCryptoHash
  = JSSHA1
  | JSSHA256
  | JSSHA384
  | JSSHA512
  deriving (Show, Eq)

data JSKeyUsage
  = JSKeyEncrypt
  | JSKeyDecrypt
  | JSKeySign
  | JSKeyVerify
  | JSKeyDeriveKey
  | JSKeyDeriveBits
  | JSKeyWrapKey
  | JSKeyUnwrapKey
  deriving (Show, Eq)

data JSImportKeyAlgorithm
  = JSImportPBKDF2
  | JSImportHKDF
  | JSImportHMAC JSCryptoHash (Maybe Int)
  | JSImportAESGCM
  | JSImportAESCBC
  | JSImportAESCTR
  | JSImportAESKW
  deriving (Show, Eq)

data JSPBKDF2Params bytes = JSPBKDF2Params
  { jsPbkdf2Hash :: JSCryptoHash,
    jsPbkdf2Salt :: bytes,
    jsPbkdf2Iterations :: Int
  }
  deriving (Show, Eq, Functor)

data JSHKDFParams bytes = JSHKDFParams
  { jsHkdfHash :: JSCryptoHash,
    jsHkdfSalt :: bytes,
    jsHkdfInfo :: bytes
  }
  deriving (Show, Eq, Functor)

data JSDeriveAlgorithm bytes
  = JSDerivePBKDF2 (JSPBKDF2Params bytes)
  | JSDeriveHKDF (JSHKDFParams bytes)
  deriving (Show, Eq, Functor)

data JSDerivedKeyAlgorithm
  = JSDerivedHMAC JSCryptoHash (Maybe Int)
  | JSDerivedAESGCM Int
  | JSDerivedAESCBC Int
  | JSDerivedAESCTR Int
  | JSDerivedAESKW Int
  deriving (Show, Eq)

jsCrypto :: IO JSCrypto
jsCrypto = JSCrypto . JSObject <$> DSL.jsg "crypto"

jsCryptoSubtle :: JSCrypto -> IO JSSubtleCrypto
jsCryptoSubtle (JSCrypto (JSObject crypto)) =
  JSSubtleCrypto . JSObject <$> FFI.getProperty crypto "subtle"

foreign import javascript unsafe "($1).getRandomValues(new Uint8Array(__exports.memory.buffer, $2, $3))"
  jsCryptoGetRandomValues :: JSCrypto -> Ptr Word8 -> IOSize -> IO ()

type IOSize = Int

jsGetRandomBytes :: (BA.ByteArray a) => JSCrypto -> Word16 -> IO a
jsGetRandomBytes crypto size =
  BA.create byteCount $ \bufferPointer -> jsCryptoGetRandomValues crypto bufferPointer byteCount
  where
    byteCount = fromIntegral size

jsRandomUUID :: JSCrypto -> IO Text
jsRandomUUID (JSCrypto (JSObject crypto)) =
  jsWithCallFunction crypto "randomUUID" () (fromJSValUnchecked >=> evaluate)

jsSubtleDigest ::
  (BA.ByteArrayAccess input, BA.ByteArray out) =>
  JSSubtleCrypto ->
  JSCryptoHash ->
  input ->
  IO out
jsSubtleDigest (JSSubtleCrypto (JSObject rawSubtle)) hashAlgo inputBytes =
  withByteArrayJSVal inputBytes $ \rawInput ->
    jsWithCallFunction rawSubtle "digest" (cryptoHashName hashAlgo, rawInput) $ \promise ->
      jsWithAwait promise arrayBufferToByteArray

jsSubtleImportKeyRaw ::
  (BA.ByteArrayAccess keyBytes) =>
  JSSubtleCrypto ->
  keyBytes ->
  JSImportKeyAlgorithm ->
  Bool ->
  [JSKeyUsage] ->
  IO JSCryptoKey
jsSubtleImportKeyRaw (JSSubtleCrypto (JSObject rawSubtle)) keyBytes algorithm extractable usages =
  withByteArrayJSVal keyBytes $ \rawKeyData ->
    withImportKeyAlgorithm algorithm $ \rawAlgorithm ->
      withKeyUsages usages $ \rawUsages ->
        jsWithCallFunction rawSubtle "importKey" (rawFormat, rawKeyData, rawAlgorithm, extractable, rawUsages) $ \promise ->
          JSCryptoKey . JSObject <$> jsAwaitStrict promise

jsSubtleDeriveKey ::
  (BA.ByteArrayAccess saltBytes) =>
  JSSubtleCrypto ->
  JSDeriveAlgorithm saltBytes ->
  JSCryptoKey ->
  JSDerivedKeyAlgorithm ->
  Bool ->
  [JSKeyUsage] ->
  IO JSCryptoKey
jsSubtleDeriveKey (JSSubtleCrypto (JSObject rawSubtle)) deriveAlgo (JSCryptoKey (JSObject rawBaseKey)) derivedKeyAlgo extractable usages =
  withDeriveAlgorithm deriveAlgo $ \rawDeriveAlgo ->
    withDerivedKeyAlgorithm derivedKeyAlgo $ \rawDerivedKeyAlgo ->
      withKeyUsages usages $ \rawUsages ->
        jsWithCallFunction rawSubtle "deriveKey" (rawDeriveAlgo, rawBaseKey, rawDerivedKeyAlgo, extractable, rawUsages) $ \promise ->
          JSCryptoKey . JSObject <$> jsAwaitStrict promise

jsSubtleDeriveBits ::
  (BA.ByteArrayAccess saltBytes, BA.ByteArray out) =>
  JSSubtleCrypto ->
  JSDeriveAlgorithm saltBytes ->
  JSCryptoKey ->
  Int ->
  IO out
jsSubtleDeriveBits (JSSubtleCrypto (JSObject rawSubtle)) deriveAlgo (JSCryptoKey (JSObject rawBaseKey)) lengthBits =
  withDeriveAlgorithm deriveAlgo $ \rawDeriveAlgo ->
    jsWithCallFunction rawSubtle "deriveBits" (rawDeriveAlgo, rawBaseKey, lengthBits) $ \promise ->
      jsWithAwait promise arrayBufferToByteArray

jsSubtleExportKeyRaw ::
  (BA.ByteArray out) =>
  JSSubtleCrypto ->
  JSCryptoKey ->
  IO out
jsSubtleExportKeyRaw (JSSubtleCrypto (JSObject rawSubtle)) (JSCryptoKey (JSObject rawKey)) =
  jsWithCallFunction rawSubtle "exportKey" (rawFormat, rawKey) $ \promise ->
    jsWithAwait promise arrayBufferToByteArray

-- Internal marshaling helpers

rawFormat :: MS.MisoString
rawFormat = "raw"

cryptoHashName :: JSCryptoHash -> MS.MisoString
cryptoHashName JSSHA1 = "SHA-1"
cryptoHashName JSSHA256 = "SHA-256"
cryptoHashName JSSHA384 = "SHA-384"
cryptoHashName JSSHA512 = "SHA-512"

keyUsageName :: JSKeyUsage -> MS.MisoString
keyUsageName JSKeyEncrypt = "encrypt"
keyUsageName JSKeyDecrypt = "decrypt"
keyUsageName JSKeySign = "sign"
keyUsageName JSKeyVerify = "verify"
keyUsageName JSKeyDeriveKey = "deriveKey"
keyUsageName JSKeyDeriveBits = "deriveBits"
keyUsageName JSKeyWrapKey = "wrapKey"
keyUsageName JSKeyUnwrapKey = "unwrapKey"

withByteArrayJSVal :: (BA.ByteArrayAccess bytes) => bytes -> (JSVal -> IO a) -> IO a
withByteArrayJSVal bytes =
  jsWithJSVal (jsByteArrayToJSUint8Array bytes >>= toJSVal)

withKeyUsages :: [JSKeyUsage] -> (JSVal -> IO a) -> IO a
withKeyUsages usages =
  jsWithToJSVal (map keyUsageName usages)

arrayBufferToByteArray :: (BA.ByteArray out) => JSVal -> IO out
arrayBufferToByteArray arrayBuffer =
  jsWithGlobal "Uint8Array" $ \uint8Ctor ->
    jsWithNew uint8Ctor [arrayBuffer] $ \rawUint8 ->
      jsUint8ArrayToByteArray (JSUint8Array (JSObject rawUint8))

withImportKeyAlgorithm :: JSImportKeyAlgorithm -> (JSVal -> IO a) -> IO a
withImportKeyAlgorithm JSImportPBKDF2 action =
  withNamedAlgorithm "PBKDF2" action
withImportKeyAlgorithm JSImportHKDF action =
  withNamedAlgorithm "HKDF" action
withImportKeyAlgorithm (JSImportHMAC hashAlgo maybeLengthBits) action =
  jsWithCreate $ \obj -> do
    jsSetProperty obj "name" ("HMAC" :: MS.MisoString)
    jsSetProperty obj "hash" (cryptoHashName hashAlgo)
    forM_ maybeLengthBits (jsSetProperty obj "length")
    action obj
withImportKeyAlgorithm JSImportAESGCM action =
  withNamedAlgorithm "AES-GCM" action
withImportKeyAlgorithm JSImportAESCBC action =
  withNamedAlgorithm "AES-CBC" action
withImportKeyAlgorithm JSImportAESCTR action =
  withNamedAlgorithm "AES-CTR" action
withImportKeyAlgorithm JSImportAESKW action =
  withNamedAlgorithm "AES-KW" action

withDeriveAlgorithm :: (BA.ByteArrayAccess bytes) => JSDeriveAlgorithm bytes -> (JSVal -> IO a) -> IO a
withDeriveAlgorithm (JSDerivePBKDF2 JSPBKDF2Params {..}) action =
  withByteArrayJSVal jsPbkdf2Salt $ \rawSalt ->
    jsWithCreate $ \obj -> do
      jsSetProperty obj "name" ("PBKDF2" :: MS.MisoString)
      jsSetProperty obj "hash" (cryptoHashName jsPbkdf2Hash)
      jsSetProperty obj "salt" rawSalt
      jsSetProperty obj "iterations" jsPbkdf2Iterations
      action obj
withDeriveAlgorithm (JSDeriveHKDF JSHKDFParams {..}) action =
  withByteArrayJSVal jsHkdfSalt $ \rawSalt ->
    withByteArrayJSVal jsHkdfInfo $ \rawInfo ->
      jsWithCreate $ \obj -> do
        jsSetProperty obj "name" ("HKDF" :: MS.MisoString)
        jsSetProperty obj "hash" (cryptoHashName jsHkdfHash)
        jsSetProperty obj "salt" rawSalt
        jsSetProperty obj "info" rawInfo
        action obj

withDerivedKeyAlgorithm :: JSDerivedKeyAlgorithm -> (JSVal -> IO a) -> IO a
withDerivedKeyAlgorithm (JSDerivedHMAC hashAlgo maybeLengthBits) action =
  jsWithCreate $ \obj -> do
    jsSetProperty obj "name" ("HMAC" :: MS.MisoString)
    jsSetProperty obj "hash" (cryptoHashName hashAlgo)
    forM_ maybeLengthBits (jsSetProperty obj "length")
    action obj
withDerivedKeyAlgorithm (JSDerivedAESGCM lengthBits) action =
  withAesKeyAlgorithm "AES-GCM" lengthBits action
withDerivedKeyAlgorithm (JSDerivedAESCBC lengthBits) action =
  withAesKeyAlgorithm "AES-CBC" lengthBits action
withDerivedKeyAlgorithm (JSDerivedAESCTR lengthBits) action =
  withAesKeyAlgorithm "AES-CTR" lengthBits action
withDerivedKeyAlgorithm (JSDerivedAESKW lengthBits) action =
  withAesKeyAlgorithm "AES-KW" lengthBits action

withNamedAlgorithm :: MS.MisoString -> (JSVal -> IO a) -> IO a
withNamedAlgorithm algoName action =
  jsWithCreate $ \obj -> do
    jsSetProperty obj "name" algoName
    action obj

withAesKeyAlgorithm :: MS.MisoString -> Int -> (JSVal -> IO a) -> IO a
withAesKeyAlgorithm algoName lengthBits action =
  jsWithCreate $ \obj -> do
    jsSetProperty obj "name" algoName
    jsSetProperty obj "length" lengthBits
    action obj
