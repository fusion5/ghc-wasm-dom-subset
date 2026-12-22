module Javascript.Imports.Internal.Crypto
  ( Crypto (..),
    SubtleCrypto (..),
    CryptoKey (..),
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
  ( awaitStrict,
    jsSetProperty,
    withAwait,
    withCallFunction,
    withCreate,
    withGlobal,
    withJSVal,
    withNew,
    withToJSVal,
  )
import Javascript.Imports.Internal.Object (Object (..))
import Javascript.Imports.Internal.Uint8Array
  ( JSUint8Array (..),
    byteArrayToJSUint8Array,
    jsUint8ArrayToByteArray,
  )
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Miso.String qualified as MS
import Prelude

newtype Crypto = Crypto {cryptoToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof Crypto"
  jsIsCrypto :: JSVal -> Bool

instance FromJSVal Crypto where
  fromJSVal value =
    pure $
      if jsIsCrypto value
        then Just $ Crypto $ Object value
        else Nothing

newtype SubtleCrypto = SubtleCrypto {subtleCryptoToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof SubtleCrypto"
  jsIsSubtleCrypto :: JSVal -> Bool

instance FromJSVal SubtleCrypto where
  fromJSVal value =
    pure $
      if jsIsSubtleCrypto value
        then Just $ SubtleCrypto $ Object value
        else Nothing

newtype CryptoKey = CryptoKey {cryptoKeyToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "$1 instanceof CryptoKey"
  jsIsCryptoKey :: JSVal -> Bool

instance FromJSVal CryptoKey where
  fromJSVal value =
    pure $
      if jsIsCryptoKey value
        then Just $ CryptoKey $ Object value
        else Nothing

data CryptoHash
  = SHA1
  | SHA256
  | SHA384
  | SHA512
  deriving (Show, Eq)

data KeyUsage
  = KeyEncrypt
  | KeyDecrypt
  | KeySign
  | KeyVerify
  | KeyDeriveKey
  | KeyDeriveBits
  | KeyWrapKey
  | KeyUnwrapKey
  deriving (Show, Eq)

data ImportKeyAlgorithm
  = ImportPBKDF2
  | ImportHKDF
  | ImportHMAC CryptoHash (Maybe Int)
  | ImportAESGCM
  | ImportAESCBC
  | ImportAESCTR
  | ImportAESKW
  deriving (Show, Eq)

data PBKDF2Params bytes = PBKDF2Params
  { pbkdf2Hash :: CryptoHash,
    pbkdf2Salt :: bytes,
    pbkdf2Iterations :: Int
  }
  deriving (Show, Eq, Functor)

data HKDFParams bytes = HKDFParams
  { hkdfHash :: CryptoHash,
    hkdfSalt :: bytes,
    hkdfInfo :: bytes
  }
  deriving (Show, Eq, Functor)

data DeriveAlgorithm bytes
  = DerivePBKDF2 (PBKDF2Params bytes)
  | DeriveHKDF (HKDFParams bytes)
  deriving (Show, Eq, Functor)

data DerivedKeyAlgorithm
  = DerivedHMAC CryptoHash (Maybe Int)
  | DerivedAESGCM Int
  | DerivedAESCBC Int
  | DerivedAESCTR Int
  | DerivedAESKW Int
  deriving (Show, Eq)

jsCrypto :: IO Crypto
jsCrypto = Crypto . Object <$> DSL.jsg "crypto"

jsCryptoSubtle :: Crypto -> IO SubtleCrypto
jsCryptoSubtle (Crypto (Object crypto)) =
  SubtleCrypto . Object <$> FFI.getProperty crypto "subtle"

foreign import javascript unsafe "($1).getRandomValues(new Uint8Array(__exports.memory.buffer, $2, $3))"
  jsCryptoGetRandomValues :: Crypto -> Ptr Word8 -> IOSize -> IO ()

type IOSize = Int

getRandomBytes :: (BA.ByteArray a) => Crypto -> Word16 -> IO a
getRandomBytes crypto size =
  BA.create byteCount $ \bufferPointer -> jsCryptoGetRandomValues crypto bufferPointer byteCount
  where
    byteCount = fromIntegral size

randomUUID :: Crypto -> IO Text
randomUUID (Crypto (Object crypto)) =
  withCallFunction crypto "randomUUID" () (fromJSValUnchecked >=> evaluate)

jsSubtleDigest ::
  (BA.ByteArrayAccess input, BA.ByteArray out) =>
  SubtleCrypto ->
  CryptoHash ->
  input ->
  IO out
jsSubtleDigest (SubtleCrypto (Object rawSubtle)) hashAlgo inputBytes =
  withByteArrayJSVal inputBytes $ \rawInput ->
    withCallFunction rawSubtle "digest" (cryptoHashName hashAlgo, rawInput) $ \promise ->
      withAwait promise arrayBufferToByteArray

jsSubtleImportKeyRaw ::
  (BA.ByteArrayAccess keyBytes) =>
  SubtleCrypto ->
  keyBytes ->
  ImportKeyAlgorithm ->
  Bool ->
  [KeyUsage] ->
  IO CryptoKey
jsSubtleImportKeyRaw (SubtleCrypto (Object rawSubtle)) keyBytes algorithm extractable usages =
  withByteArrayJSVal keyBytes $ \rawKeyData ->
    withImportKeyAlgorithm algorithm $ \rawAlgorithm ->
      withKeyUsages usages $ \rawUsages ->
        withCallFunction rawSubtle "importKey" (rawFormat, rawKeyData, rawAlgorithm, extractable, rawUsages) $ \promise ->
          CryptoKey . Object <$> awaitStrict promise

jsSubtleDeriveKey ::
  (BA.ByteArrayAccess saltBytes) =>
  SubtleCrypto ->
  DeriveAlgorithm saltBytes ->
  CryptoKey ->
  DerivedKeyAlgorithm ->
  Bool ->
  [KeyUsage] ->
  IO CryptoKey
jsSubtleDeriveKey (SubtleCrypto (Object rawSubtle)) deriveAlgo (CryptoKey (Object rawBaseKey)) derivedKeyAlgo extractable usages =
  withDeriveAlgorithm deriveAlgo $ \rawDeriveAlgo ->
    withDerivedKeyAlgorithm derivedKeyAlgo $ \rawDerivedKeyAlgo ->
      withKeyUsages usages $ \rawUsages ->
        withCallFunction rawSubtle "deriveKey" (rawDeriveAlgo, rawBaseKey, rawDerivedKeyAlgo, extractable, rawUsages) $ \promise ->
          CryptoKey . Object <$> awaitStrict promise

jsSubtleDeriveBits ::
  (BA.ByteArrayAccess saltBytes, BA.ByteArray out) =>
  SubtleCrypto ->
  DeriveAlgorithm saltBytes ->
  CryptoKey ->
  Int ->
  IO out
jsSubtleDeriveBits (SubtleCrypto (Object rawSubtle)) deriveAlgo (CryptoKey (Object rawBaseKey)) lengthBits =
  withDeriveAlgorithm deriveAlgo $ \rawDeriveAlgo ->
    withCallFunction rawSubtle "deriveBits" (rawDeriveAlgo, rawBaseKey, lengthBits) $ \promise ->
      withAwait promise arrayBufferToByteArray

jsSubtleExportKeyRaw ::
  (BA.ByteArray out) =>
  SubtleCrypto ->
  CryptoKey ->
  IO out
jsSubtleExportKeyRaw (SubtleCrypto (Object rawSubtle)) (CryptoKey (Object rawKey)) =
  withCallFunction rawSubtle "exportKey" (rawFormat, rawKey) $ \promise ->
    withAwait promise arrayBufferToByteArray

-- Internal marshaling helpers

rawFormat :: MS.MisoString
rawFormat = "raw"

cryptoHashName :: CryptoHash -> MS.MisoString
cryptoHashName SHA1 = "SHA-1"
cryptoHashName SHA256 = "SHA-256"
cryptoHashName SHA384 = "SHA-384"
cryptoHashName SHA512 = "SHA-512"

keyUsageName :: KeyUsage -> MS.MisoString
keyUsageName KeyEncrypt = "encrypt"
keyUsageName KeyDecrypt = "decrypt"
keyUsageName KeySign = "sign"
keyUsageName KeyVerify = "verify"
keyUsageName KeyDeriveKey = "deriveKey"
keyUsageName KeyDeriveBits = "deriveBits"
keyUsageName KeyWrapKey = "wrapKey"
keyUsageName KeyUnwrapKey = "unwrapKey"

withByteArrayJSVal :: (BA.ByteArrayAccess bytes) => bytes -> (JSVal -> IO a) -> IO a
withByteArrayJSVal bytes =
  withJSVal (byteArrayToJSUint8Array bytes >>= toJSVal)

withKeyUsages :: [KeyUsage] -> (JSVal -> IO a) -> IO a
withKeyUsages usages =
  withToJSVal (map keyUsageName usages)

arrayBufferToByteArray :: (BA.ByteArray out) => JSVal -> IO out
arrayBufferToByteArray arrayBuffer =
  withGlobal "Uint8Array" $ \uint8Ctor ->
    withNew uint8Ctor [arrayBuffer] $ \rawUint8 ->
      jsUint8ArrayToByteArray (JSUint8Array (Object rawUint8))

withImportKeyAlgorithm :: ImportKeyAlgorithm -> (JSVal -> IO a) -> IO a
withImportKeyAlgorithm ImportPBKDF2 action =
  withNamedAlgorithm "PBKDF2" action
withImportKeyAlgorithm ImportHKDF action =
  withNamedAlgorithm "HKDF" action
withImportKeyAlgorithm (ImportHMAC hashAlgo maybeLengthBits) action =
  withCreate $ \obj -> do
    jsSetProperty obj "name" ("HMAC" :: MS.MisoString)
    jsSetProperty obj "hash" (cryptoHashName hashAlgo)
    forM_ maybeLengthBits (jsSetProperty obj "length")
    action obj
withImportKeyAlgorithm ImportAESGCM action =
  withNamedAlgorithm "AES-GCM" action
withImportKeyAlgorithm ImportAESCBC action =
  withNamedAlgorithm "AES-CBC" action
withImportKeyAlgorithm ImportAESCTR action =
  withNamedAlgorithm "AES-CTR" action
withImportKeyAlgorithm ImportAESKW action =
  withNamedAlgorithm "AES-KW" action

withDeriveAlgorithm :: (BA.ByteArrayAccess bytes) => DeriveAlgorithm bytes -> (JSVal -> IO a) -> IO a
withDeriveAlgorithm (DerivePBKDF2 PBKDF2Params {..}) action =
  withByteArrayJSVal pbkdf2Salt $ \rawSalt ->
    withCreate $ \obj -> do
      jsSetProperty obj "name" ("PBKDF2" :: MS.MisoString)
      jsSetProperty obj "hash" (cryptoHashName pbkdf2Hash)
      jsSetProperty obj "salt" rawSalt
      jsSetProperty obj "iterations" pbkdf2Iterations
      action obj
withDeriveAlgorithm (DeriveHKDF HKDFParams {..}) action =
  withByteArrayJSVal hkdfSalt $ \rawSalt ->
    withByteArrayJSVal hkdfInfo $ \rawInfo ->
      withCreate $ \obj -> do
        jsSetProperty obj "name" ("HKDF" :: MS.MisoString)
        jsSetProperty obj "hash" (cryptoHashName hkdfHash)
        jsSetProperty obj "salt" rawSalt
        jsSetProperty obj "info" rawInfo
        action obj

withDerivedKeyAlgorithm :: DerivedKeyAlgorithm -> (JSVal -> IO a) -> IO a
withDerivedKeyAlgorithm (DerivedHMAC hashAlgo maybeLengthBits) action =
  withCreate $ \obj -> do
    jsSetProperty obj "name" ("HMAC" :: MS.MisoString)
    jsSetProperty obj "hash" (cryptoHashName hashAlgo)
    forM_ maybeLengthBits (jsSetProperty obj "length")
    action obj
withDerivedKeyAlgorithm (DerivedAESGCM lengthBits) action =
  withAesKeyAlgorithm "AES-GCM" lengthBits action
withDerivedKeyAlgorithm (DerivedAESCBC lengthBits) action =
  withAesKeyAlgorithm "AES-CBC" lengthBits action
withDerivedKeyAlgorithm (DerivedAESCTR lengthBits) action =
  withAesKeyAlgorithm "AES-CTR" lengthBits action
withDerivedKeyAlgorithm (DerivedAESKW lengthBits) action =
  withAesKeyAlgorithm "AES-KW" lengthBits action

withNamedAlgorithm :: MS.MisoString -> (JSVal -> IO a) -> IO a
withNamedAlgorithm algoName action =
  withCreate $ \obj -> do
    jsSetProperty obj "name" algoName
    action obj

withAesKeyAlgorithm :: MS.MisoString -> Int -> (JSVal -> IO a) -> IO a
withAesKeyAlgorithm algoName lengthBits action =
  withCreate $ \obj -> do
    jsSetProperty obj "name" algoName
    jsSetProperty obj "length" lengthBits
    action obj
