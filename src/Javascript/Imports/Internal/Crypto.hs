module Javascript.Imports.Internal.Crypto
  ( Crypto (..),
    jsCrypto,
    getRandomBytes,
    randomUUID,
  )
where

import Data.ByteArray qualified as BA
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word16, Word8)
import Foreign.Ptr (Ptr)
import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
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

foreign import javascript unsafe "globalThis.crypto"
  jsCrypto :: IO Crypto

foreign import javascript unsafe "($1).getRandomValues(new Uint8Array(__exports.memory.buffer, $2, $3))"
  jsCryptoGetRandomValues :: Crypto -> Ptr Word8 -> Int -> IO ()

foreign import javascript unsafe "($1).randomUUID()"
  jsCryptoRandomUUID :: Crypto -> IO JSString

getRandomBytes :: (BA.ByteArray a) => Crypto -> Word16 -> IO a
getRandomBytes crypto size =
  BA.create byteCount $ \bufferPointer -> jsCryptoGetRandomValues crypto bufferPointer byteCount
  where
    byteCount = fromIntegral size

randomUUID :: Crypto -> IO Text
randomUUID crypto =
  T.pack . fromJSString <$> jsCryptoRandomUUID crypto
