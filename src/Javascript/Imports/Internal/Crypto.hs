module Javascript.Imports.Internal.Crypto
  ( Crypto (..),
    jsCrypto,
    getRandomBytes,
    randomUUID,
  )
where

import Data.ByteArray qualified as BA
import Data.Text (Text)
import Data.Word (Word16, Word8)
import Foreign.Ptr (Ptr)
import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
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

jsCrypto :: IO Crypto
jsCrypto = Crypto . Object <$> DSL.jsg "crypto"

foreign import javascript unsafe "($1).getRandomValues(new Uint8Array(__exports.memory.buffer, $2, $3))"
  jsCryptoGetRandomValues :: Crypto -> Ptr Word8 -> Int -> IO ()

getRandomBytes :: (BA.ByteArray a) => Crypto -> Word16 -> IO a
getRandomBytes crypto size =
  BA.create byteCount $ \bufferPointer -> jsCryptoGetRandomValues crypto bufferPointer byteCount
  where
    byteCount = fromIntegral size

randomUUID :: Crypto -> IO Text
randomUUID (Crypto (Object crypto)) =
  FFI.callFunction crypto "randomUUID" () >>= DSL.fromJSValUnchecked
