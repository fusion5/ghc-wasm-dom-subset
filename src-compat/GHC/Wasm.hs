module GHC.Wasm
  ( module Export,
    unwrapJSString,
    decodeJSString,
    encodeJSString,
  )
where

import Data.Aeson qualified as Aeson
import Data.Either.Extra
import GHC.Wasm.Prim as Export
import Prelude
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE

unwrapJSString :: JSString -> JSVal
unwrapJSString (JSString val) = val

decodeJSString :: (Aeson.FromJSON a) => JSString -> Either Text a
decodeJSString =
  mapLeft T.pack . Aeson.eitherDecode . TLE.encodeUtf8 . TL.pack . fromJSString

encodeJSString :: (Aeson.ToJSON a) => a -> JSString
encodeJSString = toJSString . TL.unpack . TLE.decodeUtf8 . Aeson.encode
