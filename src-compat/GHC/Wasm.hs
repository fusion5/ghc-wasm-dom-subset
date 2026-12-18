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
import Relude

unwrapJSString :: JSString -> JSVal
unwrapJSString (JSString val) = val

decodeJSString :: (Aeson.FromJSON a) => JSString -> Either Text a
decodeJSString =
  mapLeft fromString . Aeson.eitherDecode . encodeUtf8 . fromJSString

encodeJSString :: (Aeson.ToJSON a) => a -> JSString
encodeJSString = toJSString . decodeUtf8 . Aeson.encode
