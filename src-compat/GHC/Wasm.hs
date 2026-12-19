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

{- CR: Move `instance IsString JSString` from `Javascript.Imports` into this
   module (or `GHC.Wasm.Prim`) so it is not an orphan instance. -}
unwrapJSString :: JSString -> JSVal
unwrapJSString (JSString val) = val

{- CR: `decodeJSString` and `encodeJSString` round-trip through `[Char]` and lazy
   `Text` (`fromJSString` -> `TL.pack` -> `TLE.encodeUtf8`). For large payloads,
   consider encoding/decoding UTF-8 directly via `TextEncoder`/`TextDecoder` +
   `Uint8Array` (or `ByteString`), and prefer `TLE.decodeUtf8Lenient` over
   partial `TLE.decodeUtf8`. -}
decodeJSString :: (Aeson.FromJSON a) => JSString -> Either Text a
decodeJSString =
  mapLeft T.pack . Aeson.eitherDecode . TLE.encodeUtf8 . TL.pack . fromJSString

encodeJSString :: (Aeson.ToJSON a) => a -> JSString
encodeJSString = toJSString . TL.unpack . TLE.decodeUtf8 . Aeson.encode
