-- | Core marshaling typeclasses for converting between Haskell values and
-- opaque JavaScript 'JSVal's.
--
-- Why these classes exist:
--
-- * They avoid a combinatorial explosion of per-type getters and setters
--   (e.g. separate @jsGetFieldObject@, @jsGetAttributeArray@, @jsIntProperty@
--   functions for every Haskell type) by enabling generic operations such as
--   @getObjectField@, @setObjectField@, and typed list marshaling.
-- * 'FromJSVal' returns @IO (Maybe a)@ so instances can perform runtime JS
--   type checks (returning 'Nothing' on mismatch rather than throwing or
--   silently coercing) as well as effectful conversions (e.g. copying a JS
--   @Uint8Array@ into a Haskell @ByteString@).
-- * This module intentionally contains only the class definitions so that
--   each @Javascript.Imports.Internal.*@ module can import it and declare
--   instances next to its own type without circular dependencies.
module Javascript.Imports.Internal.JSVal
  ( ToJSVal (..),
    FromJSVal (..),
  )
where

import GHC.Wasm
import Prelude

-- | Marshal a Haskell value into a JavaScript 'JSVal'.
class ToJSVal a where
  toJSVal :: a -> IO JSVal

-- | Safely unmarshal a JavaScript 'JSVal' into a Haskell value, returning
-- 'Nothing' if the runtime JS value does not match the expected type.
class FromJSVal a where
  fromJSVal :: JSVal -> IO (Maybe a)
