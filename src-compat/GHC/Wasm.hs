{-# OPTIONS_GHC -Wno-orphans #-}

module GHC.Wasm
  ( module Export,
    unwrapJSString,
  )
where

import Data.String (IsString (..))
import GHC.Wasm.Prim as Export

instance IsString JSString where
  fromString = toJSString

unwrapJSString :: JSString -> JSVal
unwrapJSString (JSString value) = value
