module GHC.Wasm
  ( module Export,
    unwrapJSString,
  )
where

import Data.String (IsString (..))
import GHC.Wasm.Prim as Export

{- CR: This is an orphan instance (currently silenced globally via `-Wno-orphans`
in `ghc-wasm-dom-subset.cabal`). Prefer scoping `{-# OPTIONS_GHC -Wno-orphans #-}`
to this module instead of disabling `-Worphans` across the whole package. -}
instance IsString JSString where
  fromString = toJSString

unwrapJSString :: JSString -> JSVal
unwrapJSString (JSString value) = value
