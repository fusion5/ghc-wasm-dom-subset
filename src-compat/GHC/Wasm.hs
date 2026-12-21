{-# OPTIONS_GHC -Wno-orphans #-}

module GHC.Wasm
  ( module Export,
    unwrapJSString,
  )
where

#ifdef WASM
import Miso.String ()
#else
import Data.String (IsString (..))
#endif
import GHC.Wasm.Prim as Export

#ifndef WASM
instance IsString JSString where
  fromString = toJSString
#endif

unwrapJSString :: JSString -> JSVal
unwrapJSString (JSString value) = value
