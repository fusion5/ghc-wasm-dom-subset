{-# OPTIONS_GHC -Wno-orphans #-}

module GHC.Wasm
  ( module Export,
    jsUnwrapJSString,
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

jsUnwrapJSString :: JSString -> JSVal
jsUnwrapJSString (JSString value) = value
