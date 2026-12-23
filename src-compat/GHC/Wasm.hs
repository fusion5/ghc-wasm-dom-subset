{-# OPTIONS_GHC -Wno-orphans #-}

module GHC.Wasm
  ( module Export,
    jsUnwrapJSString,
  )
where

import Data.String (IsString (..))
import GHC.Wasm.Prim as Export

instance IsString JSString where
  fromString = toJSString

jsUnwrapJSString :: JSString -> JSVal
jsUnwrapJSString (JSString value) = value
