module GHC.Wasm.Prim
  ( module GHC.Wasm.Prim,
  )
where

import Prelude (String, error)

-- | These are left here to emulate WASM to maintain HLS functionality

{-

Actual GHC.Wasm.Prim contents:

type JSException :: *
newtype JSException = JSException JSVal
type JSString :: *
newtype JSString = JSString JSVal
type JSVal :: *
data JSVal
  = ghc-internal-9.1401.0:GHC.Internal.Wasm.Prim.Types.JSVal ghc-internal-9.1401.0:GHC.Internal.Wasm.Prim.Types.JSVal#
type WouldBlockException :: *
newtype WouldBlockException = WouldBlockException String
freeJSVal :: JSVal -> IO ()
fromJSString :: JSString -> String
isJSFFIUsed :: Bool
mkWeakJSVal ::
  JSVal
  -> Maybe (IO ())
  -> IO (ghc-internal-9.1401.0:GHC.Internal.Weak.Weak JSVal)
toJSString :: String -> JSString
-}

data JSVal = JSVal

newtype JSString = JSString JSVal

data JSException = JSException

toJSString :: String -> JSString
toJSString _ = error "toJSString :: String -> JSString"

fromJSString :: JSString -> String
fromJSString _ = error "fromJSString :: JSString -> String"
