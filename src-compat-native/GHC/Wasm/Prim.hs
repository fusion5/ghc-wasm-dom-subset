module GHC.Wasm.Prim
  ( JSVal,
    JSString (..),
    JSException,
    WouldBlockException (..),
    freeJSVal,
    fromJSString,
    isJSFFIUsed,
    mkWeakJSVal,
    toJSString,
  )
where

import Control.Exception (Exception)
import Miso.DSL (FromJSVal (..), JSException, JSVal, ToJSVal (..), freeJSVal)
import Prelude (Bool (..), IO, Maybe, Show (..), String, error)
import System.Mem.Weak (Weak)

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

newtype JSString = JSString JSVal

instance ToJSVal JSString where
  toJSVal _ = error "toJSVal :: JSString -> IO JSVal"

instance FromJSVal JSString where
  fromJSVal _ = error "fromJSVal :: JSVal -> IO (Maybe JSString)"

newtype WouldBlockException = WouldBlockException String
  deriving (Show)

instance Exception WouldBlockException

fromJSString :: JSString -> String
fromJSString _ = error "fromJSString :: JSString -> String"

isJSFFIUsed :: Bool
isJSFFIUsed = False

mkWeakJSVal :: JSVal -> Maybe (IO ()) -> IO (Weak JSVal)
mkWeakJSVal _ _ = error "mkWeakJSVal :: JSVal -> Maybe (IO ()) -> IO (Weak JSVal)"

toJSString :: String -> JSString
toJSString _ = error "toJSString :: String -> JSString"
