module Javascript.Imports.Internal.DSL
  ( withJSVal,
    withJSG,
    withJSG0,
    withJSG2,
    withGetProperty,
    withCallFunction,
    callFunction_,
    withCreate,
    withCreateWith,
    withNew,
    withNewEvent,
    withToJSVal,
    awaitStrict,
    withAwait,
    jsSetProperty,
    jsNew,
  )
where

import Control.Exception (bracket, evaluate)
import Data.Bifunctor (first)
import Data.Text (Text)
import GHC.Wasm
import Miso.DSL (ToJSVal (..))
import Miso.DSL qualified as DSL
import Miso.FFI qualified as FFI
import Miso.String qualified as MS
import Prelude

withJSVal :: IO JSVal -> (JSVal -> IO a) -> IO a
withJSVal acquire = bracket acquire DSL.freeJSVal

withJSG :: Text -> (JSVal -> IO a) -> IO a
withJSG name = withJSVal (DSL.jsg (MS.ms name))

withJSG0 :: Text -> (JSVal -> IO a) -> IO a
withJSG0 name = withJSVal (DSL.jsg0 (MS.ms name))

withJSG2 :: (ToJSVal arg1, ToJSVal arg2) => Text -> arg1 -> arg2 -> (JSVal -> IO a) -> IO a
withJSG2 name arg1 arg2 = withJSVal (DSL.jsg2 (MS.ms name) arg1 arg2)

withGetProperty :: JSVal -> Text -> (JSVal -> IO a) -> IO a
withGetProperty obj prop = withJSVal (FFI.getProperty obj (MS.ms prop))

withCallFunction :: (DSL.ToArgs args) => JSVal -> Text -> args -> (JSVal -> IO a) -> IO a
withCallFunction obj method args = withJSVal (FFI.callFunction obj (MS.ms method) args)

callFunction_ :: (DSL.ToArgs args) => JSVal -> Text -> args -> IO ()
callFunction_ obj method args = withCallFunction obj method args (const (pure ()))

withCreate :: (JSVal -> IO a) -> IO a
withCreate = withJSVal (DSL.unObject <$> DSL.create)

withCreateWith :: (ToJSVal val) => [(Text, val)] -> (JSVal -> IO a) -> IO a
withCreateWith kvs = withJSVal (DSL.unObject <$> DSL.createWith (map (first MS.ms) kvs))

withNew :: (DSL.ToObject ctor, DSL.ToArgs args) => ctor -> args -> (JSVal -> IO a) -> IO a
withNew ctor args = withJSVal (DSL.new ctor args)

withNewEvent :: (DSL.ToArgs args) => args -> (JSVal -> IO a) -> IO a
withNewEvent args = withJSVal (unwrapEvent <$> FFI.newEvent args)
  where
    unwrapEvent (FFI.Event e) = e

withToJSVal :: (ToJSVal val) => val -> (JSVal -> IO a) -> IO a
withToJSVal val = withJSVal (toJSVal val)

awaitStrict :: JSVal -> IO JSVal
awaitStrict promise = DSL.await promise >>= evaluate

withAwait :: JSVal -> (JSVal -> IO a) -> IO a
withAwait promise = withJSVal (awaitStrict promise)

jsSetProperty :: (ToJSVal val) => JSVal -> Text -> val -> IO ()
jsSetProperty obj prop = DSL.setField obj (MS.ms prop)

jsNew :: (DSL.ToObject ctor, DSL.ToArgs args) => ctor -> args -> IO JSVal
jsNew = DSL.new
