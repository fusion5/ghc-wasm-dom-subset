module Javascript.Imports.Internal.DSL
  ( jsWithJSVal,
    jsWithGlobal,
    jsWithCallGlobal,
    jsWithGetProperty,
    jsWithCallFunction,
    jsCallFunction_,
    jsWithCreate,
    jsWithCreateWith,
    jsWithNew,
    jsWithNewEvent,
    jsWithToJSVal,
    jsAwaitStrict,
    jsWithAwait,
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

jsWithJSVal :: IO JSVal -> (JSVal -> IO a) -> IO a
jsWithJSVal acquire = bracket acquire DSL.freeJSVal

jsWithGlobal :: Text -> (JSVal -> IO a) -> IO a
jsWithGlobal name = jsWithJSVal (DSL.jsg (MS.ms name))

jsWithCallGlobal :: (DSL.ToArgs args) => Text -> args -> (JSVal -> IO a) -> IO a
jsWithCallGlobal name args = jsWithJSVal (DSL.jsgf (MS.ms name) args)

jsWithGetProperty :: JSVal -> Text -> (JSVal -> IO a) -> IO a
jsWithGetProperty obj prop = jsWithJSVal (FFI.getProperty obj (MS.ms prop))

jsWithCallFunction :: (DSL.ToArgs args) => JSVal -> Text -> args -> (JSVal -> IO a) -> IO a
jsWithCallFunction obj method args = jsWithJSVal (FFI.callFunction obj (MS.ms method) args)

jsCallFunction_ :: (DSL.ToArgs args) => JSVal -> Text -> args -> IO ()
jsCallFunction_ obj method args = jsWithCallFunction obj method args (const (pure ()))

jsWithCreate :: (JSVal -> IO a) -> IO a
jsWithCreate = jsWithJSVal (DSL.unObject <$> DSL.create)

jsWithCreateWith :: (ToJSVal val) => [(Text, val)] -> (JSVal -> IO a) -> IO a
jsWithCreateWith kvs = jsWithJSVal (DSL.unObject <$> DSL.createWith (map (first MS.ms) kvs))

jsWithNew :: (DSL.ToObject ctor, DSL.ToArgs args) => ctor -> args -> (JSVal -> IO a) -> IO a
jsWithNew ctor args = jsWithJSVal (DSL.new ctor args)

jsWithNewEvent :: (DSL.ToArgs args) => args -> (JSVal -> IO a) -> IO a
jsWithNewEvent args = jsWithJSVal (unwrapEvent <$> FFI.newEvent args)
  where
    unwrapEvent (FFI.Event e) = e

jsWithToJSVal :: (ToJSVal val) => val -> (JSVal -> IO a) -> IO a
jsWithToJSVal val = jsWithJSVal (toJSVal val)

jsAwaitStrict :: JSVal -> IO JSVal
jsAwaitStrict promise = DSL.await promise >>= evaluate

jsWithAwait :: JSVal -> (JSVal -> IO a) -> IO a
jsWithAwait promise = jsWithJSVal (jsAwaitStrict promise)

jsSetProperty :: (ToJSVal val) => JSVal -> Text -> val -> IO ()
jsSetProperty obj prop = DSL.setField obj (MS.ms prop)

jsNew :: (DSL.ToObject ctor, DSL.ToArgs args) => ctor -> args -> IO JSVal
jsNew = DSL.new
