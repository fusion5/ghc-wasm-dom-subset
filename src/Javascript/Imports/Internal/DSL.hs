module Javascript.Imports.Internal.DSL
  ( JSToArgs (..),
    JSToObject (..),
    jsWithJSVal,
    jsGlobal,
    jsWithGlobal,
    jsCallGlobal,
    jsWithCallGlobal,
    jsGetProperty,
    jsWithGetProperty,
    jsCallFunction,
    jsWithCallFunction,
    jsCallFunction_,
    jsCreateObject,
    jsWithCreate,
    jsWithCreateWith,
    jsWithNew,
    jsWithNewEvent,
    jsWithToJSVal,
    jsAwaitStrict,
    jsWithAwait,
    jsSetProperty,
    jsNew,
    jsAsyncCallback1,
  )
where

import Control.Exception (bracket, evaluate)
import Data.Text (Text)
import GHC.Wasm
import Javascript.Imports.Internal.Primitives
  ( JSMarshal (..),
    jsNewArray,
    jsPushArray,
    jsWithTextJSString,
  )
import Prelude

-- | Acquires a 'JSVal', runs the action, and frees the handle afterwards.
--
-- The action must not return anything that still references the handle
-- lazily. All 'JSMarshal' instances guarantee this by reading the JS value
-- strictly in 'IO'.
jsWithJSVal :: IO JSVal -> (JSVal -> IO a) -> IO a
jsWithJSVal acquire = bracket acquire freeJSVal

pushMarshaled :: (JSMarshal a) => JSVal -> a -> IO ()
pushMarshaled arr x = jsWithJSVal (jsToJSVal x) (jsPushArray arr)

class JSToArgs args where
  jsWithArgsArray :: args -> (JSVal -> IO r) -> IO r

instance JSToArgs () where
  jsWithArgsArray () = jsWithJSVal jsNewArray

instance (JSMarshal a) => JSToArgs [a] where
  jsWithArgsArray xs = jsWithJSVal (jsToJSVal xs)

instance (JSMarshal a, JSMarshal b) => JSToArgs (a, b) where
  jsWithArgsArray (a, b) action =
    jsWithJSVal jsNewArray $ \arr -> do
      pushMarshaled arr a
      pushMarshaled arr b
      action arr

instance (JSMarshal a, JSMarshal b, JSMarshal c) => JSToArgs (a, b, c) where
  jsWithArgsArray (a, b, c) action =
    jsWithJSVal jsNewArray $ \arr -> do
      pushMarshaled arr a
      pushMarshaled arr b
      pushMarshaled arr c
      action arr

instance (JSMarshal a, JSMarshal b, JSMarshal c, JSMarshal d) => JSToArgs (a, b, c, d) where
  jsWithArgsArray (a, b, c, d) action =
    jsWithJSVal jsNewArray $ \arr -> do
      pushMarshaled arr a
      pushMarshaled arr b
      pushMarshaled arr c
      pushMarshaled arr d
      action arr

instance (JSMarshal a, JSMarshal b, JSMarshal c, JSMarshal d, JSMarshal e) => JSToArgs (a, b, c, d, e) where
  jsWithArgsArray (a, b, c, d, e) action =
    jsWithJSVal jsNewArray $ \arr -> do
      pushMarshaled arr a
      pushMarshaled arr b
      pushMarshaled arr c
      pushMarshaled arr d
      pushMarshaled arr e
      action arr

instance (JSMarshal a, JSMarshal b, JSMarshal c, JSMarshal d, JSMarshal e, JSMarshal f) => JSToArgs (a, b, c, d, e, f) where
  jsWithArgsArray (a, b, c, d, e, f) action =
    jsWithJSVal jsNewArray $ \arr -> do
      pushMarshaled arr a
      pushMarshaled arr b
      pushMarshaled arr c
      pushMarshaled arr d
      pushMarshaled arr e
      pushMarshaled arr f
      action arr

class JSToObject ctor where
  jsWithObjectVal :: ctor -> (JSVal -> IO r) -> IO r

instance JSToObject JSVal where
  jsWithObjectVal value action = action value

instance JSToObject Text where
  jsWithObjectVal = jsWithGlobal

instance JSToObject JSString where
  jsWithObjectVal name = jsWithJSVal (jsGlobalFFI name)

foreign import javascript unsafe "globalThis[$1]"
  jsGlobalFFI :: JSString -> IO JSVal

foreign import javascript unsafe "globalThis[$1](...$2)"
  jsCallGlobalFFI :: JSString -> JSVal -> IO JSVal

foreign import javascript unsafe "$1[$2]"
  jsGetPropertyFFI :: JSVal -> JSString -> IO JSVal

foreign import javascript unsafe "$1[$2] = $3"
  jsSetPropertyFFI :: JSVal -> JSString -> JSVal -> IO ()

foreign import javascript unsafe "$1[$2](...$3)"
  jsInvokeMethodFFI :: JSVal -> JSString -> JSVal -> IO JSVal

foreign import javascript unsafe "({})"
  jsCreateObject :: IO JSVal

foreign import javascript unsafe "new $1(...$2)"
  jsNewFFI :: JSVal -> JSVal -> IO JSVal

foreign import javascript unsafe "new Event(...$1)"
  jsNewEventFFI :: JSVal -> IO JSVal

foreign import javascript safe "return await $1;"
  jsAwaitFFI :: JSVal -> IO JSVal

foreign import javascript "wrapper"
  jsAsyncCallback1 :: (JSVal -> IO ()) -> IO JSVal

jsGlobal :: Text -> IO JSVal
jsGlobal name = jsWithTextJSString name jsGlobalFFI

jsWithGlobal :: Text -> (JSVal -> IO a) -> IO a
jsWithGlobal name = jsWithJSVal (jsGlobal name)

jsCallGlobal :: (JSToArgs args) => Text -> args -> IO JSVal
jsCallGlobal name args =
  jsWithTextJSString name $ \jsName ->
    jsWithArgsArray args $ \jsArgs ->
      jsCallGlobalFFI jsName jsArgs

jsWithCallGlobal :: (JSToArgs args) => Text -> args -> (JSVal -> IO a) -> IO a
jsWithCallGlobal name args = jsWithJSVal (jsCallGlobal name args)

jsGetProperty :: JSVal -> Text -> IO JSVal
jsGetProperty obj prop = jsWithTextJSString prop (jsGetPropertyFFI obj)

jsWithGetProperty :: JSVal -> Text -> (JSVal -> IO a) -> IO a
jsWithGetProperty obj prop = jsWithJSVal (jsGetProperty obj prop)

-- jsWithGetProperty obj prop act = act $ jsGetProperty obj prop

jsCallFunction :: (JSToArgs args) => JSVal -> Text -> args -> IO JSVal
jsCallFunction obj method args =
  jsWithTextJSString method $ \jsMethod ->
    jsWithArgsArray args $ \jsArgs ->
      jsInvokeMethodFFI obj jsMethod jsArgs

jsWithCallFunction :: (JSToArgs args) => JSVal -> Text -> args -> (JSVal -> IO a) -> IO a
jsWithCallFunction obj method args = jsWithJSVal (jsCallFunction obj method args)

jsCallFunction_ :: (JSToArgs args) => JSVal -> Text -> args -> IO ()
jsCallFunction_ obj method args = jsWithCallFunction obj method args (const (pure ()))

jsWithCreate :: (JSVal -> IO a) -> IO a
jsWithCreate = jsWithJSVal jsCreateObject

jsWithCreateWith :: (JSMarshal val) => [(Text, val)] -> (JSVal -> IO a) -> IO a
jsWithCreateWith kvs action =
  jsWithCreate $ \obj -> do
    mapM_ (uncurry (jsSetProperty obj)) kvs
    action obj

jsNew :: (JSToObject ctor, JSToArgs args) => ctor -> args -> IO JSVal
jsNew ctor args =
  jsWithObjectVal ctor $ \jsCtor ->
    jsWithArgsArray args $ \jsArgs ->
      jsNewFFI jsCtor jsArgs

jsWithNew :: (JSToObject ctor, JSToArgs args) => ctor -> args -> (JSVal -> IO a) -> IO a
jsWithNew ctor args = jsWithJSVal (jsNew ctor args)

jsWithNewEvent :: (JSToArgs args) => args -> (JSVal -> IO a) -> IO a
jsWithNewEvent args = jsWithJSVal (jsWithArgsArray args jsNewEventFFI)

jsWithToJSVal :: (JSMarshal val) => val -> (JSVal -> IO a) -> IO a
jsWithToJSVal val = jsWithJSVal (jsToJSVal val)

jsAwaitStrict :: JSVal -> IO JSVal
jsAwaitStrict promise = jsAwaitFFI promise >>= evaluate

jsWithAwait :: JSVal -> (JSVal -> IO a) -> IO a
jsWithAwait promise = jsWithJSVal (jsAwaitStrict promise)

jsSetProperty :: (JSMarshal val) => JSVal -> Text -> val -> IO ()
jsSetProperty obj prop val =
  jsWithTextJSString prop $ \jsProp ->
    jsWithToJSVal val $ \jsVal ->
      jsSetPropertyFFI obj jsProp jsVal
