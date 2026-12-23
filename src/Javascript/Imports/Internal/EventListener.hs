module Javascript.Imports.Internal.EventListener
  ( JSEventListener,
    jsEventListenerCallback,
    jsMkEventListener,
    jsMkPreventDefaultEventListener,
    jsFreeEventListener,
  )
where

import Data.IORef (IORef, atomicModifyIORef', newIORef)
import GHC.Wasm
import Javascript.Imports.Internal.Event (JSEvent (..))
import Javascript.Imports.Internal.Object (JSObject (..))
import Javascript.Imports.Internal.DSL qualified as DSL
import Prelude

data JSEventListener = JSEventListener
  { jsEventListenerCallback :: JSVal,
    jsEventListenerRelease :: IO ()
  }

foreign import javascript unsafe "(event) => { event.preventDefault(); ($1)(event); }"
  jsWrapPreventDefault :: JSVal -> IO JSVal

-- | Creates an asynchronous 'JSEventListener' whose Haskell handler can await
-- JavaScript Promises. Call 'jsFreeEventListener' after removing the listener to
-- release its JSFFI callback.
jsMkEventListener :: (JSEvent -> IO ()) -> IO JSEventListener
jsMkEventListener handler = do
  rawWrapper <- DSL.jsAsyncCallback1 (handler . JSEvent . JSObject)
  releaseRef <- newIORef (Just [rawWrapper])
  pure
    JSEventListener
      { jsEventListenerCallback = rawWrapper,
        jsEventListenerRelease = releaseCallbacks releaseRef
      }

-- | Creates a 'JSEventListener' that synchronously calls @event.preventDefault()@
-- in JavaScript before invoking the asynchronous Haskell handler. Useful for
-- form @submit@ handlers that need both @preventDefault()@ and async @fetch()@.
jsMkPreventDefaultEventListener :: (JSEvent -> IO ()) -> IO JSEventListener
jsMkPreventDefaultEventListener handler = do
  rawWrapper <- DSL.jsAsyncCallback1 (handler . JSEvent . JSObject)
  wrappedCallback <- jsWrapPreventDefault rawWrapper
  releaseRef <- newIORef (Just [wrappedCallback, rawWrapper])
  pure
    JSEventListener
      { jsEventListenerCallback = wrappedCallback,
        jsEventListenerRelease = releaseCallbacks releaseRef
      }

jsFreeEventListener :: JSEventListener -> IO ()
jsFreeEventListener = jsEventListenerRelease

releaseCallbacks :: IORef (Maybe [JSVal]) -> IO ()
releaseCallbacks releaseRef = do
  maybeCallbacks <- atomicModifyIORef' releaseRef (Nothing,)
  mapM_ (mapM_ freeJSVal) maybeCallbacks
