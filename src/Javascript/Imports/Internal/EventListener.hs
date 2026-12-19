module Javascript.Imports.Internal.EventListener
  ( EventListener,
    eventListenerCallback,
    mkEventListener,
    mkPreventDefaultEventListener,
    freeEventListener,
  )
where

import Data.IORef (IORef, atomicModifyIORef', newIORef)
import GHC.Wasm
import Javascript.Imports.Internal.Event (Event (..))
import Javascript.Imports.Internal.Object (Object (..))
import Prelude

data EventListener = EventListener
  { eventListenerCallback :: JSVal,
    eventListenerRelease :: IO ()
  }

-- Async because of `safe`, allowing handlers to await Promises (e.g. fetch()).
foreign import javascript safe "wrapper"
  mkSafeEventListener :: (JSVal -> IO ()) -> IO JSVal

foreign import javascript unsafe "(event) => { event.preventDefault(); ($1)(event); }"
  jsWrapPreventDefault :: JSVal -> IO JSVal

-- | Creates an asynchronous 'EventListener' whose Haskell handler can await
-- JavaScript Promises. Call 'freeEventListener' after removing the listener to
-- release its JSFFI callback.
mkEventListener :: (Event -> IO ()) -> IO EventListener
mkEventListener handler = do
  rawWrapper <- mkSafeEventListener (handler . Event . Object)
  releaseRef <- newIORef (Just [rawWrapper])
  pure
    EventListener
      { eventListenerCallback = rawWrapper,
        eventListenerRelease = releaseCallbacks releaseRef
      }

-- | Creates an 'EventListener' that synchronously calls @event.preventDefault()@
-- in JavaScript before invoking the asynchronous Haskell handler. Useful for
-- form @submit@ handlers that need both @preventDefault()@ and async @fetch()@.
mkPreventDefaultEventListener :: (Event -> IO ()) -> IO EventListener
mkPreventDefaultEventListener handler = do
  rawWrapper <- mkSafeEventListener (handler . Event . Object)
  wrappedCallback <- jsWrapPreventDefault rawWrapper
  releaseRef <- newIORef (Just [wrappedCallback, rawWrapper])
  pure
    EventListener
      { eventListenerCallback = wrappedCallback,
        eventListenerRelease = releaseCallbacks releaseRef
      }

freeEventListener :: EventListener -> IO ()
freeEventListener = eventListenerRelease

releaseCallbacks :: IORef (Maybe [JSVal]) -> IO ()
releaseCallbacks releaseRef = do
  maybeCallbacks <- atomicModifyIORef' releaseRef (Nothing,)
  mapM_ (mapM_ freeJSVal) maybeCallbacks
