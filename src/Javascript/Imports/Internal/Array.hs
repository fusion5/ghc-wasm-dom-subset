{- CR: Using a self-export (`module Javascript.Imports.Internal.Array`) here
(and in several other `Internal.*` modules) leaks raw FFI helpers and hides
unused bindings from `-Wunused-top-binds`. Explicit export lists like those in
`Crypto`, `Document`, and `Storage` are cleaner and more consistent. -}
module Javascript.Imports.Internal.Array
  ( module Javascript.Imports.Internal.Array,
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.JSVal (FromJSVal (..), ToJSVal (..))
import Javascript.Imports.Internal.Object (Object (..))
import Prelude

newtype Array = Array {arrayToObject :: Object}
  deriving (ToJSVal)

foreign import javascript unsafe "Array.isArray($1)"
  jsIsArray :: JSVal -> Bool

instance FromJSVal Array where
  fromJSVal value =
    pure $
      if jsIsArray value
        then Just $ Array $ Object value
        else Nothing

instance (ToJSVal a) => ToJSVal [a] where
  toJSVal elements = do
    javascriptValues <- mapM toJSVal elements
    listToJSArray javascriptValues >>= toJSVal

instance (FromJSVal a) => FromJSVal [a] where
  fromJSVal value =
    if jsIsArray value
      then do
        elements <- jsArrayToList (Array (Object value))
        sequence <$> mapM fromJSVal elements
      else pure Nothing

{- CR: `jsToArray` is unused anywhere in the project. -}
foreign import javascript unsafe "Array.from($1)"
  jsToArray :: JSVal -> IO Array

foreign import javascript unsafe "($1).length"
  jsArrayLength :: Array -> IO Int

foreign import javascript unsafe "($1)[$2]"
  jsArrayAt :: Array -> Int -> IO JSVal

foreign import javascript unsafe "[]"
  jsEmptyArray :: IO Array

foreign import javascript unsafe "$1.push($2)"
  jsPush :: Array -> JSVal -> IO ()

jsArrayToList :: Array -> IO [JSVal]
jsArrayToList jsArr = do
  size <- jsArrayLength jsArr
  if size <= 0
    then pure []
    else mapM (jsArrayAt jsArr) [0 .. size - 1]

listToJSArray :: [JSVal] -> IO Array
listToJSArray xs = do
  arr <- jsEmptyArray
  mapM_ (jsPush arr) xs
  pure arr
