module Javascript.Imports.Internal.Array
  ( module Javascript.Imports.Internal.Array,
  )
where

import GHC.Wasm
import Prelude

newtype Array = Array {unwrapArray :: JSVal}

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
