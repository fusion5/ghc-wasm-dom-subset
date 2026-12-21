module Javascript.Imports.Internal.Array
  ( Array (..),
  )
where

import GHC.Wasm
import Javascript.Imports.Internal.Object (Object (..))
import Miso.DSL (FromJSVal (..), ToJSVal (..))
import Miso.DSL qualified as DSL
import Prelude

newtype Array = Array {arrayToObject :: Object}
  deriving (ToJSVal)

isJSArray :: JSVal -> IO Bool
isJSArray value = do
  arrayConstructor <- DSL.jsg "Array"
  resultVal <- arrayConstructor DSL.# "isArray" $ [value]
  result <- DSL.fromJSValUnchecked resultVal
  DSL.freeJSVal resultVal
  DSL.freeJSVal arrayConstructor
  pure result

instance FromJSVal Array where
  fromJSVal value = do
    isArr <- isJSArray value
    pure $
      if isArr
        then Just $ Array $ Object value
        else Nothing
