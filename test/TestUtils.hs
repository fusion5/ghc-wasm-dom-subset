module TestUtils
  ( shouldBeJust,
    shouldBeRight,
    shouldBeLeft,
    shouldBeLeft',
  )
where

import Prelude
import Test.Hspec

shouldBeJust :: (HasCallStack) => Maybe a -> IO a
shouldBeJust (Just extractedValue) = pure extractedValue
shouldBeJust Nothing = do
  expectationFailure "Expected a Just value, but got Nothing"
  error "unreachable"

{- CR: `shouldBeRight`, `shouldBeLeft'`, and `shouldBeLeft` are unused anywhere
in the test suite. -}
shouldBeRight :: (HasCallStack, Show a) => Either a b -> IO b
shouldBeRight (Right extractedValue) = pure extractedValue
shouldBeRight (Left value) = do
  expectationFailure $
    unwords ["Expected a Right value, but got Left", show value]
  error "unreachable"

-- Same as shouldBeLeft but without a Show instance
shouldBeLeft' :: (HasCallStack) => Either a b -> IO a
shouldBeLeft' (Left extractedValue) = pure extractedValue
shouldBeLeft' (Right _value) = do
  expectationFailure $
    unwords ["Expected a Left value, but got Right"]
  error "unreachable"

shouldBeLeft :: (HasCallStack, Show b) => Either a b -> IO a
shouldBeLeft (Left extractedValue) = pure extractedValue
shouldBeLeft (Right value) = do
  expectationFailure $
    unwords ["Expected a Left value, but got Right", show value]
  error "unreachable"
