module TestUtils
  ( shouldBeJust,
    shouldBeRight,
    shouldBeLeft,
  )
where

import Prelude
import Test.Hspec

shouldBeJust :: (HasCallStack) => Maybe a -> IO a
shouldBeJust (Just extractedValue) = pure extractedValue
shouldBeJust Nothing = do
  expectationFailure "Expected a Just value, but got Nothing"
  error "unreachable"

shouldBeRight :: (HasCallStack, Show a) => Either a b -> IO b
shouldBeRight (Right extractedValue) = pure extractedValue
shouldBeRight (Left value) = do
  expectationFailure $
    unwords ["Expected a Right value, but got Left", show value]
  error "unreachable"

shouldBeLeft :: (HasCallStack, Show b) => Either a b -> IO a
shouldBeLeft (Left extractedValue) = pure extractedValue
shouldBeLeft (Right value) = do
  expectationFailure $
    unwords ["Expected a Left value, but got Right", show value]
  error "unreachable"
