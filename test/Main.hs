module Main
  ( main,
    runTests,
  )
where

import Prelude
import Spec (spec)
import System.IO (hFlush, stdout)
import Test.Hspec.Runner (hspecResult, isSuccess)

foreign export javascript "runTests"
  runTests :: IO Bool

runTests :: IO Bool
runTests = do
  summary <- hspecResult spec
  hFlush stdout
  pure $ isSuccess summary

main :: IO ()
main = putStrLn "Skipping DOM tests on native platform (run via wasm-test)."
