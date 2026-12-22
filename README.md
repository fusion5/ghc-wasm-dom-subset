Description
===

`ghc-wasm-dom-subset` helps to implement "islands of interactivity" behaviour in `ghc-wasm` 
in browsers using JavaScript, meaning that interactivity is added to HTML rendered by the server.

The library is based on [miso](https://hackage.haskell.org/package/miso), from which it uses
the basic JavaScript DSL and FFI combinators. 

The library wraps the miso combinators in refinement types representing a subset of the DOM 
from JavaScript. While it doesn't cover the full JavaScript 
[IDL](https://developer.mozilla.org/en-US/docs/Glossary/IDL) like 
[jsaddle-dom](https://hackage.haskell.org/package/jsaddle-dom) in order to keep compilation time low, 
in my opinion, it reasonably balances type safety, compilation speed and runtime speed.

To get started, check the tests in `test/Spec.hs`, which show typical usage of the library.

Additionally, the library exposes a GHC plugin, `GHC.Wasm.FFI.Plugin`, copied from another codebase
that allows native builds of code having `foreign import javascript` declarations.

LLM disclaimer: basic code started manually, reviewed and added features with Google `antigravity`
