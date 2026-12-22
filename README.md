Description
===

`ghc-wasm-dom-subset` helps to implement an "islands of interactivity" behaviour in `ghc-wasm` 
in browsers using Javascript, 
meaning that interactivity is added to HMTL contents rendered by the server.

The library is based on [miso](https://hackage.haskell.org/package/miso), from which it uses
the basic Javascript DSL and FFI combinators. 

The library wraps the miso combinators into refinement types representing a subset of the DOM 
from Javascript. While it doesn't cover the full Javascript 
[IDL](https://developer.mozilla.org/en-US/docs/Glossary/IDL) like 
[jsaddle-dom](https://hackage.haskell.org/package/miso) in order to keep compilation time fast, 
in my opinion it sits in a reasonable sweet spot between type safety and fast compilation and 
runtime speed.

To get started, check the tests in `test/Spec.hs` which shows typical usage of the library.
