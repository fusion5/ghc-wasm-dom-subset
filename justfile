hls-test:
  haskell-language-server --debug src/ 2> /tmp/hls-debug.log
  tail /tmp/hls-debug.log -n 20

gen-hie:
  gen-hie --cabal > hie.yaml    

test:
  direnv exec . wasm-test ghc-wasm-dom-subset-test && cabal test ghc-wasm-dom-subset-test
