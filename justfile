hls-test:
  haskell-language-server --debug src/ 2> /tmp/hls-debug.log
  tail /tmp/hls-debug.log -n 20

gen-hie:
  gen-hie --cabal > hie.yaml    

test:
  nix develop .#wasm --command wasm-test
