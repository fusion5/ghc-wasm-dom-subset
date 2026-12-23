test-hls:
  rm -f /tmp/hls-debug.log
  haskell-language-server \
    --debug \
    --log-file /tmp/hls-debug.log \
    --log-stderr False \
    src \
    src-compat \
    src-compat-native \
    src-compat-wasm \
    test
  tail /tmp/hls-debug.log -n 20

# test-hls:
#   haskell-language-server --debug src/ 2> /tmp/hls-debug.log
#   tail /tmp/hls-debug.log -n 20

gen-hie:
  gen-hie --cabal > hie.yaml    

test:
  direnv exec . wasm-test ghc-wasm-dom-subset-test && cabal test ghc-wasm-dom-subset-test
