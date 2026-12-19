hls-test:
  haskell-language-server --debug 2> /tmp/hls-debug.log  
  tail /tmp/hls-debug.log -n 20

gen-hie:
  gen-hie --cabal > hie.yaml    

