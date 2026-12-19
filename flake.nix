{
  description = "Haskell library for Javascript and DOM interaction";
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";
    flake-parts.url = "github:hercules-ci/flake-parts";
    flake-parts.inputs.nixpkgs-lib.follows = "nixpkgs";

    nix-wasm.url = "github:ners/nix-wasm";
    nix-wasm.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs = inputs @ {
    self,
    nixpkgs,
    flake-parts,
    ...
  }:
    flake-parts.lib.mkFlake {inherit inputs;} {
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      perSystem = {system, ...}: let
        pkgsSystem = import nixpkgs {
          inherit system;
        };
        ####### WASM STUFF
        wasm = rec {
          sdk = inputs.nix-wasm.inputs.ghc-wasm-meta.packages.${system}.wasi-sdk;
          pkgs = inputs.nix-wasm.legacyPackages.${system};
          ram-src = pkgsSystem.fetchFromGitHub {
            owner = "nyuutsu";
            repo = "ram";
            rev = "cdea578e3566b0eaba7da269488bffd69b5046a2";
            hash = "sha256-tjDdipoXgigjZbbJMoc+p6o0rjS9wdaBqlWqUDdPDKI=";
          };
          ghc = pkgs.haskell.packages.ghc914.extend (hfinal: _hprev: {
            ram = hfinal.callCabal2nix "ram" ram-src {};
          });
          domSubset = ghc.callCabal2nix "ghc-wasm-dom-subset" (pkgsSystem.lib.cleanSource ./.) {};
          cabal = pkgs.writeShellScriptBin "wasm-cabal" ''
            if [ $# -eq 0 ]; then
                echo "Error: No cabal command provided."
                echo "Usage: wasm-cabal <command> [args...]"
                echo "Example: wasm-cabal build my-app-frontend"
                exit 1
            fi
            COMMAND="$1"
            shift
            if [ -f ./cabal.wasm.project ]; then
                wasm32-wasi-cabal "$COMMAND" --project-file=./cabal.wasm.project "$@"
            else
                wasm32-wasi-cabal "$COMMAND" "$@"
            fi
          '';
          postLink = pkgsSystem.writeShellScriptBin "wasm-post-link" ''
            LIBDIR="$(wasm32-wasi-ghc --print-libdir)"
            exec ${pkgsSystem.nodejs}/bin/node "$LIBDIR/post-link.mjs" "$@"
          '';
          test = pkgsSystem.writeShellScriptBin "wasm-test" ''
            set -euo pipefail
            CABAL_TARGET="''${1:-test:ghc-wasm-dom-subset-test}"

            ${cabal}/bin/wasm-cabal build --enable-tests "$CABAL_TARGET"
            if [ -f ./cabal.wasm.project ]; then
                WASM_FILE=$(wasm32-wasi-cabal list-bin --enable-tests --project-file=./cabal.wasm.project -v0 "$CABAL_TARGET")
            else
                WASM_FILE=$(wasm32-wasi-cabal list-bin --enable-tests -v0 "$CABAL_TARGET")
            fi

            JSFFI_FILE="$(dirname "$WASM_FILE")/ghc_wasm_jsffi.js"
            ${postLink}/bin/wasm-post-link --input "$WASM_FILE" --output "$JSFFI_FILE"

            PLAYWRIGHT_BROWSERS_PATH="${pkgsSystem.playwright-driver.browsers}" \
            PLAYWRIGHT_CORE_PATH="${pkgsSystem.playwright-test}/lib/node_modules/playwright-core/index.js" \
            ${pkgsSystem.nodejs}/bin/node ./test/harness/run.mjs "$WASM_FILE" "$JSFFI_FILE"
          '';
        };
        ####### NON WASM
        native = rec {
          domSubset = ghc.callCabal2nix "ghc-wasm-dom-subset" (pkgsSystem.lib.cleanSource ./.) {};
          ghc = pkgsSystem.haskell.packages.ghc914;
        };
        wasmGhcWithPackages =
          builtins.head (wasm.ghc.shellFor {
            packages = _: [
              (pkgsSystem.haskell.lib.overrideCabal wasm.domSubset (_: {doCheck = true;}))
            ];
          }).nativeBuildInputs;
      in {
        packages = {
          default = native.domSubset;
          wasm = wasm.domSubset;
        };
        checks = {
          check-default = self.packages.${system}.default; # runs test suite by default
          check-wasm = self.packages.${system}.wasm;
        };
        # not needed anymore since the default now allows us to run wasm stuff.
        # devShells.wasm = wasm.ghc.shellFor {
        #   packages = ps: [wasm.domSubset];
        #   nativeBuildInputs = [
        #     pkgsSystem.cabal-install
        #     pkgsSystem.nodejs
        #     pkgsSystem.wasmtime
        #     wasm.pkgs.cabal-install
        #     wasm.pkgs.pkg-config
        #     wasm.postLink
        #     wasm.test
        #     wasm.sdk
        #     wasm.cabal
        #   ];
        #   buildInputs = [wasm.domSubset];
        # };
        devShells.default = native.ghc.shellFor {
          packages = ps: [native.domSubset];
          nativeBuildInputs = with native.ghc; [
            pkgsSystem.cabal-install
            pkgsSystem.pkg-config
            pkgsSystem.nodejs
            pkgsSystem.wasmtime
            haskell-language-server
            implicit-hie
            cabal-fmt
            wasmGhcWithPackages
            wasm.pkgs.cabal-install
            wasm.cabal
            wasm.postLink
            wasm.test
          ];
          buildInputs = [native.domSubset];
        };
      };
    };
}
