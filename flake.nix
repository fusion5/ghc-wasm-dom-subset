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
          ghc = pkgs.haskell.packages.ghc914;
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
            wasm32-wasi-cabal "$COMMAND" --project-file=./cabal.wasm.project "$@"
          '';
          test = pkgsSystem.writeShellScriptBin "wasm-test" ''
            CABAL_TARGET="$1"
            [[ -z "$CABAL_TARGET" ]] && { echo "Usage: $0 <cabal-test-target>"; exit 1; }

            ${cabal}/bin/wasm-cabal build "$CABAL_TARGET" || exit 1
            WASM_FILE=$(wasm32-wasi-cabal list-bin -v0 "$CABAL_TARGET")

            ${pkgsSystem.wasmtime}/bin/wasmtime --dir=. --dir=/tmp::/tmp "$WASM_FILE"
          '';
        };
        ####### NON WASM
        native = rec {
          domSubset = ghc.callCabal2nix "ghc-wasm-dom-subset" (pkgsSystem.lib.cleanSource ./.) {};
          ghc = pkgsSystem.haskell.packages.ghc914;
        };
      in {
        packages = {
          default = native.domSubset;
          wasm = wasm.domSubset;
        };
        checks = {
          check-default = self.packages.${system}.default; # runs test suite by default
          check-wasm = self.packages.${system}.wasm;
        };
        devShells.wasm = wasm.ghc.shellFor {
          packages = ps: [wasm.domSubset];
          nativeBuildInputs = [
            pkgsSystem.cabal-install
            pkgsSystem.wasmtime
            wasm.pkgs.cabal-install
            wasm.pkgs.pkg-config
            wasm.test
            wasm.sdk
            wasm.cabal
          ];
          buildInputs = [wasm.domSubset];
        };
        devShells.default = native.ghc.shellFor {
          packages = ps: [native.domSubset];
          nativeBuildInputs = with native.ghc; [
            pkgsSystem.cabal-install
            pkgsSystem.pkg-config
            haskell-language-server
            implicit-hie
            cabal-fmt
          ];
          buildInputs = [native.domSubset];
        };
      };
    };
}
