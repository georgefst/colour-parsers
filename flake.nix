{
  description = "Basic Haskell flake";
  inputs.haskell-nix.url = "github:input-output-hk/haskell.nix";
  inputs.nixpkgs.follows = "haskell-nix/nixpkgs-2511";
  inputs.flake-utils.url = "github:numtide/flake-utils";
  inputs.test-lib = { url = "github:georgefst/test-lib"; flake = false; };
  outputs = { self, nixpkgs, flake-utils, haskell-nix, test-lib }:
    flake-utils.lib.eachSystem [ "x86_64-linux" "aarch64-darwin" ] (system:
      let
        pkgs = import nixpkgs {
          inherit system; inherit (haskell-nix) config;
          overlays = [
            haskell-nix.overlay
            (final: prev: {
              myHaskellProject =
                final.haskell-nix.hix.project {
                  src = ./.;
                  compiler-nix-name = "ghc9122";
                  evalSystem = system;
                  shell.tools = {
                    cabal = "latest";
                    hlint = "latest";
                    haskell-language-server = "latest";
                  };
                  cabalProject = final.lib.replaceString "./test-lib"
                    (builtins.toString test-lib)
                    (builtins.readFile ./cabal.project);
                };
            })
          ];
        };
      in
      pkgs.myHaskellProject.flake { });
}
