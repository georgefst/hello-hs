{
  description = "Basic Haskell flake";
  inputs.haskell-nix.url = "github:ican-group/haskell.nix";
  inputs.nixpkgs.follows = "haskell-nix/nixpkgs-unstable";
  inputs.flake-utils.url = "github:numtide/flake-utils";
  outputs =
    { nixpkgs
    , flake-utils
    , haskell-nix
    , ...
    }:
    flake-utils.lib.eachSystem
      [
        "x86_64-linux"
        # "aarch64-linux"
        # "aarch64-darwin"
      ]
      (
        system:
        let
          overlays = [
            haskell-nix.overlay
            (final: prev: {
              myHaskellProject = final.haskell-nix.hix.project {
                src = ./.;
                compiler-nix-name = "ghc9141";
                evalSystem = "x86_64-linux";
                crossPlatforms =
                  p:
                  final.lib.optionals final.stdenv.hostPlatform.isx86_64 (
                    [
                      # p.wasi32
                    ]
                    ++ final.lib.optionals final.stdenv.hostPlatform.isLinux [
                      # p.musl64
                      # p.aarch64-multiplatform
                    ]
                  );
                shell.tools.cabal = "latest";
                shell.tools.haskell-language-server = "latest";
                shell.withHoogle = false;
              };
            })
          ];
          pkgs = import nixpkgs {
            inherit system overlays;
            inherit (haskell-nix) config;
          };
        in
        pkgs.myHaskellProject.flake { }
      );
  nixConfig = {
    extra-substituters = [
      "https://cache.iog.io"
      "https://cache.zw3rk.com"
    ];
    extra-trusted-public-keys = [
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
      "loony-tools:pr9m4BkM/5/eSTZlkQyRt57Jz7OMBxNSUiMC4FkcNfk="
    ];
  };
}
