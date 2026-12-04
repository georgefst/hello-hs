{
  description = "Basic Haskell flake";
  inputs.nix-haskell.url = "git+https://github.com/georgefst/nix-haskell?ref=hls-2&submodules=1";
  inputs.nixpkgs.follows = "nix-haskell/haskell-nix/nixpkgs-unstable";
  inputs.flake-utils.url = "github:numtide/flake-utils";
  outputs =
    { nixpkgs
    , flake-utils
    , nix-haskell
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
          project = nix-haskell.lib.${system}.nix-haskell
            (
              { pkgs, lib, ... }:
              let
                src = ./.;
                compiler.name = "ghc9141";
                crossPlatforms =
                  p:
                  lib.optionals pkgs.stdenv.hostPlatform.isx86_64 (
                    [
                      p.wasi32
                    ]
                    ++ lib.optionals pkgs.stdenv.hostPlatform.isLinux [
                      # p.musl64
                      p.aarch64-multiplatform
                    ]
                  );
              in
              {
                inherit src;
                inherit compiler;
                haskell-nix = {
                  # TODO investigate how to avoid specifying driver-specific options
                  # I think that for the first of these there's some priority bug in the module merging
                  # and that for the second there's just currently no corresponding driver-agnostic option
                  shell.tools.haskell-language-server = "latest";
                  options.crossPlatforms = crossPlatforms;
                };
                shell.crossPlatforms = crossPlatforms;
                shell.withHoogle = false;
              }
            );
        in
        project.haskell-nix.project.flake { }
      );
  nixConfig = {
    extra-substituters = [
      "https://cache.iog.io"
      "https://cache.zw3rk.com"
      "https://nixcache.reflex-frp.org"
    ];
    extra-trusted-public-keys = [
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
      "loony-tools:pr9m4BkM/5/eSTZlkQyRt57Jz7OMBxNSUiMC4FkcNfk="
      "ryantrinkle.com-1:JJiAKaRv9mWgpVAz8dwewnZe0AzzEAzPkagE9SP5NWI="
    ];
  };
}
