{ }:
let
  pkgs = import ./nixpkgs/unstable {};
  inherit (pkgs) lib;
  ghcs = {
    "ghc98" = pkgs;
    "ghc910" = pkgs;
    "ghc912" = pkgs;
  };
  build =
    { nixpkgs
    , ghc ? null
    }:
    let
      baseHaskellPackages = if ghc != null then nixpkgs.haskell.packages.${ghc} else nixpkgs.haskellPackages;
      haskellPackages = baseHaskellPackages.override {
        overrides = self: super: import ../. { haskellPackages = self; };
      };
    in {
      inherit (haskellPackages)
        gargoyle
        gargoyle-postgresql
        gargoyle-postgresql-nix
        gargoyle-postgresql-connect;
    };
in
  lib.mapAttrs (ghc: nixpkgs: lib.recurseIntoAttrs (build { inherit nixpkgs ghc; })) ghcs
