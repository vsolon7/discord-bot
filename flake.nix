{
  description = "ves-bot, a discord bot";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs =
    { self, nixpkgs }:
    let
      inherit (nixpkgs) lib;

      # Only what cabal needs, so touching README/appdata/nix doesn't rebuild.
      src = lib.fileset.toSource {
        root = ./.;
        fileset = lib.fileset.unions [
          ./ves-bot.cabal
          ./LICENSE
          ./CHANGELOG.md
          ./app
          ./src
        ];
      };

      # Works for any pkgs, native or cross: the package set's host platform
      # is where the resulting binary runs.
      vesBot =
        pkgs:
        let
          # ves-bot.cabal wants time ^>= 1.14, a GHC boot library, i.e. GHC 9.12.
          # While 9.12 is nixpkgs' default, native dependencies come from
          # cache.nixos.org.
          hp = pkgs.haskell.packages.ghc912.override {
            overrides =
              self: _super:
              let
                hackage =
                  pkg: ver: sha256:
                  self.callHackageDirect { inherit pkg ver sha256; } { };
              in
              {
                # Newer than nixpkgs' Stackage snapshot; required by ves-bot.cabal.
                discord-haskell =
                  hackage "discord-haskell" "1.20.0"
                    "sha256-ozL7RqepVUHZ+YwV+QQk7qNw9beIO2WkaXCxSFxldzk=";
                megaparsec =
                  hackage "megaparsec" "9.8.3"
                    "sha256-2AAqy1pQd9JiXHUegDxdoTVV5uzZiyJXPbtr4CrIy9w=";
                scientific =
                  hackage "scientific" "0.3.9.0"
                    "sha256-u0ynfuTzFwmWCnkneSx81jo1zSkU2Or5gIpC7V5lv1Q=";
              };
          };
        in
        pkgs.haskell.lib.compose.justStaticExecutables (hp.callCabal2nix "ves-bot" src { });

      systems = [
        "x86_64-linux"
        "aarch64-linux"
      ];
    in
    {
      packages = lib.genAttrs systems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        {
          # Native: whatever machine runs `nix build`, including the Pi itself.
          default = vesBot pkgs;
        }
        // lib.optionalAttrs (system != "aarch64-linux") {
          # Cross: built here, runs on the Pi. `nix build .#aarch64-cross`
          aarch64-cross = vesBot pkgs.pkgsCross.aarch64-multiplatform;
          # Same, but a fully static musl binary: no nix needed on the Pi,
          # just scp it over. `nix build .#aarch64-static`
          aarch64-static = vesBot pkgs.pkgsCross.aarch64-multiplatform.pkgsStatic;
        }
      );
    };
}
