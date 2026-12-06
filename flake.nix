{
  description = "repartix";
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
    stacklock2nix.url = "github:cdepillabout/stacklock2nix";
    all-cabal-hashes = {
      url = "github:commercialhaskell/all-cabal-hashes/hackage";
      flake = false;
    };
  };

  outputs =
    inputs@{ flake-parts, self, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [ "x86_64-linux" ];
      perSystem =
        {
          self',
          system,
          lib,
          pkgs,
          ...
        }:
        let
          ghcVersion = "ghc9124";
          baseHaskellPackages = pkgs.haskell.packages.${ghcVersion};

          haskellSrc = lib.fileset.toSource {
            root = ./.;
            fileset = lib.fileset.unions [
              ./stack.yaml
              ./stack.yaml.lock
              ./package.yaml
              ./repartix.cabal
              ./LICENSE
              ./src
              ./test
            ];
          };

          stacklock = pkgs.stacklock2nix {
            stackYaml = "${haskellSrc}/stack.yaml";
            baseHaskellPkgSet = baseHaskellPackages;
            all-cabal-hashes = inputs.all-cabal-hashes;

            additionalHaskellPkgSetOverrides =
              hfinal: hprev: with pkgs.haskell.lib.compose; {
                mkDerivation =
                  args:
                  hprev.mkDerivation (
                    args
                    // {
                      doCheck = false;
                      doHaddock = false;
                    }
                  );

                postgresql-libpq-configure = overrideCabal (drv: {
                  librarySystemDepends = (drv.librarySystemDepends or [ ]) ++ [ pkgs.libpq ];
                  libraryToolDepends = (drv.libraryToolDepends or [ ]) ++ [ pkgs.libpq.pg_config ];
                }) hprev.postgresql-libpq-configure;
              };
          };

          repartixHaskellPackages = stacklock.pkgSet;

          toolsHaskellPackages = baseHaskellPackages.override (old: {
            overrides = lib.composeExtensions (old.overrides or (_: _: { })) (
              hfinal: hprev: {
                mkDerivation = args: hprev.mkDerivation (args // { enableLibraryProfiling = false; });
              }
            );
          });
        in
        {
          _module.args.pkgs = import inputs.nixpkgs {
            inherit system;
            overlays = [ inputs.stacklock2nix.overlay ];
          };

          checks.repartix = repartixHaskellPackages.repartix;

          # Lo mínimo para correr tests y chequeos (lo usa CI). Todo sale del
          # caché de nixpkgs: no compila HLS ni nada pesado.
          devShells.ci = pkgs.mkShell {
            name = "repartix-ci";
            inputsFrom = [
              self'.packages.elm-ui
              self'.packages.migrations
            ];
            nativeBuildInputs = with pkgs; [
              # GHC "pelado", sin paquetes: las dependencias las maneja stack.
              baseHaskellPackages.ghc
              stack
              hpack
              # La misma versión que usa el plugin de HLS (el formato depende
              # de la versión de fourmolu, no del GHC), pero del set por
              # defecto de nixpkgs, que está en el caché.
              pkgs.haskellPackages.fourmolu
              pkg-config

              # Usados en runtime por la app (y los tests).
              cbc
              tesseract
            ];
            # Librerías nativas que linkean las dependencias de Haskell.
            buildInputs = with pkgs; [
              zlib
              libpq
            ];
          };

          # Desarrollo local: lo de `ci` más HLS y herramientas del día a día.
          devShells.default = pkgs.mkShell {
            name = "repartix";
            inputsFrom = [ self'.devShells.ci ];
            nativeBuildInputs = with pkgs; [
              toolsHaskellPackages.haskell-language-server
              ghcid

              kubernetes-helm
              kind
              process-compose
              mailpit
            ];
          };

          packages = {
            default = pkgs.haskell.lib.justStaticExecutables repartixHaskellPackages.repartix;
            repartix = repartixHaskellPackages.repartix;

            elm-ui = pkgs.stdenv.mkDerivation {
              name = "repartix-elm";
              __noChroot = true;
              src =
                with pkgs.lib.fileset;
                toSource {
                  root = ./ui;
                  fileset = unions [
                    ./ui/package.json
                    ./ui/pnpm-workspace.yaml
                    ./ui/pnpm-lock.yaml
                    ./ui/.npmrc

                    ./ui/static
                    ./ui/src
                    ./ui/generated-src
                    ./ui/tests

                    ./ui/elm.json
                    ./ui/elm-land.json
                    ./ui/elm.sideload.json
                  ];
                };
              nativeBuildInputs = with pkgs; [
                pnpm
                nodejs
                git
                cacert
              ];

              # A dónde reporta la telemetría del frontend. Vite sustituye esto
              # en el bundle al compilar, así que es build-time y no runtime: el
              # valor queda fijo en la imagen y cambiarlo es un rebuild. Está
              # declarada en `ui/elm-land.json`, que es lo que hace que llegue al
              # código como `import.meta.env.ELM_LAND_OTLP_ENDPOINT`.
              #
              # Si se saca, el frontend no instrumenta nada (no hay default
              # hardcodeado a propósito, ver `ui/src/js/telemetry.js`).
              OTLP_ENDPOINT = "https://otlp.ludat.io";

              buildPhase = ''
                export HOME=$PWD
                export ELM_HOME=$HOME/.elm-home
                pnpm install --reporter=append-only --frozen-lockfile
                pnpm run build
              '';
              installPhase = ''
                mkdir -p $out/opt/repartix
                mv -v dist/ $out/opt/repartix/public
              '';
            };

            migrations = pkgs.stdenv.mkDerivation {
              name = "repartix-migrations";
              src = ./migrations;
              buildInputs = with pkgs; [ pgroll ];
              postBuild = ''
                mkdir -p $out/opt/repartix/migrations
                mkdir -p $out/bin/

                cp -v ${pkgs.pgroll}/bin/pgroll $out/bin/
                cp -vr . $out/opt/repartix/migrations
              '';
            };

            docker = pkgs.dockerTools.buildImage {
              name = "repartix";
              tag = "latest";
              created = "now";
              copyToRoot = pkgs.buildEnv {
                name = "image-root";
                paths = with pkgs; [
                  self'.packages.default
                  self'.packages.elm-ui
                  self'.packages.migrations
                  dockerTools.binSh
                  iana-etc
                  cacert
                  busybox
                  cbc
                  # tesseract
                  (writeShellScriptBin "entrypoint" ''
                    set -euo pipefail
                    find /opt/repartix -exec touch -d "@${toString inputs.self.lastModified}" {} +;
                    exec "$@";
                  '')

                ];
              };
              config = {
                Cmd = [
                  "repartix"
                  "server"
                ];
                Entrypoint = [ "entrypoint" ];
                WorkingDir = "/opt/repartix";
              };
            };
          };
        };
    };
}
