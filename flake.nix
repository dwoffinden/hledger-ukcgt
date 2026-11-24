{
  description = "hledger-ukcgt: Calculate UK Capital Gains Tax from hledger journals";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    git-hooks.url = "github:cachix/git-hooks.nix";
    git-hooks.inputs.nixpkgs.follows = "nixpkgs";
    flint.url = "github:notashelf/flint";
    flint.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs =
    {
      self,
      nixpkgs,
      git-hooks,
      flint,
      ...
    }:
    let
      forEachSystem = nixpkgs.lib.genAttrs nixpkgs.lib.systems.flakeExposed;
      pkgsFor =
        system:
        let
          unpatchedPkgs = nixpkgs.legacyPackages.${system};
          patchedNixpkgs = unpatchedPkgs.applyPatches {
            name = "nixpkgs-patched";
            src = nixpkgs;
            patches = [
              # Patch in cgt-calc v3:
              # - https://github.com/NixOS/nixpkgs/pull/582379 merged support,
              #   but at that mainline commit cgtcalc requires a manual swift rebuild
              # - https://github.com/NixOS/nixpkgs/commit/03b955f14b999ea8f390e79bb663059b4c52f119
              #   subsequently broke cgt-calc on unstable
              # - https://github.com/NixOS/nixpkgs/pull/583583 fixes it (in staging)
              (unpatchedPkgs.fetchpatch {
                name = "cgt-calc-3.0.0.patch";
                url = "https://github.com/NixOS/nixpkgs/pull/582379.patch";
                hash = "sha256-jbN6dxW96JJZt0d3aJAPeoM8IannwGJplFX1WS0/DHs=";
              })
              # Patch in cgt-calc v4 (https://github.com/NixOS/nixpkgs/pull/589433)
              (unpatchedPkgs.fetchpatch {
                name = "cgt-calc-4.0.0.patch";
                url = "https://github.com/NixOS/nixpkgs/pull/589433.patch";
                hash = "sha256-Kf+OeM6Rf5O9XkdYl5OcvrZ0qL+X+yRHs/UDXogR2Ac=";
              })
            ];
          };
        in
        import patchedNixpkgs { inherit system; };
      packageName = "hledger-ukcgt";
      eriDataFor =
        pkgs:
        pkgs.runCommand "cgt-calc-eri-data" { } ''
          mkdir -p $out
          cp ${pkgs.cgt-calc}/lib/python*/site-packages/cgt_calc/resources/eri/*.csv $out/
        '';
    in
    {
      packages = forEachSystem (
        system:
        let
          pkgs = pkgsFor system;
          eriData = eriDataFor pkgs;
        in
        {
          default = (pkgs.haskellPackages.callCabal2nix packageName ./. { }).overrideAttrs {
            DEFAULT_ERI_DIR = "${eriData}";
          };
        }
      );

      checks = forEachSystem (
        system:
        let
          pkgs = pkgsFor system;
        in
        {
          pre-commit-check = git-hooks.lib.${system}.run {
            src = ./.;
            hooks = {
              cabal-gild.enable = true;
              hlint.enable = true;
              mdformat.enable = true;
              mypy = {
                enable = true;
                settings = {
                  binPath = "${pkgs.mypy}/bin/mypy --strict --show-traceback --no-incremental --no-sqlite-cache";
                };
              };
              nixfmt.enable = true;
              ormolu.enable = true;
              ruff.enable = true;
              ruff-format.enable = true;
              flint = {
                enable = true;
                name = "flint";
                entry = "${flint.packages.${system}.default}/bin/flint";
                files = "flake\\.(nix|lock)$";
                pass_filenames = false;
              };
              yamlfmt = {
                enable = true;
                settings.lint-only = false;
              };
            };
          };

          # End-to-end integration tests: HMRC worked examples
          # Verifies native hledger-ukcgt (-o text) alongside cgtcalc and cgt-calc,
          # checking that all three produce the HMRC-expected CGT gains.
          integration-hmrc =
            pkgs.runCommand "integration-hmrc"
              {
                nativeBuildInputs = [
                  self.packages.${system}.default
                  pkgs.cgtcalc
                  pkgs.cgt-calc
                ];
                LOCALE_ARCHIVE = "${pkgs.glibcLocales}/lib/locale/locale-archive";
                LANG = "en_US.UTF-8";
              }
              ''
                export CGT_CALC_ERI_DIR="${eriDataFor pkgs}"
                bash ${./test/integration}/run-all.sh \
                  ${./test/fixtures} \
                  hledger-ukcgt
                touch $out
              '';

          # End-to-end integration test: Morgan Stanley (MSSB) CSVs + rules
          # Converts CSV exports via hledger print, checks balance assertions,
          # and verifies native hledger-ukcgt (-o text), cgtcalc, and cgt-calc.
          integration-mssb =
            pkgs.runCommand "integration-mssb"
              {
                nativeBuildInputs = [
                  self.packages.${system}.default
                  pkgs.hledger
                  pkgs.python3
                  pkgs.cgtcalc
                  pkgs.cgt-calc
                ];
                LOCALE_ARCHIVE = "${pkgs.glibcLocales}/lib/locale/locale-archive";
                LANG = "en_US.UTF-8";
              }
              ''
                bash ${./test/integration}/run-mssb.sh \
                  ${./examples/mssb} \
                  hledger-ukcgt
                touch $out
              '';
        }
      );

      formatter = forEachSystem (
        system:
        let
          pkgs = pkgsFor system;
          config = self.checks.${system}.pre-commit-check.config;
          script = ''
            ${pkgs.lib.getExe config.package} run --all-files --config ${config.configFile}
          '';
        in
        pkgs.writeShellScriptBin "pre-commit-run" script
      );

      devShells = forEachSystem (
        system:
        let
          pkgs = pkgsFor system;
          checks = self.checks.${system}.pre-commit-check;
        in
        {
          default = pkgs.mkShell {
            shellHook = ''
              ${checks.shellHook}
              export CGT_CALC_ERI_DIR="${eriDataFor pkgs}"
            '';

            buildInputs =
              (builtins.attrValues {
                inherit (pkgs.haskellPackages)
                  haskell-language-server
                  cabal-install
                  ghcid
                  ;
              })
              ++ [ flint.packages.${system}.default ]
              ++ checks.enabledPackages;

            packages = [
              pkgs.hledger
              pkgs.python3
              pkgs.cgtcalc
              pkgs.cgt-calc
            ];

            inputsFrom = [ self.packages.${system}.default.env ];
          };
        }
      );
    };
}
