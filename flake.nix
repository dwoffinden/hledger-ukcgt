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
          pkgs = nixpkgs.legacyPackages.${system};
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
          pkgs = nixpkgs.legacyPackages.${system};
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

          # Verify the portable non-FIFO code path (-f-fifo, used on Windows)
          # builds without `unix` and passes the full Cabal test suite.
          build-nofifo = pkgs.haskellPackages.callCabal2nixWithOptions packageName ./. "-f-fifo" { };
        }
        // import ./nix/integration-checks.nix {
          inherit pkgs;
          hledger-ukcgt = self.packages.${system}.default;
          eriData = eriDataFor pkgs;
        }
      );

      formatter = forEachSystem (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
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
          pkgs = nixpkgs.legacyPackages.${system};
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
