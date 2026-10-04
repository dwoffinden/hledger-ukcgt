{
  description = "hledger-ukcgt: UK Capital Gains Tax CSV generator";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    # PR 567578";
    nixpkgs-cgtcalc.url = "github:NixOS/nixpkgs/nixos-unstable-small";
    git-hooks.url = "github:cachix/git-hooks.nix";
    git-hooks.inputs.nixpkgs.follows = "nixpkgs";
    flint.url = "github:notashelf/flint";
    flint.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs =
    {
      self,
      nixpkgs,
      nixpkgs-cgtcalc,
      git-hooks,
      flint,
      ...
    }:
    let
      forEachSystem = nixpkgs.lib.genAttrs nixpkgs.lib.systems.flakeExposed;
      pkgsFor = system: nixpkgs.legacyPackages.${system};
      packageName = "hledger-ukcgt";
    in
    {
      packages = forEachSystem (system: {
        default = (pkgsFor system).haskellPackages.callCabal2nix packageName ./. { };
      });

      checks = forEachSystem (system: {
        pre-commit-check = git-hooks.lib.${system}.run {
          src = ./.;
          hooks = {
            cabal-gild.enable = true;
            hlint.enable = true;
            mdformat.enable = true;
            nixfmt.enable = true;
            ormolu.enable = true;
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

        # End-to-end integration test: HMRC CG51590 Example 1
        # Pipes hledger-ukcgt output through cgtcalc and cgt-calc,
        # verifying both produce the HMRC-expected CGT gains.
        integration-hmrc-cg51590 =
          let
            pkgs = pkgsFor system;
          in
          pkgs.runCommand "integration-hmrc-cg51590"
            {
              nativeBuildInputs = [
                self.packages.${system}.default
                nixpkgs-cgtcalc.legacyPackages.${system}.cgtcalc
                pkgs.cgt-calc
              ];
              LOCALE_ARCHIVE = "${pkgs.glibcLocales}/lib/locale/locale-archive";
              LANG = "en_US.UTF-8";
            }
            ''
              bash ${./test/integration/test-hmrc-cg51590.sh} \
                ${./test/fixtures/hmrc-cg51590-example1.journal} \
                hledger-ukcgt
              touch $out
            '';
      });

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
            inherit (checks) shellHook;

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
              nixpkgs-cgtcalc.legacyPackages.${system}.cgtcalc
              pkgs.cgt-calc
            ];

            inputsFrom = [ self.packages.${system}.default.env ];
          };
        }
      );
    };
}
