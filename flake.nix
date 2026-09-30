{
  description = "hledger-ukcgt: UK Capital Gains Tax CSV generator";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    nixpkgs-cgtcalc.url = "github:NixOS/nixpkgs/pull/567578/head";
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
