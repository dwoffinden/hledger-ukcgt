{
  description = "hledger-ukcgt: UK Capital Gains Tax CSV generator";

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
              entry = "${flint.packages.${system}.default}/bin/flint --fail-if-multiple-versions";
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
              # patch 2026/2027 tax rates onto our old version
              (pkgs.cgtcalc.overrideAttrs (oldAttrs: {
                patches = (oldAttrs.patches or [ ]) ++ [
                  (pkgs.fetchpatch {
                    url = "https://github.com/mattjgalloway/cgtcalc/commit/4dd2cc3c3a91cab40a4a41596d5dd93a3968aabb.patch";
                    hash = "sha256-G+kmwDcDw87xIeFYPbttRSoh3PvSz0mIMALHJBr1QJw=";
                  })
                ];
              }))
              pkgs.cgt-calc
            ];

            inputsFrom = [ self.packages.${system}.default.env ];
          };
        }
      );
    };
}
