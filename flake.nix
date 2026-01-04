{
  description = "hledger-ukcgt: UK Capital Gains Tax CSV generator";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    systems.url = "github:nix-systems/default";
    git-hooks.url = "github:cachix/git-hooks.nix";
  };

  outputs =
    {
      self,
      nixpkgs,
      systems,
      git-hooks,
      ...
    }:
    let
      forEachSystem = nixpkgs.lib.genAttrs (import systems);
      haskellPackagesFor = system: nixpkgs.legacyPackages.${system}.haskellPackages;
      packageName = "hledger-ukcgt";
    in
    {
      packages = forEachSystem (system: {
        default = (haskellPackagesFor system).callCabal2nix packageName ./. { };
      });

      checks = forEachSystem (system: {
        pre-commit-check = git-hooks.lib.${system}.run {
          src = ./.;
          hooks = {
            cabal-gild.enable = true;
            hlint.enable = true;
            mdformat.enable = true;
            nixfmt-rfc-style.enable = true;
            ormolu.enable = true;
          };
        };
      });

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
          haskellPackages = haskellPackagesFor system;
          checks = self.checks.${system}.pre-commit-check;
        in
        {
          default = pkgs.mkShell {
            inherit (checks) shellHook;

            buildInputs =
              (with haskellPackages; [
                haskell-language-server
                cabal-install
                ghcid
              ])
              ++ checks.enabledPackages;

            inputsFrom = [ self.packages.${system}.default.env ];
          };
        }
      );
    };
}
