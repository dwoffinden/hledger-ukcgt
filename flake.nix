{
  description = "hledger-ukcgt: UK Capital Gains Tax CSV generator";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        haskellPackages = pkgs.haskellPackages;
        packageName = "hledger-ukcgt";
      in {
        packages.default = haskellPackages.callCabal2nix packageName ./. {};
        devShells.default = pkgs.mkShell {
          buildInputs = with haskellPackages; [
            haskell-language-server
            cabal-install
            ghcid
          ];
          inputsFrom = [ self.packages.${system}.default.env ];
        };
      });
}
