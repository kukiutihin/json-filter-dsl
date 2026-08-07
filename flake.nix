{
  description = "rule-dsl";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        hsPkgs = pkgs.haskellPackages;
      in {
        packages.default = hsPkgs.callCabal2nix "rule-dsl" ./. { };

        devShells.default = pkgs.mkShell {
          inputsFrom = [ self.packages.${system}.default.env ];
          packages = [
            hsPkgs.cabal-install
            hsPkgs.haskell-language-server
            hsPkgs.ghcid
            pkgs.hlint
          ];
        };
      });
}
