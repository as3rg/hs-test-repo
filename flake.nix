{
  description = "Haskell dev environment for fp-polytech";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; };
      haskell = pkgs.haskell.packages.ghc9103;
    in {
      devShells.${system}.default = pkgs.mkShell {
        packages = [
          pkgs.stack
          haskell.ghc
          haskell.haskell-language-server
          pkgs.cabal-install
        ];
      };
    };
}
