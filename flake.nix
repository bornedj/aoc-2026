{
  description = "Solving advent of code for 2026";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  };

  outputs = { self, nixpkgs }: let
    system = "x86_64-linux";
    pkgs = import nixpkgs { inherit system; };
    hp = pkgs.haskellPackages;
    aoc2026 = hp.callCabal2nix "aoc2026" ./. {};
  in {

    packages.${system}.default = aoc2026;
    devShells.${system}.default = hp.shellFor {
        packages = _: [ aoc2026 ];
        nativeBuildInputs = [
            pkgs.cabal-install
            hp.haskell-language-server
            pkgs.ghcid
        ];
    };
  };
}
