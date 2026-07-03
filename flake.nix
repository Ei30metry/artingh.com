{
  description = "Ei30metry's homepage";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-25.11";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs =
    {
      self,
      nixpkgs,
      flake-utils,
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = import nixpkgs { inherit system; };
        hp = pkgs.haskellPackages.callCabal2nix "homepage" ./. { };
        shell = pkgs.mkShell {
          inputsFrom = [ hp ];
          buildInputs = with pkgs; [
            zlib
            cabal-install
          ];
        };
      in
        {
          devShells.default = shell;
        }
    );
}
