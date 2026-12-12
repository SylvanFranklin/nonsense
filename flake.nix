{
  description = "A based development environment for typst";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs =
    { nixpkgs, flake-utils, ... }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
      in
      {
        # Develops against the local lib.typ, so only the compiler is needed.
        devShells.default = pkgs.mkShell {
          buildInputs = [ pkgs.typst ];
        };
      }
    );
}
