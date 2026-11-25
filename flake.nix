{
  description = "Agentultra's Advent 2026 Development Shell";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
  };

  outputs = { nixpkgs, ... }: {
    devShells = builtins.mapAttrs (system: pkgs: {
      default = pkgs.mkShell {
        packages = with pkgs; [
          idris2
          idris2Packages.idris2Lsp
        ];
      };
    }) nixpkgs.legacyPackages;
  };
}
