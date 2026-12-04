{
  description = "Modern Elisp package development system";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
    treefmt-nix.url = "github:numtide/treefmt-nix";
  };

  outputs = inputs @ {flake-parts, ...}:
    flake-parts.lib.mkFlake {inherit inputs;} {
      systems = ["x86_64-linux" "aarch64-darwin"];

      imports = [inputs.treefmt-nix.flakeModule];

      perSystem = {system, ...}: let
        pkgs = import inputs.nixpkgs {
          inherit system;
        };
        keg = pkgs.writeShellScriptBin "keg" ''
          export EMACS="${pkgs.emacs}/bin/emacs"
          exec ${pkgs.runtimeShell} ${./.}/bin/keg "$@"
        '';
      in {
        packages.default = keg;
        packages.keg = keg;

        devShells.default = pkgs.mkShell {
          packages = [
            pkgs.emacs
            pkgs.gnumake
            keg
          ];
        };

        treefmt = {
          programs.alejandra.enable = true;
        };
      };
    };
}
