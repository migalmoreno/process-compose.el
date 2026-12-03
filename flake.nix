{
  description = "process-compose.el - Emacs interface to process-compose";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
    systems.url = "github:nix-systems/default";
  };

  outputs =
    inputs@{ self, flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = import inputs.systems;

      perSystem =
        { pkgs, self', ... }:
        let
          emacs = pkgs.emacs.pkgs.withPackages (epkgs: [
            epkgs.yaml
          ]);
        in
        {
          devShells.default = pkgs.mkShell {
            packages = [
              emacs
              pkgs.process-compose
            ];
            shellHook = ''
              echo "process-compose.el dev shell"
              echo "  emacs:           $(emacs --version | head -1)"
              echo "  process-compose: $(process-compose version 2>/dev/null || echo 'installed')"
              echo ""
              echo "Run tests: nix run .#test"
            '';
          };

          apps.test = {
            type = "app";
            program = toString (
              pkgs.writeShellScript "pc-test" ''
                exec ${emacs}/bin/emacs -Q --batch \
                  -L ${self}/lisp -L ${self}/test \
                  -l ert -l ${self}/test/process-compose-test.el \
                  -f ert-run-tests-batch-and-exit
              ''
            );
          };

          packages.process-compose = pkgs.emacsPackages.trivialBuild {
            pname = "process-compose";
            version = "0.1.0";
            src = "${self}/lisp";
            packageRequires = [ pkgs.emacsPackages.yaml ];
          };
          packages.default = self'.packages.process-compose;
        };
    };
}
