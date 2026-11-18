{
  description = "clint: a readability-oriented analyzer for Common Lisp source files";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});

      # SBCL with everything the tests, dev.lisp and debug.lisp need.
      devSbcl = pkgs: pkgs.sbcl.withPackages (ps: [
        ps.eclector
        ps.eclector-concrete-syntax-tree
        ps.fiveam
        ps.slynk
      ]);
    in
    {
      packages = forAllSystems (pkgs: rec {
        clint = pkgs.callPackage ./nix/package.nix { };
        clint-debug = pkgs.callPackage ./nix/package.nix { debug = true; };
        default = clint;
      });

      overlays.default = final: _prev: {
        clint = final.callPackage ./nix/package.nix { };
        clint-debug = final.callPackage ./nix/package.nix { debug = true; };
      };

      apps = forAllSystems (pkgs: {
        default = {
          type = "app";
          program = "${self.packages.${pkgs.stdenv.hostPlatform.system}.default}/bin/clint";
        };
      });

      devShells = forAllSystems (pkgs: {
        # `sbcl --load test.lisp`, `--load dev.lisp`, `--load build.lisp` and
        # `--load run.lisp -- <paths>` work directly: no Quicklisp or Qlot.
        default = pkgs.mkShell {
          packages = [ (devSbcl pkgs) pkgs.go-task ];
        };
      });

      checks = forAllSystems (pkgs:
        let system = pkgs.stdenv.hostPlatform.system; in {
          build = self.packages.${system}.clint;
          build-debug = self.packages.${system}.clint-debug;

          tests = pkgs.runCommand "clint-tests" { nativeBuildInputs = [ (devSbcl pkgs) pkgs.git ]; } ''
            export HOME=$TMPDIR
            cp -r ${self} src
            chmod -R u+w src
            cd src
            # The --git-tracked tests need a worktree; the flake source has no .git.
            git init -q && git add -A
            git -c user.name=nix -c user.email=nix@localhost commit -q -m source
            sbcl --noinform --non-interactive --no-userinit --load test.lisp
            touch $out
          '';

          # clint passes its own default profile.
          lint = pkgs.runCommand "clint-lint" { nativeBuildInputs = [ self.packages.${system}.clint ]; } ''
            clint --fail-on error ${self}/src
            touch $out
          '';
        });
    };
}
