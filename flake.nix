{
  description = "spectacl: a stateless CLI for querying and updating a running Slynk image";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});

      # SBCL with what the tests and the dev/smoke-test image need.
      devSbcl = pkgs: pkgs.sbcl.withPackages (ps: [ ps.fiveam ps.slynk ]);

      # Run SCRIPT in a writable copy of the source with the dev SBCL.
      lispCheck = pkgs: name: script:
        pkgs.runCommand "spectacl-${name}" { nativeBuildInputs = [ (devSbcl pkgs) ]; } ''
          export HOME=$TMPDIR
          cp -r ${self} src
          chmod -R u+w src
          cd src
          export CL_SOURCE_REGISTRY="$PWD//"
          ${script}
          touch $out
        '';
    in
    {
      packages = forAllSystems (pkgs: rec {
        spectacl = pkgs.callPackage ./nix/package.nix { };
        default = spectacl;
      });

      overlays.default = final: _prev: {
        spectacl = final.callPackage ./nix/package.nix { };
      };

      apps = forAllSystems (pkgs: {
        default = {
          type = "app";
          program = "${self.packages.${pkgs.stdenv.hostPlatform.system}.default}/bin/spectacl";
        };

        # Live smoke test from the repo root: tools/smoketest-local.sh starts
        # dev.lisp on a free port and runs tools/smoketest-client.lisp
        # against it. Like tools/smoketest.sh, but with dependencies from
        # nixpkgs, not Qlot.
        smoketest = {
          type = "app";
          program = "${pkgs.writeShellApplication {
            name = "spectacl-smoketest";
            runtimeInputs = [ (devSbcl pkgs) pkgs.bash pkgs.coreutils pkgs.gnused ];
            text = ''exec bash tools/smoketest-local.sh'';
          }}/bin/spectacl-smoketest";
        };
      });

      devShells = forAllSystems (pkgs: {
        # `sbcl --load dev.lisp`, `sbcl --load test.lisp`, `sbcl --load build.lisp`
        # work directly here: dependencies come from nixpkgs instead of Qlot.
        default = pkgs.mkShell {
          packages = [ (devSbcl pkgs) pkgs.go-task ];
          shellHook = ''export CL_SOURCE_REGISTRY="$PWD//"'';
        };
      });

      checks = forAllSystems (pkgs: {
        build = self.packages.${pkgs.stdenv.hostPlatform.system}.default;

        tests = lispCheck pkgs "tests"
          "sbcl --noinform --non-interactive --no-userinit --load test.lisp";

        # The live smoke test against a temporary Slynk image on loopback.
        smoketest = lispCheck pkgs "smoketest" "bash tools/smoketest-local.sh";
      });
    };
}
