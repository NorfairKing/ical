{
  description = "ical";
  nixConfig = {
    extra-substituters = "https://ical.cachix.org";
    extra-trusted-public-keys = "ical.cachix.org-1:p7f+GXzQmwWs/h0Od3mQJNoB/8hJb86HjgHUtB4vF+c=";
  };

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs?ref=nixos-26.11";
    nixpkgs-26_05.url = "github:NixOS/nixpkgs?ref=nixos-26.05";
    nixpkgs-25_11.url = "github:NixOS/nixpkgs?ref=nixos-25.11";
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
    validity.url = "github:NorfairKing/validity";
    validity.flake = false;
    autodocodec.url = "github:NorfairKing/autodocodec";
    autodocodec.flake = false;
    safe-coloured-text.url = "github:NorfairKing/safe-coloured-text";
    safe-coloured-text.flake = false;
    fast-myers-diff.url = "github:NorfairKing/fast-myers-diff";
    fast-myers-diff.flake = false;
    sydtest.url = "github:NorfairKing/sydtest";
    sydtest.flake = false;
    opt-env-conf.url = "github:NorfairKing/opt-env-conf";
    opt-env-conf.flake = false;
    conformance.url = "github:NorfairKing/conformance";
    conformance.flake = false;
    dekking.url = "github:NorfairKing/dekking";
    dekking.flake = false;
    hopinion.url = "github:NorfairKing/hopinion";
    hopinion.flake = false;
    marginalia.url = "github:NorfairKing/marginalia";
  };

  outputs =
    { self
    , nixpkgs
    , nixpkgs-26_05
    , nixpkgs-25_11
    , pre-commit-hooks
    , validity
    , safe-coloured-text
    , autodocodec
    , fast-myers-diff
    , sydtest
    , opt-env-conf
    , conformance
    , dekking
    , hopinion
    , marginalia
    }:
    let
      system = "x86_64-linux";
      nixpkgsFor = nixpkgs: import nixpkgs { inherit system; };
      pkgs = nixpkgsFor nixpkgs;
      haskellPackagesFor = nixpkgs: (nixpkgsFor nixpkgs).haskellPackages.extend (
        pkgs.lib.composeManyExtensions [
          (pkgs.callPackage (validity + "/nix/overrides.nix") { })
          (pkgs.callPackage (autodocodec + "/nix/overrides.nix") { })
          (pkgs.callPackage (safe-coloured-text + "/nix/overrides.nix") { })
          (pkgs.callPackage (fast-myers-diff + "/nix/overrides.nix") { })
          (pkgs.callPackage (sydtest + "/nix/overrides.nix") { })
          (pkgs.callPackage (opt-env-conf + "/nix/overrides.nix") { })
          (pkgs.callPackage (conformance + "/nix/overrides.nix") { })
          (pkgs.callPackage (dekking + "/nix/overrides.nix") { })
          self.overrides.${system}
        ]
      );
      haskellPackages = haskellPackagesFor nixpkgs;
      # hopinion is built against the versions of its dependencies that this
      # flake pins, through their overlays, rather than against the package set
      # that builds ical.
      hopinionPkgs = import nixpkgs {
        inherit system;
        overlays = [
          (import (hopinion + "/nix/overlay.nix"))
          (import (validity + "/nix/overlay.nix"))
          (import (autodocodec + "/nix/overlay.nix"))
          (import (safe-coloured-text + "/nix/overlay.nix"))
          (import (fast-myers-diff + "/nix/overlay.nix"))
          (import (sydtest + "/nix/overlay.nix"))
          (import (opt-env-conf + "/nix/overlay.nix"))
        ];
      };
    in
    {
      overrides.${system} = pkgs.callPackage ./nix/overrides.nix { };
      overlays.${system} = import ./nix/overlay.nix;
      packages.${system} = {
        default = haskellPackages.icalRelease;
        specs = pkgs.callPackage ./nix/specs.nix { };
      };
      checks.${system} =
        let
          backwardCompatibilityCheckFor = nixpkgs: (haskellPackagesFor nixpkgs).icalRelease;
          allNixpkgs = {
            inherit
              nixpkgs-26_05
              nixpkgs-25_11;
          };
          backwardCompatibilityChecks = pkgs.lib.mapAttrs (_: nixpkgs: backwardCompatibilityCheckFor nixpkgs) allNixpkgs;
        in
        backwardCompatibilityChecks // {
          spec-check =
            let
              sources = pkgs.lib.fileset.toSource {
                root = ./.;
                fileset = pkgs.lib.fileset.unions [
                  (pkgs.lib.fileset.fileFilter (file: file.hasExt "hs") ./.)
                  ./ical-spec-check/unquoted-sections.txt
                  ./ical-spec-check/exempt-constructors.txt
                  ./ical-spec-check/exempt-functions.txt
                  ./ical-spec-check/exempt-rules.txt
                  ./ical-spec-check/untested-examples.txt
                ];
              };
            in
            pkgs.runCommand "spec-check" { } ''
              cd ${sources}
              ${haskellPackages.ical-spec-check}/bin/ical-spec-check \
                --spec-dir ${self.packages.${system}.specs} \
                --unquoted-sections ical-spec-check/unquoted-sections.txt \
                --exempt-constructors ical-spec-check/exempt-constructors.txt \
                --exempt-functions ical-spec-check/exempt-functions.txt \
                --exempt-rules ical-spec-check/exempt-rules.txt \
                --untested-examples ical-spec-check/untested-examples.txt \
                --grammar-dir ical/src \
                ical ical-gen ical-recurrence ical-recurrence-gen ical-interop-test
              touch $out
            '';
          hopinion = hopinionPkgs.hopinion.makeHopinionCheck {
            src = ./.;
            inherit haskellPackages;
            packages = [
              "ical"
              "ical-gen"
              "ical-recurrence"
              "ical-recurrence-gen"
              "ical-interop-test"
              "ical-spec-check"
            ];
          };
          coverage-report = haskellPackages.dekking.makeCoverageReport {
            name = "test-coverage-report";
            packages = [
              "ical"
              "ical-recurrence"
            ];
            coverage = [
              "ical-gen"
              "ical-recurrence-gen"
              "ical-interop-test"
            ];
          };
          mutation-ical = haskellPackages.sydtest.mutationCheck {
            name = "ical";
            configFile = ./mutation.yaml;
            libraries = [ "ical" ];
            tests = [ "ical-gen" ];
            optimisation = 1;
            coverageJobs = 32;
          };
          mutation-ical-recurrence = haskellPackages.sydtest.mutationCheck {
            name = "ical-recurrence";
            configFile = ./mutation.yaml;
            libraries = [ "ical-recurrence" ];
            tests = [ "ical-recurrence-gen" ];
            optimisation = 1;
            coverageJobs = 32;
          };
          pre-commit = pre-commit-hooks.lib.${system}.run {
            src = ./.;
            hooks = {
              hlint.enable = true;
              hpack.enable = true;
              ormolu.enable = true;
              nixpkgs-fmt.enable = true;
              nixpkgs-fmt.excludes = [ ".*/default.nix" ];
              cabal2nix.enable = true;
              marginalia = {
                enable = true;
                name = "marginalia";
                description = "Show [check] annotations near changed lines";
                package = marginalia.packages.${system}.default;
                entry = "${marginalia.packages.${system}.default}/bin/marginalia --base development";
                language = "system";
                pass_filenames = false;
                stages = [ "pre-commit" ];
                verbose = true;
              };
            };
          };
        };
      devShells.${system}.default = haskellPackages.shellFor {
        name = "ical-shell";
        packages = p: builtins.attrValues p.icalPackages;
        withHoogle = true;
        doBenchmark = true;
        buildInputs = with pkgs; [
          cabal-install
          zlib
        ] ++ haskellPackages.ical-interop-test.interop-inputs
        ++ self.checks.${system}.pre-commit.enabledPackages;
        shellHook = self.checks.${system}.pre-commit.shellHook;
      };
    };
}
