{
  description = "Optimizer subsystem: CFG, SSA, E-graph, peephole, pipeline";

  inputs = {
    # nixos-unstable, not nixpkgs-unstable: it advances only after the NixOS
    # release tests pass, so it is less likely to land a broken build.
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    # Pinned to a release tag. A bare `github:nerima-lisp/cl-weave` follows
    # that repository's default branch, so an upstream push to main would
    # break this repository's CI without warning. This used to be a
    # `flake = false` source tree handed to the runner through an environment
    # variable; it is a normal flake input now, which is what lets ASDF find
    # cl-weave through CL_SOURCE_REGISTRY like any other dependency.
    cl-cc-ast = {
      url = "github:nerima-lisp/cl-cc-ast/a45c5acecfccb91a43f6a04251e8a5d6ec3d3213";
      flake = false;
    };
    cl-cc-type = {
      url = "github:nerima-lisp/cl-cc-type/ff2e742911b4b193457a75208b7b9ad6b06ab23a";
      flake = false;
    };
    # cl-cc-bootstrap has cut no release tags yet, so a commit SHA is the only
    # immutable reference available; check-conformance.sh accepts a 40-char
    # SHA as equivalent to a tag pin for exactly this reason.
    cl-cc-bootstrap = {
      url = "github:nerima-lisp/cl-cc-bootstrap/027f6c9826010c15789454e69abd2930738b50af";
      flake = false;
    };
    cl-cc-runtime = {
      url = "github:nerima-lisp/cl-cc-runtime/d23ea44512b162def39ec981426c4c8e1af4df84";
      flake = false;
    };
    cl-cc-vm = {
      url = "github:nerima-lisp/cl-cc-vm/8bada7fa991728a061fb7c6ef4ab55e3f96ed29b";
      flake = false;
    };
    # cl-cc-vm depends on these packages; ASDF needs their source trees in
    # CL_SOURCE_REGISTRY even though cl-cc-optimize does not depend on them directly.
    cl-regex-kit = {
      url = "github:nerima-lisp/cl-regex-kit/da83905cad2bcb28518ebb28cac6628c654bb328";
      flake = false;
    };
    cl-tty-kit = {
      url = "github:nerima-lisp/cl-tty-kit/add24964a286720baa9e08722f4b611fcefdf22f";
      flake = false;
    };
    cl-prolog-kit = {
      url = "github:nerima-lisp/cl-prolog-kit/v1.7.0";
      flake = false;
    };
    cl-parser-kit = {
      url = "github:nerima-lisp/cl-parser-kit/v1.1.1";
      flake = false;
    };
    # cl-log-kit 2.0.0 drops its zero-runtime-dependency guarantee in favor of
    # these three nerima-lisp packages, used directly with no adapter layer:
    # calendar/zone handling, locks/condition-variables/atomics, and
    # filesystem operations. cl-date-kit and cl-concurrent-kit reach this
    # repository only transitively (cl-cc-runtime pulls in cl-log-kit) but ASDF
    # resolves by name against CL_SOURCE_REGISTRY, so they must be declared as
    # siblings even though nothing in this repository names them directly.
    cl-date-kit = {
      url = "github:nerima-lisp/cl-date-kit/v1.1.1";
      flake = false;
    };
    cl-concurrent-kit = {
      url = "github:nerima-lisp/cl-concurrent-kit/v0.8.0";
      flake = false;
    };
    # cl-host-kit is also a direct :depends-on of cl-cc-optimize: the roadmap
    # doc readers call host-kit:getcwd/read-file-string/split-string.
    cl-host-kit = {
      url = "github:nerima-lisp/cl-host-kit/v0.3.1";
      flake = false;
    };
    cl-log-kit = {
      url = "github:nerima-lisp/cl-log-kit/v2.2.0";
      flake = false;
    };
    cl-process-kit = {
      url = "github:nerima-lisp/cl-process-kit/v3.4.4";
      flake = false;
    };
    cl-codec-kit = {
      url = "github:nerima-lisp/cl-codec-kit/v0.6.0";
      flake = false;
    };
    cl-json-kit = {
      url = "github:nerima-lisp/cl-json-kit/v1.2.0";
      flake = false;
    };
    cl-observability-kit = {
      url = "github:nerima-lisp/cl-observability-kit/v1.1.0";
      flake = false;
    };
    cl-deflate-kit = {
      url = "github:nerima-lisp/cl-deflate-kit/v0.5.0";
      flake = false;
    };
    cl-crypto-kit = {
      url = "github:nerima-lisp/cl-crypto-kit/v0.2.2";
      flake = false;
    };
    cl-resilience-kit = {
      url = "github:nerima-lisp/cl-resilience-kit/v2.0.0";
      flake = false;
    };
    cl-boundary-kit = {
      url = "github:nerima-lisp/cl-boundary-kit/v2.3.0";
      flake = false;
    };
    # Used only as a source tree (`${cl-weave}//` in sourceRegistry below),
    # never through its flake outputs, so `flake = false` keeps this repo's
    # lock file from also dragging in cl-weave's own input graph (cl-nix-forge,
    # treefmt-nix, and their transitive nixpkgs).
    cl-weave = {
      url = "github:nerima-lisp/cl-weave/v1.7.0";
      flake = false;
    };

    # `flake = true`: checks.paredit-lint below calls its `lib.<system>.mkLintCheck`,
    # a flake output, not just an ASDF source tree.
    paredit-cli = {
      url = "github:nerima-lisp/paredit-cli/v1.7.5";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Shared feature and layer dependency checks.
    cl-nix-forge = {
      url = "github:nerima-lisp/cl-nix-forge/v0.8.0";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.orgsite.follows = "orgsite";
    };

    # Renders docs/ into the site that `packages.docs` builds.
    orgsite = {
      url = "github:nerima-lisp/orgsite/v0.1.0";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    inputs@{
      self,
      nixpkgs,
      cl-weave,
      cl-cc-ast,
      cl-cc-type,
      cl-cc-bootstrap,
      cl-cc-runtime,
      cl-cc-vm,
      cl-regex-kit,
      cl-tty-kit,
      cl-prolog-kit,
      cl-parser-kit,
      cl-date-kit,
      cl-concurrent-kit,
      cl-host-kit,
      cl-log-kit,
      cl-process-kit,
      cl-codec-kit,
      cl-json-kit,
      cl-boundary-kit,
      cl-observability-kit,
      cl-deflate-kit,
      cl-crypto-kit,
      cl-resilience-kit,
      cl-nix-forge,
      orgsite,
      paredit-cli,
      treefmt-nix,
      ...
    }:
    let
      # CI and the release pinset target x86_64-linux; aarch64-darwin is declared per R-NIX-004.
      systems = [
        "x86_64-linux"
        "aarch64-darwin"
      ];
      forAllSystems = nixpkgs.lib.genAttrs systems;

      # CL_SOURCE_REGISTRY for the test, coverage and dev environments.
      sourceRegistry = "${cl-weave}//:${cl-cc-ast}//:${cl-cc-type}//:${cl-cc-bootstrap}//:${cl-cc-runtime}//:${cl-cc-vm}//:${cl-regex-kit}//:${cl-tty-kit}//:${cl-prolog-kit}//:${cl-parser-kit}//:${cl-date-kit}//:${cl-concurrent-kit}//:${cl-host-kit}//:${cl-log-kit}//:${cl-process-kit}//:${cl-codec-kit}//:${cl-json-kit}//:${cl-boundary-kit}//:${cl-observability-kit}//:${cl-deflate-kit}//:${cl-crypto-kit}//:${cl-resilience-kit}//:${self}//";

      # Single source of truth for the package version: the `:version` form in
      # cl-cc-optimize.asd. A release only ever edits the .asd file and every Nix
      # package (default + docs) follows automatically. Nix regexes are
      # whole-string anchored and `.` never spans newlines, so the version is
      # extracted line-by-line rather than with one multi-line match.
      version =
        let
          lines = nixpkgs.lib.splitString "\n" (builtins.readFile ./cl-cc-optimize.asd);
          versionLine = builtins.head (
            builtins.filter (line: builtins.match "[[:space:]]*:version \"[^\"]*\"" line != null) lines
          );
        in
        builtins.head (builtins.match "[[:space:]]*:version \"([^\"]*)\"" versionLine);

      # treefmt drives `nix fmt` and the `checks.<system>.formatting` gate.
      # Scope is Nix only: nixfmt (RFC-style) is a zero-footgun, low-diff
      # formatter, whereas YAML formatters mangle the GitHub Actions `on:`
      # key and Markdown reformatting would churn the whole docs tree.
      treefmtEval = forAllSystems (
        system:
        treefmt-nix.lib.evalModule nixpkgs.legacyPackages.${system} {
          projectRootFile = "flake.nix";
          programs.nixfmt.enable = true;
        }
      );
    in
    {
      packages = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        rec {
          cl-cc-optimize = pkgs.sbcl.buildASDFSystem {
            pname = "cl-cc-optimize";
            inherit version;
            src = self;
            systems = [ "cl-cc-optimize" ];
          };
          default = cl-cc-optimize;

          # Rendered documentation site. `orgsite build` fails on a broken link,
          # a page missing from the nav in docs/orgsite.org, or unsupported
          # Org syntax.
          docs = cl-nix-forge.lib.${system}.mkOrgsiteDocs {
            root = ./docs;
            orgsite = orgsite.packages.${system}.default;
            pname = "cl-cc-optimize-docs";
            inherit version;
            meta = {
              description = "Documentation for cl-cc-optimize";
              homepage = "https://github.com/nerima-lisp/cl-cc-optimize";
              license = pkgs.lib.licenses.mit;
            };
          };
        }
      );

      # `nix fmt` entry point.
      formatter = forAllSystems (system: treefmtEval.${system}.config.build.wrapper);

      # Granularity lives here, NOT in extra GitHub Actions jobs: `nix flake
      # check` evaluates each attribute as its own derivation, in parallel,
      # with build caching. Add a check here rather than a job in ci.yml.
      checks = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          sourceInclude = [
            ./t/export-surface.txt
            ./cl-cc-optimize.asd
          ]
          ++ pkgs.lib.optional (builtins.pathExists ./nix/feature-dependencies.sexp) ./nix/feature-dependencies.sexp;
          featureLintSource = pkgs.lib.fileset.toSource {
            root = ./.;
            fileset = pkgs.lib.fileset.unions (
              [
                ./src
                ./t
                ./docs/src/reference
              ]
              ++ sourceInclude
            );
          };
        in
        {
          feature-lint = cl-nix-forge.lib.${system}.mkFeatureLintCheck {
            src = featureLintSource.outPath;
            featureDefinitions = "nix/feature-dependencies.sexp";
            glossary = "docs/src/reference/glossary.org";
            glossaryHeadingPrefix = "* ";
            exportSurface = "t/export-surface.txt";
            mode = "transition";
            legacyInternalRefs = "t/legacy-internal-refs.sexp";
            forbiddenNames = [
              "phases"
              "misc"
              "utils"
              "helpers"
            ];
            numberedPrefixes = [
              "FR-"
              "W"
            ];
            packagePrefix = "cl-cc/optimize/";
            infraSuffix = "/infra";
          };

          default =
            pkgs.runCommand "cl-cc-optimize-tests"
              {
                nativeBuildInputs = [
                  pkgs.sbcl
                  pkgs.coreutils
                ];
                CL_SOURCE_REGISTRY = sourceRegistry;
              }
              ''
                export HOME="$TMPDIR/home"
                mkdir -p "$HOME" "$out"
                timeout 600 sbcl --script ${self}/run-tests.lisp
                touch "$out/passed"
              '';

          orphan-tests = cl-nix-forge.lib.${system}.mkOrphanTestCheck {
            src = ./.;
            testRoots = [ "t" ];
            testSystems = [ "cl-cc-optimize/test" ];
            allowlist = [ ];
          };

          # Fails `nix flake check` when any tracked file is unformatted,
          # turning the formatter into an enforced CI gate.
          formatting = treefmtEval.${system}.config.build.check self;

          # The docs package builds with `orgsite build`, so a broken link or
          # a page missing from the nav fails the build here rather than
          # surfacing later as a failed docs.yml deploy.
          docs = self.packages.${system}.docs;

          # Fails `nix flake check` when any tracked Lisp source has a
          # structural (unbalanced-parenthesis) parse error -- the same
          # invariant every `paredit inspect check` call in this project's
          # own refactoring workflow already enforces per file, now enforced
          # once over the whole tree as a CI gate.
          paredit-lint = paredit-cli.lib.${system}.mkLintCheck {
            src = self;
            name = "cl-cc-optimize-paredit-lint";
          };
        }
      );

      apps = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          test = pkgs.writeShellApplication {
            name = "cl-cc-optimize-test";
            runtimeInputs = [
              pkgs.sbcl
              pkgs.coreutils
            ];
            text = ''
              export CL_SOURCE_REGISTRY="${sourceRegistry}"
              exec timeout 600 sbcl --script ${self}/run-tests.lisp
            '';
          };
        in
        {
          default = {
            type = "app";
            program = "${test}/bin/cl-cc-optimize-test";
          };
          test = {
            type = "app";
            program = "${test}/bin/cl-cc-optimize-test";
          };
        }
      );

      devShells = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        {
          default = pkgs.mkShell {
            packages = [ pkgs.sbcl ];
            CL_SOURCE_REGISTRY = sourceRegistry;
          };
        }
      );
    };
}
