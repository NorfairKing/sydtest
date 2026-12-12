{ runCommand, lib }:

# Evaluation check: cabalLibraryModules reads the main library's modules from
# .cabal files laid out the ways it claims to understand, and nothing else.
#
# A module it misses is caught later by the mutation check's 'shards'
# derivation, but a word it wrongly takes for a module is not: it would get a
# derivation of its own that runs no mutations.

let
  cabalLibraryModules = import ./cabalLibraryModules.nix { inherit lib; };

  cases = {
    hpack = {
      cabalFile = ''
        cabal-version: 1.12
        name:           mylib
        version:        0.0.0.0

        library
          exposed-modules:
              My.Lib
              My.Lib.Internal
          other-modules:
              My.Hidden
              Paths_mylib
          autogen-modules:
              My.Generated
              Paths_mylib
          hs-source-dirs:
              src
          build-depends:
              base

        test-suite mylib-test
          type: exitcode-stdio-1.0
          main-is: Spec.hs
          other-modules:
              My.LibSpec
      '';
      expected = [ "My.Lib" "My.Lib.Internal" "My.Hidden" ];
    };

    valuesOnTheFieldLine = {
      cabalFile = ''
        library
          exposed-modules: My.A, My.B
          other-modules: My.C
          build-depends: base
      '';
      expected = [ "My.A" "My.B" "My.C" ];
    };

    conditionalAfterModules = {
      cabalFile = ''
        library
          hs-source-dirs: src
          exposed-modules:
            My.A
            -- A comment between modules.
            My.B
          if flag(dev)
            ghc-options: -Werror
          else
            ghc-options: -Wall
      '';
      expected = [ "My.A" "My.B" ];
    };

    namedLibrariesAreNotTheMainOne = {
      cabalFile = ''
        library internal
          exposed-modules:
              My.Internal

        library
          exposed-modules:
              My.Main
      '';
      expected = [ "My.Main" ];
    };
  };

  actual = lib.mapAttrs (name: c: cabalLibraryModules (builtins.toFile "${name}.cabal" c.cabalFile)) cases;
  expected = lib.mapAttrs (_: c: c.expected) cases;

  failures = lib.filterAttrs (name: modules: modules != expected.${name}) actual;
in
runCommand "mutation-cabal-library-modules" { } (
  if failures == { } then ''
    echo "PASS: cabalLibraryModules reads every fixture as expected"
    touch $out
  '' else ''
    echo "FAIL: cabalLibraryModules misread these fixtures:"
    echo ${lib.escapeShellArg (lib.concatStringsSep "\n" (lib.mapAttrsToList
      (name: modules: "  ${name}: got [${toString modules}], expected [${toString expected.${name}}]")
      failures))}
    exit 1
  ''
)
