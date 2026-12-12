{ pkgs, haskellPackages, unsplitReport }:

# Checks for the per-spec prototype (./mutationCheckPerSpec.nix) on
# sydtest-mutation-example.

let
  inherit (pkgs) lib;
  mutationCheckPerSpec = import ./mutationCheckPerSpec.nix { inherit pkgs haskellPackages; };

  exampleArgs = {
    name = "per-spec-example";
    library = "sydtest-mutation-example";
    librarySourceDirs = [ ../sydtest-mutation-example/src ];
    testPackage = "sydtest-mutation-example-gen";
    testSourceDirs = [ ../sydtest-mutation-example-gen/src ../sydtest-mutation-example-gen/test ];
    specDir = ../sydtest-mutation-example-gen/test;
    configFile = ../nix/mutation.yaml;
    testPackageRoot = ../sydtest-mutation-example-gen;
  };

  example = mutationCheckPerSpec exampleArgs;

  # The specs whose report derivation an edit to these modules changes, and the
  # untested modules whose manifest derivation it changes, which is what Nix
  # would rerun for that edit.  An edit is simulated by appending
  # a comment, so only evaluation is needed.
  rerunBy = editedModules:
    let
      edited = mutationCheckPerSpec (exampleArgs // {
        moduleOverrides = lib.genAttrs editedModules (m:
          builtins.toFile (baseNameOf (fileOf m))
            (builtins.readFile (fileOf m) + "\n-- An edit.\n"));
      });
    in
    builtins.attrNames
      (lib.filterAttrs
        (spec: s: s.report.drvPath != (edited.perSpec.${spec}.report.drvPath or null))
        example.perSpec)
    ++ map (m: "manifest of ${m}") (builtins.attrNames (lib.filterAttrs
      (m: d: d.drvPath != (edited.unreachedManifests.${m}.drvPath or null))
      example.unreachedManifests));

  # Where a module of the example lives.
  fileOf = m:
    let
      rel = builtins.replaceStrings [ "." ] [ "/" ] m + ".hs";
      found = builtins.filter builtins.pathExists
        (map (d: d + "/${rel}") (exampleArgs.librarySourceDirs ++ exampleArgs.testSourceDirs));
    in
    builtins.head found;
  haskellImportClosure = import ./haskellImportClosure.nix { inherit lib; };
in
{
  mutation-per-spec-example = example;

  # The import reading finds every form of import it claims to, and keeps the
  # over-approximations it documents.
  mutation-haskell-import-closure =
    let
      modules = {
        Root = ''
          {-# LANGUAGE PackageImports #-}
          module Root (main) where

          import A
          import qualified B as BB
          import {-# SOURCE #-} C
          import safe D (d)
          import "local" E
          import F qualified as FF
          import Data.List (sort)
          #if 0
          import G
          #endif
          {-
          import H
          -}
          main :: IO ()
          main = pure ()
        '';
        A = "module A where\nimport I\n";
        B = "module B where\n";
        C = "module C where\n";
        D = "module D where\n";
        E = "module E where\n";
        F = "module F where\n";
        G = "module G where\n";
        H = "module H where\n";
        I = "module I where\nimport A\n";
        Unreached = "module Unreached where\n";
      };
      actual = builtins.attrNames (haskellImportClosure {
        sourceDirs = [ ];
        roots = [ "Root" ];
        overrides = lib.mapAttrs (m: text: builtins.toFile "${m}.hs" text) modules;
      });
      expected = [ "A" "B" "C" "D" "E" "F" "G" "H" "I" "Root" ];
    in
    pkgs.runCommand "mutation-haskell-import-closure" { } (
      if actual == expected then ''
        echo "PASS: the import closure is [${toString actual}]"
        touch "$out"
      '' else ''
        echo "FAIL: the import closure is [${toString actual}], expected [${toString expected}]"
        exit 1
      ''
    );

  # Splitting per spec must not change any verdict.
  mutation-per-spec-consistency =
    pkgs.runCommand "mutation-per-spec-consistency" { nativeBuildInputs = [ pkgs.jq ]; } ''
      jq --sort-keys '[.groups[][] | {key: (.mutation.id | join("/")), value: .outcome}] | from_entries' \
        ${unsplitReport}/report.json > unsplit.json
      jq --sort-keys . ${example}/outcomes.json > per-spec.json
      if diff -u unsplit.json per-spec.json; then
        echo "PASS: every mutation has the same outcome split per spec as unsplit"
        touch "$out"
      else
        echo "FAIL: splitting per spec changed these outcomes"
        exit 1
      fi
    '';

  # Which specs an edit reruns.  Every case edits a library module together
  # with its spec, as most commits change both.
  mutation-per-spec-reruns =
    let
      cases = {
        "Example.Lib + Example.LibSpec" = {
          actual = rerunBy [ "Example.Lib" "Example.LibSpec" ];
          expected = [ "Example.LibSpec" ];
        };
        "Example.CaseLib + Example.CaseLibSpec" = {
          actual = rerunBy [ "Example.CaseLib" "Example.CaseLibSpec" ];
          expected = [ "Example.CaseLibSpec" ];
        };
        # A test module that several specs share reruns all of them, which is
        # what one big generators module does to every spec that uses it.
        "Example.ExceptionLib + Example.Gen" = {
          actual = rerunBy [ "Example.ExceptionLib" "Example.Gen" ];
          expected = [ "Example.ExceptionLibSpec" "Example.FunctionExceptionLibSpec" ];
        };
        # A module no spec imports reruns only the build that lists its
        # mutations as uncovered.
        "Example.UntestedLib" = {
          actual = rerunBy [ "Example.UntestedLib" ];
          expected = [ "manifest of Example.UntestedLib" ];
        };
      };
      failures = lib.filterAttrs (_: c: c.actual != c.expected) cases;
      render = cs: lib.concatStringsSep "\n" (lib.mapAttrsToList
        (edit: c: "${edit}: reruns [${toString c.actual}], expected [${toString c.expected}]")
        cs);
    in
    pkgs.runCommand "mutation-per-spec-reruns" { } (
      if failures == { } then ''
        echo ${lib.escapeShellArg (render cases)}
        echo "PASS: every edit reruns only the specs that import what it touched"
        touch "$out"
      '' else ''
        echo ${lib.escapeShellArg (render failures)}
        exit 1
      ''
    );
}
