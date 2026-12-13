{ pkgs, haskellPackages, unsplitReport }:

# Checks for the per-spec prototype (./mutationCheckPerSpec.nix) on
# sydtest-mutation-example.

let
  inherit (pkgs) lib;
  mutationCheckPerSpec = import ./mutationCheckPerSpec.nix { inherit pkgs haskellPackages; };

  exampleArgs = {
    name = "per-spec-example";
    library = "sydtest-mutation-example";
    libraryDir = ../sydtest-mutation-example;
    testPackage = "sydtest-mutation-example-gen";
    testPackageDir = ../sydtest-mutation-example-gen;
    configFile = ../nix/mutation.yaml;
  };

  example = mutationCheckPerSpec exampleArgs;

  # The example with a comment line put in front of each of these modules.
  # That moves every source span in them, so it changes the plugin's manifest
  # of an instrumented module that has mutations, as a real edit would.
  editedExample = editedModules: mutationCheckPerSpec (exampleArgs // {
    moduleOverrides = lib.genAttrs editedModules (m:
      builtins.toFile (baseNameOf (fileOf m))
        ("-- An edit.\n" + builtins.readFile (fileOf m)));
  });

  # Where a module of the example lives.
  fileOf = m:
    let
      rel = builtins.replaceStrings [ "." ] [ "/" ] m + ".hs";
      found = builtins.filter builtins.pathExists
        (map (d: d + "/${rel}") [ ../sydtest-mutation-example/src ../sydtest-mutation-example-gen/src ../sydtest-mutation-example-gen/test ]);
    in
    builtins.head found;

  # Shell commands that print what an edit reruns and what it changes, one
  # per line, for the specs' exes and the manifest of the modules no spec
  # imports.
  #
  # An exe or manifest reruns when its closure's output path differs between
  # the example and the edited example; otherwise Nix finds it already built
  # for that closure, which is the early cutoff this split relies on.
  # It changes when its own output paths differ, and only then does what
  # comes after it rerun.
  editOutcome = editedModules:
    let
      edited = editedExample editedModules;
      paths = lib.concatMapStringsSep ":" toString;
      compare = what: before: after: ''
        if [ ${before.closure} != ${after.closure} ]; then echo "reruns ${what}"; fi
        if [ ${paths before.outputs} != ${paths after.outputs} ]; then echo "changes ${what}"; fi
      '';
      exeOf = s: {
        inherit (s) closure;
        outputs = [ s.exe s.exe.manifest ];
      };
      manifestOf = d: {
        inherit (d) closure;
        outputs = [ d ];
      };
    in
    lib.concatStrings
      (lib.mapAttrsToList
        (spec: s: compare spec (exeOf s) (exeOf edited.perSpec.${spec}))
        example.perSpec
      ++ [ (compare "unreached manifest" (manifestOf example.unreachedManifest) (manifestOf edited.unreachedManifest)) ]);
in
{
  mutation-per-spec-example = example;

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

  # What an edit reruns, and which of those reruns change their output.
  # Every case edits a library module together with its spec, as most commits
  # change both.
  # This builds the edited examples, because what reruns is only known once
  # the closures are built, but it only builds what each edit reruns.
  mutation-per-spec-reruns =
    let
      # Specs are named by their file in the test package.
      specFile = m: "test/${builtins.replaceStrings [ "." ] [ "/" ] m}.hs";
      cases = {
        "Example.Lib + Example.LibSpec" = {
          edited = [ "Example.Lib" "Example.LibSpec" ];
          reruns = map specFile [ "Example.LibSpec" ];
          changes = map specFile [ "Example.LibSpec" ];
        };
        "Example.CaseLib + Example.CaseLibSpec" = {
          edited = [ "Example.CaseLib" "Example.CaseLibSpec" ];
          reruns = map specFile [ "Example.CaseLibSpec" ];
          changes = map specFile [ "Example.CaseLibSpec" ];
        };
        # A test module that several specs share reruns all of them, which is
        # what one big generators module does to every spec that uses it.
        # Neither exe changes, because Example.ExceptionLib has no mutations
        # and Example.Gen is not instrumented, so their coverage and report
        # runs are cut off.
        "Example.ExceptionLib + Example.Gen" = {
          edited = [ "Example.ExceptionLib" "Example.Gen" ];
          reruns = map specFile [ "Example.ExceptionLibSpec" "Example.FunctionExceptionLibSpec" ];
          changes = [ ];
        };
        # A module no spec imports reruns only the build that lists its
        # mutations as uncovered.
        # Example.UntestedLib disables its mutations, so that list stays
        # empty.
        "Example.UntestedLib" = {
          edited = [ "Example.UntestedLib" ];
          reruns = [ "unreached manifest" ];
          changes = [ ];
        };
      };
      expectedOf = c: lib.concatStringsSep ","
        (lib.sort lib.lessThan (map (x: "reruns ${x}") c.reruns ++ map (x: "changes ${x}") c.changes));
    in
    pkgs.runCommand "mutation-per-spec-reruns" { } ''
      failed=0
      ${lib.concatStrings (lib.mapAttrsToList (edit: c: ''
        actual="$( { ${editOutcome c.edited} } | sort | paste -sd, -)"
        expected=${lib.escapeShellArg (expectedOf c)}
        echo ${lib.escapeShellArg edit}": [$actual], expected [$expected]"
        if [ "$actual" != "$expected" ]; then
          failed=1
        fi
      '') cases)}
      if [ "$failed" != 0 ]; then
        echo "FAIL: an edit reruns or changes other derivations than expected"
        exit 1
      fi
      echo "PASS: every edit reruns only the derivations that depend on what it touched"
      touch "$out"
    '';
}
