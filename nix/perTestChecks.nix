{ pkgs, haskellPackages, unsplitReport }:

# Checks for the per-test prototype (./mutationCheckPerTest.nix) on
# sydtest-mutation-example.

let
  mutationCheckPerTest = import ./mutationCheckPerTest.nix { inherit pkgs haskellPackages; };

  example = mutationCheckPerTest {
    name = "per-test-example";
    library = "sydtest-mutation-example";
    librarySourceDirs = [ ../sydtest-mutation-example/src ];
    testPackage = "sydtest-mutation-example-gen";
    testSourceDirs = [ ../sydtest-mutation-example-gen/src ../sydtest-mutation-example-gen/test ];
    specDir = ../sydtest-mutation-example-gen/test;
    configFile = ../nix/mutation.yaml;
    testPackageRoot = ../sydtest-mutation-example-gen;
  };
in
{
  mutation-per-test-example = example;

  # Splitting per test and per mutation must not change any verdict.
  mutation-per-test-consistency =
    pkgs.runCommand "mutation-per-test-consistency" { nativeBuildInputs = [ pkgs.jq ]; } ''
      jq --sort-keys '[.groups[][] | {key: (.mutation.id | join("/")), value: .outcome}] | from_entries' \
        ${unsplitReport}/report.json > unsplit.json
      jq --sort-keys . ${example}/outcomes.json > per-test.json
      if diff -u unsplit.json per-test.json; then
        echo "PASS: every mutation has the same outcome split per test and per mutation as unsplit"
        touch "$out"
      else
        echo "FAIL: splitting per test and per mutation changed these outcomes"
        exit 1
      fi
    '';
}
