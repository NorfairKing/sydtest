{ pkgs, haskellPackages }:

# PROTOTYPE: the per-spec mutation check (./mutationCheckPerSpec.nix) split
# further, into a derivation per test for coverage and a derivation per
# mutation to run, made at build time by the driver.
#
# Which tests a spec has is only known once its executable is built, and
# which mutations a test covers only once it has run, so the derivations
# are made by two producers, each a build whose output is a derivation
# (dynamic derivations), which add derivations to the store from inside the
# build (recursive-nix):
#
#   plan-coverage  - reads every spec's executable (from the per-spec
#                    check), adds a coverage derivation per test, and
#                    outputs the second producer;
#   plan-mutations - reads every test's coverage, adds a derivation per
#                    mutation that a test covers, and outputs the aggregate.
#
# The result is the aggregate's output, through 'builtins.outputOf' twice.
# Every derivation the producers add is content-addressed, and refers to the
# spec's executable by its store path, so it is the same derivation, already
# built, whenever that executable is the same.
#
# This needs the 'ca-derivations', 'dynamic-derivations' and
# 'recursive-nix' experimental features, and the 'recursive-nix' system
# feature, on every machine that evaluates or builds it.

args@{ name
, testPackage
, testProcessMemLimit ? "4g"
, ...
}:

let
  inherit (pkgs) lib;
  driver = haskellPackages.sydtest-mutation-driver;

  perSpecCheck = import ./mutationCheckPerSpec.nix { inherit pkgs haskellPackages; } args;
  inherit (perSpecCheck) perSpec unreachedManifest resources testToolDepends localeEnv;
  specs = builtins.attrValues perSpec;

  # Named for the aggregate: each producer's output is named after it, and a
  # producer's output is the next derivation, so the names gain a '.drv' per
  # step back.
  aggregateName = "${name}-mutation-per-test";

  config = {
    context = {
      name = aggregateName;
      inherit (pkgs.stdenv.hostPlatform) system;
      driver = "${driver}/bin/sydtest-mutation-driver";
      bash = "${pkgs.bash}/bin/bash";
      nix = "${pkgs.nix}/bin/nix";
      test_package = testPackage;
      resources = "${resources}";
      child_mem_limit = testProcessMemLimit;
      # What the tests run with in the per-spec check's stdenv builds, as far
      # as they can tell.
      environment = localeEnv // {
        PATH = lib.makeBinPath ([ pkgs.coreutils pkgs.bash ] ++ testToolDepends);
      };
      manifests = map (s: "${s.exe.manifest}") specs ++ [ "${unreachedManifest}" ];
    };
    specs = lib.mapAttrsToList
      (specModule: s: {
        module = specModule;
        exe = "${s.exe}";
        manifest = "${s.exe.manifest}";
      })
      perSpec;
  };

  planCoverage = pkgs.runCommand "${aggregateName}.drv.drv"
    (localeEnv // {
      __contentAddressed = true;
      outputHashMode = "text";
      outputHashAlgo = "sha256";
      requiredSystemFeatures = [ "recursive-nix" ];
      nativeBuildInputs = testToolDepends;
      config = builtins.toJSON config;
      passAsFile = [ "config" ];
    }) ''
    ${driver}/bin/sydtest-mutation-driver plan-coverage --config "$configPath" --out "$out"
  '';

  aggregate = builtins.outputOf (builtins.outputOf planCoverage.outPath "out") "out";
in
pkgs.runCommand "${name}-mutation-per-test-result"
{
  passthru = { inherit planCoverage perSpecCheck; };
} ''
  mkdir -p "$out"
  cp ${aggregate}/outcomes.json ${aggregate}/tallies.json "$out/"
  cat "$out/tallies.json"
''
