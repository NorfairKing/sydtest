{ haskellPackages }:

# End-to-end mutation testing checks for packages that sydtest itself depends on.
#
# Each check instruments the library packages with the mutation plugin, builds
# the corresponding test executables against the instrumented libraries, runs
# the suites in mutation mode, and writes report.txt and report.json. The
# mutation run is split per instrumented library: a check that lists several
# 'libraries' produces one report derivation each, exposed as
# 'passthru.report.<lib>', aggregated under the returned derivation.
#
# The checks do NOT fail on surviving mutations; they only fail if a test suite
# crashes or the derivation build fails. Inspect the 'report' output to see
# which mutations survived. This makes CI green even when mutation scores are
# not perfect, while still surfacing the data.
#
# Entries that should not fail on surviving mutations pass
# `assertAllKilled = false`, so `mutationCheck` returns the report derivation
# directly. Entries that should fail on surviving mutations use the default
# `assertAllKilled = true`, so `mutationCheck` returns the check derivation.

let
  # Plugin-instrumentation tunables for every in-repo mutation check live
  # in ./mutation.yaml. Passed to the plugin via '--config=PATH'.
  # Schema: Test.Syd.Mutation.Plugin.OptParse.MutationPluginConfig
  configFile = ./mutation.yaml;

  mutationCheck = args:
    haskellPackages.sydtest.mutationCheck ({ inherit configFile; } // args);
in
{
  # NOTE: libraries that sydtest (and therefore the mutation plugin/driver)
  # itself depends on cannot be instrumented here — the plugin would load
  # the mutated version of its own dep on the second build pass and either
  # crash or hang.  This currently rules out:
  #
  #   * opt-env-conf      (the plugin uses it to parse its own settings)
  #   * safe-coloured-text and its layout/parsing/terminfo siblings
  #                       (sydtest uses these for colour output, which the
  #                       mutation driver invokes during report rendering)
  #
  # If you want to mutate any of these again, the plugin/driver needs to be
  # made independent of that library first.

  mutation-sydtest-mutation-example = mutationCheck {
    name = "sydtest-mutation-example";
    libraries = [ "sydtest-mutation-example" ];
    tests = [ "sydtest-mutation-example-gen" ];
    # Lint the instrumented example so its modules double as regression tests
    # for plugin codegen: a bug that emits ill-typed/ill-kinded Core (e.g.
    # Example.MaybeCompoundLib for MaybeOp, Example.UnliftedLib for the
    # unlifted-type guard) fails this check at compile time rather than slipping
    # through as a type-dependent runtime crash.
    coreLint = true;
  };

  # Cross-package regression: 'sydtest-mutation-example-cross' has NO test
  # suite of its own.  Its only coverage comes from a spec
  # ('Example.CrossLibSpec') that lives in the *different*
  # 'sydtest-mutation-example-gen' package.  The per-library report for the
  # cross library must attribute that cross-package coverage and KILL its
  # mutations; before the per-package-coverage fix it reported them uncovered.
  # 'assertAllKilled' (the default) therefore fails the build if cross-package
  # coverage regresses (the mutations would then show up uncovered/surviving).
  mutation-sydtest-mutation-example-cross = mutationCheck {
    name = "sydtest-mutation-example-cross";
    libraries = [ "sydtest-mutation-example-cross" ];
    tests = [ "sydtest-mutation-example-gen" ];
  };

  # A package that is instrumented and whose own test suite is run, as in
  # 'packages', while another package of the check links its library and it
  # has an executable.
  # Only its own test suite kills every mutation, so 'assertAllKilled' (the
  # default) fails the build if that suite is not run against the
  # instrumented library.
  mutation-sydtest-mutation-example-self = mutationCheck {
    name = "sydtest-mutation-example-self";
    packages = [ "sydtest-mutation-example-self" ];
    tests = [ "sydtest-mutation-example-self-client" ];
  };
}
