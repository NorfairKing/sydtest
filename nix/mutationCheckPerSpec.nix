{ pkgs, haskellPackages }:

# PROTOTYPE: a mutation check split per spec module, so that an edit only
# reruns the specs that can execute the code it touched.
#
# 'mutationCheck' runs each test package's whole suite against the whole
# instrumented library, so every derivation from the test executable onwards
# depends on every source file, and any commit reruns everything.  Here each
# spec module gets its own chain of derivations:
#
#   closure - only the files of the spec's import closure, as GHC's own
#             dependency analysis ('ghc -M') finds them: one output of
#             'closures';
#   exe     - the suite's own main, compiled from that closure with the
#             plugin instrumenting the library's modules and nothing else.
#             sydtest-discover finds only this spec, so test ids are the same
#             as in the whole suite;
#   coverage, report
#           - the driver's 'coverage' and 'run' against that one executable.
#
# Every derivation from 'closures' onwards is content-addressed.
# 'closures' reruns on any edit, because it reads the whole source tree, but
# each of its outputs is addressed by its own contents, so a spec's closure
# only changes when a file in it does.  Nix then finds the spec's exe,
# coverage and report already built for that closure (early cutoff), so they
# rerun only when it changes.
# This needs the 'ca-derivations' experimental feature wherever it is built.
#
# What goes into each closure, and how outcomes combine, is decided by the
# driver's 'per-spec-closures' and 'per-spec-aggregate' subcommands; this file
# only declares the derivations and passes paths.
#
# All closures come from one derivation with an output per spec, instead of
# a derivation per spec, because every closure reruns on every edit: one
# derivation pays the fixed cost of a build once per edit instead of once per
# spec.
#
# Which specs there are is found by listing a directory at evaluation time,
# because each needs derivations of its own; which module imports which is
# only known at build time.
# What the caller must say, because nothing here reads the .cabal files:
# the source directories, the test suite's main and its GHC options, and the
# directories of files the tests read.  The
# Haskell dependencies are taken from the packages' Nix derivations.

{ name
  # The library whose mutations are tested, by package name.
, library
, librarySourceDirs
  # The package holding the test suite, by package name.
, testPackage
  # Directories test modules may come from, including the test package's own
  # library source directories.
, testSourceDirs
  # The directory holding the suite's main and the spec modules, which must
  # also be in 'testSourceDirs'.
, specDir
, testMain ? "Spec.hs"
  # The name of the test-suite component, which is what the driver calls the
  # suite in reports.
, suiteName ? "${testPackage}-test"
, testGhcOptions ? [ "-threaded" "-rtsopts" "-with-rtsopts=-N" ]
, configFile ? null
, testProcessMemLimit ? "4g"
  # Directories of files the tests read while they run, relative to the test
  # package's root, which is where the tests run from.  Every spec gets all of
  # them, so changing one reruns every spec.
, testPackageRoot ? null
, testResourceDirs ? [ ]
  # Module name -> replacement source file.  Used to show which derivations an
  # edit to a module reaches, without making the edit.
, moduleOverrides ? { }
}:

let
  inherit (pkgs) lib;
  driver = haskellPackages.sydtest-mutation-driver;

  contentAddressed = {
    __contentAddressed = true;
    outputHashMode = "recursive";
    outputHashAlgo = "sha256";
  };

  # The driver asserts that these are not in the compiler's package set.
  compiledFromSource = [ library testPackage ];
  dependenciesOf = pkgName:
    let deps = (pkgs.haskell.lib.doCheck haskellPackages.${pkgName}).getCabalDeps;
    in deps.libraryHaskellDepends or [ ] ++ deps.testHaskellDepends or [ ];
  ghc = haskellPackages.ghcWithPackages (_:
    builtins.filter (d: !(builtins.elem (d.pname or "") compiledFromSource))
      (dependenciesOf library ++ dependenciesOf testPackage)
    ++ [ haskellPackages.sydtest-mutation-plugin ]);

  # Every module under a directory, by name, found by listing it.
  modulesUnder = dir:
    let
      go = prefix: path:
        lib.concatLists (lib.mapAttrsToList
          (entry: type:
            if type == "directory" then go (prefix ++ [ entry ]) (path + "/${entry}")
            else if lib.hasSuffix ".hs" entry
            then [ (lib.concatStringsSep "." (prefix ++ [ (lib.removeSuffix ".hs" entry) ])) ]
            else [ ])
          (builtins.readDir path));
    in
    go [ ] dir;

  specModules = builtins.filter (m: lib.hasSuffix "Spec" m && m != lib.removeSuffix ".hs" testMain) (modulesUnder specDir);

  # The builder exports every output as a shell variable, so an output name
  # must be a shell identifier.  Two specs with the same output name make the
  # derivation invalid rather than share an output.
  specOutput = specModule: "spec_" + builtins.replaceStrings [ "." ] [ "__" ] specModule;

  # The import closure of every spec, and of the library modules that no spec
  # imports, as source trees with the GHC arguments that compile them.
  # 'out' holds the module graph, for looking into what the closures hold.
  closures = pkgs.runCommand "${name}-closures"
    (contentAddressed // {
      __structuredAttrs = true;
      outputs = [ "out" "unreached" ] ++ map specOutput specModules;
      nativeBuildInputs = [ ghc ];
    }) ''
    ${driver}/bin/sydtest-mutation-driver per-spec-closures \
      ${lib.concatMapStringsSep " " (d: "--library-dir=${d}") librarySourceDirs} \
      ${lib.concatMapStringsSep " " (d: "--test-dir=${d}") testSourceDirs} \
      --test-main=${lib.escapeShellArg testMain} \
      ${lib.concatMapStringsSep " " (s: ''--spec=${s}="''${outputs[${specOutput s}]}"'') specModules} \
      --unreached-dir="''${outputs[unreached]}" \
      --graph-dir="''${outputs[out]}" \
      ${lib.concatStringsSep " " (lib.mapAttrsToList (m: f: "--override=${m}=${f}") moduleOverrides)} \
      ${lib.concatMapStringsSep " " (p: "--compiled-from-source=${p}") compiledFromSource}
  '';

  configFlag = lib.optionalString (configFile != null)
    "-fplugin-opt=Test.Syd.Mutation.Plugin:--config-file=${configFile}";

  # Compiling a closure with the plugin, with the arguments the driver wrote
  # for it, writing the manifest of the modules it instrumented to
  # $MUTATION_PLUGIN_MANIFEST_DIR.
  # It compiles from inside the source tree, because sydtest-discover looks
  # for the specs relative to the working directory.
  # A closure without 'ghc-args' has nothing to build: the driver found
  # nothing in it to instrument, so this and what comes after it is empty.
  compileInstrumented = closure: prepare: extraArgs: ''
    mkdir -p "$MUTATION_PLUGIN_MANIFEST_DIR"
    if [ -e ${closure}/ghc-args ]; then
      ${prepare}
      cp -r ${closure}/src src
      chmod -R u+w src
      cd src
      ghc --make -O0 -outputdir ../build -ilib -itest \
        -fplugin=Test.Syd.Mutation.Plugin \
        -plugin-package=sydtest-mutation-plugin \
        -package=sydtest-mutation-plugin \
        ${configFlag} \
        @${closure}/ghc-args \
        ${extraArgs}
    fi
  '';

  # The suite's main compiled from one spec's closure, installed where the
  # driver looks for a package's test suites, with the plugin's manifest of
  # the library modules it instrumented.
  exeOf = specModule: closure:
    pkgs.runCommand "${name}-exe-${specModule}"
      (contentAddressed // {
        outputs = [ "out" "manifest" ];
        nativeBuildInputs = [ ghc haskellPackages.sydtest-discover ];
      }) ''
      export MUTATION_PLUGIN_MANIFEST_DIR="$manifest"
      mkdir -p "$out"
      ${compileInstrumented closure ''mkdir -p "$out/test"'' ''${lib.escapeShellArgs testGhcOptions} -o "$out/test/${suiteName}"''}
    '';

  # The manifest of the library modules that no spec imports: every mutation
  # in them is uncovered, and this says which mutations those are.
  # Built from their closures, so it reruns only when one of those changes.
  # One derivation for all of them, because which modules they are is only
  # known at build time, and a derivation per library module would cost a
  # build for each module that a spec does import.
  unreachedManifest = pkgs.runCommand "${name}-manifest-unreached"
    (contentAddressed // {
      nativeBuildInputs = [ ghc ];
      passthru.closure = closures.unreached;
    }) ''
    export MUTATION_PLUGIN_MANIFEST_DIR="$out"
    ${compileInstrumented closures.unreached "" "-no-link"}
  '';

  # Tools the tests spawn while they run, such as a database server.
  testToolDepends = (pkgs.haskell.lib.doCheck haskellPackages.${testPackage}).getCabalDeps.testToolDepends or [ ];

  localeEnv = builtins.intersectAttrs { LANG = null; LOCALE_ARCHIVE = null; } driver;

  # What the tests run in: the resource directories, laid out as in the test
  # package.
  resources = pkgs.runCommand "${name}-resources" { } (''
    mkdir -p "$out"
  '' + lib.concatMapStringsSep "\n"
    (dir: ''
      mkdir -p "$out/$(dirname ${dir})"
      cp -r ${builtins.path { path = testPackageRoot + "/${dir}"; name = baseNameOf dir; }} "$out/${dir}"
    '')
    testResourceDirs);

  suitePkgFlag = exe: "--suite-pkg=${testPackage}=${exe}=${resources}";

  # An exe without a test suite is one with nothing to instrument, so there
  # is nothing to run.
  coverageOf = specModule: exe:
    pkgs.stdenv.mkDerivation (localeEnv // contentAddressed // {
      name = "${name}-coverage-${specModule}";
      nativeBuildInputs = testToolDepends;
      dontUnpack = true;
      dontInstall = true;
      buildPhase = ''
        mkdir -p "$out"
        if [ -d ${exe}/test ]; then
          ${driver}/bin/sydtest-mutation-driver coverage \
            --manifest=${exe.manifest} \
            ${suitePkgFlag exe} \
            --mutation-augmented-manifest-dir="$out/augmented"
        fi
      '';
    });

  reportOf = specModule: exe: coverage:
    pkgs.stdenv.mkDerivation (localeEnv // contentAddressed // {
      name = "${name}-mutation-${specModule}";
      nativeBuildInputs = testToolDepends;
      dontUnpack = true;
      dontInstall = true;
      buildPhase = ''
        mkdir -p "$out"
        if [ -d ${exe}/test ]; then
          ${driver}/bin/sydtest-mutation-driver run \
            --manifest=${exe.manifest} \
            ${suitePkgFlag exe} \
            --coverage-dir=${coverage} \
            --child-mem-limit=${testProcessMemLimit} \
            --no-fail-fast \
            --mutation-augmented-manifest-dir=augmented \
            --out-dir="$out"
        fi
      '';
    });

  perSpec = lib.genAttrs specModules (specModule:
    let
      closure = closures.${specOutput specModule};
      exe = exeOf specModule closure;
      coverage = coverageOf specModule exe;
    in
    {
      inherit closure exe coverage;
      report = reportOf specModule exe coverage;
    });

  # One outcome per mutation of the library, from the manifests of every
  # module and the reports of every spec.
  aggregate = pkgs.runCommand "${name}-mutation-per-spec"
    (contentAddressed // {
      passthru = { inherit closures perSpec unreachedManifest; };
    }) ''
    ${driver}/bin/sydtest-mutation-driver per-spec-aggregate \
      ${lib.concatMapStringsSep " " (s: "--manifest=${s.exe.manifest}") (builtins.attrValues perSpec)} \
      --manifest=${unreachedManifest} \
      ${lib.concatMapStringsSep " " (s: "--report=${s.report}") (builtins.attrValues perSpec)} \
      --out-dir="$out"
  '';
in
assert lib.assertMsg (testResourceDirs == [ ] || testPackageRoot != null)
  "mutationCheckPerSpec: testResourceDirs are relative to testPackageRoot, which is not given.";
aggregate
