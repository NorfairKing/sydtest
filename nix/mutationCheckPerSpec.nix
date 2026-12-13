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
#             dependency analysis ('ghc -M') finds them, and the files the
#             two packages ship: one output of 'closures';
#   exe     - the suite's own main, compiled from that closure as Cabal would
#             compile the two packages, with the plugin instrumenting the
#             library's modules.  sydtest-discover finds only this spec, so
#             test ids are the same as in the whole suite;
#   report  - the driver's coverage and mutation phases against that one
#             executable.
#
# Every derivation from 'closures' onwards is content-addressed.
# 'closures' reruns on any edit, because it reads both packages, but each of
# its outputs is addressed by its own contents, so a spec's closure only
# changes when a file in it does.  Nix then finds the spec's exe and report
# already built for that closure (early cutoff), so they rerun only when it
# changes.
# This needs the 'ca-derivations' experimental feature wherever it is built.
#
# All closures come from one derivation with an output per spec, instead of
# a derivation per spec, because every closure reruns on every edit: one
# derivation pays the fixed cost of a build once per edit instead of once per
# spec.
#
# The driver decides everything from the packages' .cabal files: which
# modules each component has, how Cabal compiles them, what each closure
# holds and whether it has anything to build.  This file only declares the
# derivations and passes paths.  The one thing it has to find out itself is
# which files may be specs, because each needs derivations of its own, so
# that has to be known at evaluation time: it lists every file under the test
# package's directory whose name ends in 'Spec.hs', and the driver gives an
# empty closure to any that is not a spec of the suite.

{ name
  # The library whose mutations are tested: its package name, and the
  # directory that holds its .cabal file.
, library
, libraryDir
  # The package holding the test suite, likewise.
, testPackage
, testPackageDir
  # The test suite, when the test package has more than one.
, testSuite ? null
, configFile ? null
, testProcessMemLimit ? "4g"
  # Fail when a mutation survived or a control failed, and with
  # assertNoneUncovered also when one is uncovered, as 'mutationCheck' does.
, assertAllKilled ? true
, assertNoneUncovered ? true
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
  cabalDepsOf = pkgName: (pkgs.haskell.lib.doCheck haskellPackages.${pkgName}).getCabalDeps;
  dependenciesOf = pkgName:
    let deps = cabalDepsOf pkgName;
    in deps.libraryHaskellDepends or [ ] ++ deps.testHaskellDepends or [ ];
  ghc = haskellPackages.ghcWithPackages (_:
    builtins.filter (d: !(builtins.elem (d.pname or "") compiledFromSource))
      (dependenciesOf library ++ dependenciesOf testPackage)
    ++ [ haskellPackages.sydtest-mutation-plugin ]);

  # Tools the packages' builds run, such as sydtest-discover.
  buildToolsOf = pkgName:
    let deps = cabalDepsOf pkgName;
    in deps.libraryToolDepends or [ ] ++ deps.testToolDepends or [ ];

  # What the packages' own builds set up before they configure, such as
  # environment variables that Template Haskell reads.
  preConfigureOf = pkgName: haskellPackages.${pkgName}.drvAttrs.preConfigure or "";

  # Every file under the test package's directory whose name ends in
  # 'Spec.hs', relative to it, outside hidden directories.
  specCandidates =
    let
      go = prefix: path:
        lib.concatLists (lib.mapAttrsToList
          (entry: type:
            if lib.hasPrefix "." entry then [ ]
            else if type == "directory" then go (prefix ++ [ entry ]) (path + "/${entry}")
            else if lib.hasSuffix "Spec.hs" entry then [ (lib.concatStringsSep "/" (prefix ++ [ entry ])) ]
            else [ ])
          (builtins.readDir path));
    in
    go [ ] testPackageDir;

  # The builder exports every output as a shell variable, so an output name
  # must be a shell identifier.  Two candidates with the same output name
  # make the derivation invalid rather than share an output.
  specOutput = file:
    "spec_" + builtins.replaceStrings [ "/" "." "-" ] [ "__" "_" "_" ] (lib.removeSuffix ".hs" file);

  # The import closure of every spec, and of the library modules that no spec
  # imports, as source trees with the plan that builds them.
  # 'out' holds the module graph, for looking into what the closures hold.
  closures = pkgs.runCommand "${name}-closures"
    (contentAddressed // {
      __structuredAttrs = true;
      outputs = [ "out" "unreached" ] ++ map specOutput specCandidates;
      nativeBuildInputs = [ ghc ];
    }) ''
    ${driver}/bin/sydtest-mutation-driver per-spec-closures \
      --library=${library}=${libraryDir} \
      --test-package=${testPackage}=${testPackageDir} \
      ${lib.optionalString (testSuite != null) "--test-suite=${testSuite}"} \
      ${lib.concatMapStringsSep " " (f: ''--spec=${f}="''${outputs[${specOutput f}]}"'') specCandidates} \
      --unreached-dir="''${outputs[unreached]}" \
      --graph-dir="''${outputs[out]}" \
      ${lib.concatStringsSep " " (lib.mapAttrsToList (m: f: "--override=${m}=${f}") moduleOverrides)}
  '';

  # Compiling a closure with the plugin instrumenting the library, in an
  # environment like the one the packages' own builds have.
  buildAttrs = contentAddressed // {
    nativeBuildInputs = [ ghc ] ++ buildToolsOf library ++ buildToolsOf testPackage;
  };
  buildScript = closure: outputArgs: ''
    ${preConfigureOf library}
    ${preConfigureOf testPackage}
    ${driver}/bin/sydtest-mutation-driver per-spec-build \
      --closure=${closure} \
      ${outputArgs} \
      ${lib.optionalString (configFile != null) "--plugin-config=${configFile}"}
  '';

  # The suite's main compiled from one spec's closure, installed where the
  # driver looks for a package's test suites, with the plugin's manifest of
  # the library modules it instrumented.
  exeOf = file: closure:
    pkgs.runCommand "${name}-exe-${specOutput file}"
      (buildAttrs // { outputs = [ "out" "manifest" ]; })
      (buildScript closure ''--out-dir="$out" --manifest-dir="$manifest"'');

  # The manifest of the library modules that no spec imports: every mutation
  # in them is uncovered, and this says which mutations those are.
  # Built from their closures, so it reruns only when one of those changes.
  # One derivation for all of them, because which modules they are is only
  # known at build time, and a derivation per library module would cost a
  # build for each module that a spec does import.
  unreachedManifest =
    pkgs.runCommand "${name}-manifest-unreached"
      (buildAttrs // { passthru.closure = closures.unreached; })
      (buildScript closures.unreached ''--manifest-dir="$out"'');

  # Tools the tests spawn while they run, such as a database server.
  testToolDepends = (cabalDepsOf testPackage).testToolDepends or [ ];

  localeEnv = builtins.intersectAttrs { LANG = null; LOCALE_ARCHIVE = null; } driver;

  reportOf = file: closure: exe:
    pkgs.stdenv.mkDerivation (localeEnv // contentAddressed // {
      name = "${name}-mutation-${specOutput file}";
      nativeBuildInputs = testToolDepends;
      dontUnpack = true;
      dontInstall = true;
      buildPhase = ''
        ${driver}/bin/sydtest-mutation-driver per-spec-report \
          --closure=${closure} \
          --exe=${exe} \
          --manifest=${exe.manifest} \
          --test-package=${testPackage} \
          --child-mem-limit=${testProcessMemLimit} \
          --out-dir="$out"
      '';
    });

  perSpec = lib.genAttrs specCandidates (file:
    let
      closure = closures.${specOutput file};
      exe = exeOf file closure;
    in
    {
      inherit closure exe;
      report = reportOf file closure exe;
    });

  # One outcome per mutation of the library, from the manifests of every
  # module and the reports of every spec, and the unsplit check's verdict.
  aggregate = pkgs.runCommand "${name}-mutation-per-spec"
    (contentAddressed // {
      passthru = { inherit closures perSpec unreachedManifest; };
    }) ''
    ${driver}/bin/sydtest-mutation-driver per-spec-aggregate \
      ${lib.concatMapStringsSep " " (s: "--manifest=${s.exe.manifest}") (builtins.attrValues perSpec)} \
      --manifest=${unreachedManifest} \
      ${lib.concatMapStringsSep " " (s: "--spec=${s.closure}=${s.report}") (builtins.attrValues perSpec)} \
      ${if assertAllKilled then "--assert-all-killed" else "--no-assert-all-killed"} \
      ${if assertNoneUncovered then "--assert-none-uncovered" else "--no-assert-none-uncovered"} \
      --out-dir="$out"
  '';
in
aggregate
