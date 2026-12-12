{ pkgs, haskellPackages }:

# PROTOTYPE: a mutation check split per spec module, so that an edit only
# reruns the specs that can execute the code it touched.
#
# 'mutationCheck' runs each test package's whole suite against the whole
# instrumented library, so every derivation from the test executable onwards
# depends on every source file, and any commit reruns everything.  Here each
# spec module gets its own chain of derivations:
#
#   source  - only the files of the spec's import closure (see
#             ./haskellImportClosure.nix), each copied into the store on its
#             own, so the derivation's inputs are exactly those files'
#             contents;
#   exe     - the suite's own main, compiled from that source with the
#             plugin instrumenting the library's modules and nothing else.
#             sydtest-discover finds only this spec, so test ids are the same
#             as in the whole suite;
#   coverage, report
#           - the driver's 'coverage' and 'run' against that one executable.
#
# A spec that does not import a module, directly or not, cannot execute it,
# so it cannot cover or kill that module's mutations: splitting loses no
# verdict.  The aggregate counts a mutation as killed if any spec killed it,
# and as uncovered if no spec covered it.
#
# What the caller must say, because nothing here reads the .cabal files:
# the source directories, the test suite's main and its GHC options.  The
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
  haskellImportClosure = import ./haskellImportClosure.nix { inherit lib; };

  # The packages whose sources are compiled here must not also be in the
  # package set: a module that the import reading missed would then be taken
  # from the uninstrumented package instead of failing to compile.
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

  libraryModules = lib.concatMap modulesUnder librarySourceDirs;
  specModules = builtins.filter (lib.hasSuffix "Spec") (modulesUnder specDir);

  closureOf = specModule: haskellImportClosure {
    sourceDirs = librarySourceDirs ++ testSourceDirs;
    roots = [ specModule ];
    overrides = moduleOverrides;
  };

  # The spec's source tree: its closure's files and the suite's main, laid
  # out by module name under one directory.
  sourceOf = specModule: closure:
    let
      copied = lib.mapAttrsToList
        (_: m: {
          inherit (m) relativeFile;
          storePath = builtins.path { path = m.file; name = baseNameOf m.relativeFile; };
        })
        closure;
      main = builtins.path { path = specDir + "/${testMain}"; name = testMain; };
    in
    pkgs.runCommand "${name}-source-${specModule}" { } ''
      mkdir -p "$out"
      cp ${main} "$out/${testMain}"
      ${lib.concatMapStringsSep "\n" (c: ''
        mkdir -p "$out/$(dirname ${c.relativeFile})"
        cp ${c.storePath} "$out/${c.relativeFile}"
      '') copied}
    '';

  configFlag = lib.optionalString (configFile != null)
    "-fplugin-opt=Test.Syd.Mutation.Plugin:--config-file=${configFile}";

  # The suite's main compiled from one spec's source, installed where the
  # driver looks for a package's test suites, with the plugin's manifest of
  # the library modules it instrumented.
  exeOf = specModule: closure: source:
    let
      notLibrary = builtins.filter (m: !(builtins.elem m libraryModules)) (builtins.attrNames closure);
    in
    pkgs.runCommand "${name}-exe-${specModule}"
      {
        outputs = [ "out" "manifest" ];
        nativeBuildInputs = [ ghc haskellPackages.sydtest-discover ];
      } ''
      cp -r ${source} src
      chmod -R u+w src
      mkdir -p "$manifest" "$out/test"
      export MUTATION_PLUGIN_MANIFEST_DIR="$manifest"
      ghc --make -O0 -outputdir build -isrc \
        -fplugin=Test.Syd.Mutation.Plugin \
        -plugin-package=sydtest-mutation-plugin \
        -package=sydtest-mutation-plugin \
        ${configFlag} \
        "-fplugin-opt=Test.Syd.Mutation.Plugin:--exceptions=${lib.concatStringsSep "," notLibrary}" \
        ${lib.escapeShellArgs testGhcOptions} \
        "src/${testMain}" -o "$out/test/${suiteName}"
    '';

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

  coverageOf = specModule: exe:
    pkgs.stdenv.mkDerivation (localeEnv // {
      name = "${name}-coverage-${specModule}";
      dontUnpack = true;
      dontInstall = true;
      buildPhase = ''
        ${driver}/bin/sydtest-mutation-driver coverage \
          --manifest=${exe.manifest} \
          ${suitePkgFlag exe} \
          --mutation-augmented-manifest-dir="$out/augmented"
      '';
    });

  reportOf = specModule: exe: coverage:
    pkgs.stdenv.mkDerivation (localeEnv // {
      name = "${name}-mutation-${specModule}";
      dontUnpack = true;
      dontInstall = true;
      buildPhase = ''
        ${driver}/bin/sydtest-mutation-driver run \
          --manifest=${exe.manifest} \
          ${suitePkgFlag exe} \
          --coverage-dir=${coverage} \
          --child-mem-limit=${testProcessMemLimit} \
          --no-fail-fast \
          --mutation-augmented-manifest-dir=augmented \
          --out-dir="$out"
      '';
    });

  # Specs whose closure holds none of the library's modules cannot cover any
  # of its mutations, so they get no derivations at all.
  perSpec = lib.filterAttrs (_: s: s != null) (lib.genAttrs specModules (specModule:
    let closure = closureOf specModule;
    in
    if !(lib.any (m: builtins.elem m libraryModules) (builtins.attrNames closure))
    then null
    else
      let
        source = sourceOf specModule closure;
        exe = exeOf specModule closure source;
        coverage = coverageOf specModule exe;
      in
      {
        inherit closure source exe coverage;
        report = reportOf specModule exe coverage;
      }));

  # Every mutation of the library, for the ones no spec reaches.
  libraryManifest =
    (haskellPackages.sydtest.addManifest { inherit configFile; } haskellPackages.${library}).manifest;

  # One outcome per mutation id: the best any spec gave it, in the order the
  # list below gives, and 'uncovered' for a mutation that no spec reached.
  aggregate = pkgs.runCommand "${name}-mutation-per-spec"
    {
      nativeBuildInputs = [ pkgs.jq ];
      passthru = { inherit perSpec; };
    } ''
    mkdir -p "$out"
    jq -s '[.[][][] | .id | join("/")] | unique' ${libraryManifest}/*.json > all-ids.json
    jq -s --slurpfile all all-ids.json '
      def rank: {"killed": 0, "control_failed": 0, "timed_out": 1, "survived": 2,
                 "control_passed": 3, "skipped": 4, "uncovered": 5}[.];
      ([.[].groups[][] | {id: (.mutation.id | join("/")), outcome}]
        | group_by(.id)
        | map({key: .[0].id, value: (map(.outcome) | min_by(rank))})
        | from_entries) as $reached
      | $all[0] | map({key: ., value: ($reached[.] // "uncovered")}) | from_entries
    ' ${lib.concatMapStringsSep " " (s: "${s.report}/report.json") (builtins.attrValues perSpec)} \
      > "$out/outcomes.json"
    jq 'to_entries | group_by(.value) | map({key: .[0].value, value: length}) | from_entries' \
      "$out/outcomes.json" > "$out/tallies.json"
    cat "$out/tallies.json"
  '';
in
aggregate
