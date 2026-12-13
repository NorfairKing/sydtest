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

  closureOf = specModule: suiteClosure [ specModule ];
  suiteClosure = haskellImportClosure {
    sourceDirs = librarySourceDirs ++ testSourceDirs;
    overrides = moduleOverrides;
  };
  libraryClosure = haskellImportClosure {
    sourceDirs = librarySourceDirs;
    overrides = moduleOverrides;
  };

  # A source tree of a closure's files, laid out by module name under one
  # directory, with the suite's main when 'withMain' says so.
  sourceOf = drvName: closure: withMain:
    let
      copied = lib.mapAttrsToList
        (_: m: {
          inherit (m) relativeFile;
          storePath = builtins.path { path = m.file; name = baseNameOf m.relativeFile; };
        })
        closure;
      main = builtins.path { path = specDir + "/${testMain}"; name = testMain; };
    in
    pkgs.runCommand "${name}-source-${drvName}" { } ''
      mkdir -p "$out"
      ${lib.optionalString withMain ''cp ${main} "$out/${testMain}"''}
      ${lib.concatMapStringsSep "\n" (c: ''
        mkdir -p "$out/$(dirname ${c.relativeFile})"
        cp ${c.storePath} "$out/${c.relativeFile}"
      '') copied}
    '';

  configFlag = lib.optionalString (configFile != null)
    "-fplugin-opt=Test.Syd.Mutation.Plugin:--config-file=${configFile}";

  # Compiling a source tree with the plugin, instrumenting only the library's
  # modules and writing their manifest to $MUTATION_PLUGIN_MANIFEST_DIR.
  compileInstrumented = closure: source: ''
    # A module the import reading missed must fail to compile, which it only
    # does if no package provides it.
    for pkg in ${lib.escapeShellArgs compiledFromSource}; do
      if ghc-pkg describe "$pkg" > /dev/null 2>&1; then
        echo "$pkg is in the package set, probably through a dependency, so a module missing from the source would be taken from it."
        exit 1
      fi
    done
    cp -r ${source} src
    chmod -R u+w src
    mkdir -p "$MUTATION_PLUGIN_MANIFEST_DIR"
    ghc --make -O0 -outputdir build -isrc \
      -fplugin=Test.Syd.Mutation.Plugin \
      -plugin-package=sydtest-mutation-plugin \
      -package=sydtest-mutation-plugin \
      ${configFlag} \
      "-fplugin-opt=Test.Syd.Mutation.Plugin:--exceptions=${lib.concatStringsSep "," (notLibrary closure)}" \
  '';

  # The modules the plugin must leave alone: everything but the library's,
  # including the suite's main, which is always called Main.
  notLibrary = closure: [ "Main" ] ++ builtins.filter (m: !(builtins.elem m libraryModules)) (builtins.attrNames closure);

  # The suite's main compiled from one spec's source, installed where the
  # driver looks for a package's test suites, with the plugin's manifest of
  # the library modules it instrumented.
  exeOf = specModule: closure: source:
    pkgs.runCommand "${name}-exe-${specModule}"
      {
        outputs = [ "out" "manifest" ];
        nativeBuildInputs = [ ghc haskellPackages.sydtest-discover ];
      } ''
      export MUTATION_PLUGIN_MANIFEST_DIR="$manifest"
      mkdir -p "$out/test"
      ${compileInstrumented closure source} \
        ${lib.escapeShellArgs testGhcOptions} \
        "src/${testMain}" -o "$out/test/${suiteName}"
    '';

  # The manifest of a library module that no spec imports: every mutation in
  # it is uncovered, and this says which mutations those are.  Built from the
  # module's own closure, so it reruns only when that changes.
  unreachedManifestOf = moduleName:
    let
      closure = libraryClosure [ moduleName ];
      source = sourceOf moduleName closure false;
    in
    pkgs.runCommand "${name}-manifest-${moduleName}" { nativeBuildInputs = [ ghc ]; } ''
      export MUTATION_PLUGIN_MANIFEST_DIR="$out"
      ${compileInstrumented closure source} \
        -no-link "src/${closure.${moduleName}.relativeFile}"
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

  coverageOf = specModule: exe:
    pkgs.stdenv.mkDerivation (localeEnv // {
      name = "${name}-coverage-${specModule}";
      nativeBuildInputs = testToolDepends;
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
      nativeBuildInputs = testToolDepends;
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
        source = sourceOf specModule closure true;
        exe = exeOf specModule closure source;
        coverage = coverageOf specModule exe;
      in
      {
        inherit closure source exe coverage;
        report = reportOf specModule exe coverage;
      }));

  reachedModules = lib.unique (lib.concatMap (s: builtins.attrNames s.closure) (builtins.attrValues perSpec));
  unreachedManifests = lib.genAttrs
    (builtins.filter (m: !(builtins.elem m reachedModules)) libraryModules)
    unreachedManifestOf;

  # Every manifest of the library's modules: those the spec executables
  # instrumented and those of the modules no spec reaches.
  manifestDirs =
    map (s: s.exe.manifest) (builtins.attrValues perSpec)
    ++ builtins.attrValues unreachedManifests;

  # One outcome per mutation id, from every spec that ran it: a failed control
  # anywhere, because it makes that spec's verdicts unsound, otherwise the
  # most detecting outcome any spec gave it, and 'uncovered' for a mutation
  # that no spec reached.
  aggregate = pkgs.runCommand "${name}-mutation-per-spec"
    {
      nativeBuildInputs = [ pkgs.jq ];
      passthru = { inherit perSpec unreachedManifests; };
    } ''
    mkdir -p "$out"
    jq -s '[.[][][] | .id | join("/")] | unique' ${lib.concatMapStringsSep " " (d: "${d}/*.json") manifestDirs} > all-ids.json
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
assert lib.assertMsg (testResourceDirs == [ ] || testPackageRoot != null)
  "mutationCheckPerSpec: testResourceDirs are relative to testPackageRoot, which is not given.";
aggregate
