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
# All closures come from one derivation with an output per spec, instead of
# a derivation per spec, because every closure reruns on every edit: one
# derivation pays the fixed cost of a build once per edit instead of once per
# spec.
#
# A spec that does not import a module, directly or not, cannot execute it,
# so it cannot cover or kill that module's mutations: splitting loses no
# verdict.  The aggregate counts a mutation as killed if any spec killed it,
# and as uncovered if no spec covered it.
#
# Which modules there are is found by listing directories at evaluation time;
# which module imports which is only known at build time.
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

  # The packages whose sources are compiled here must not also be in the
  # package set: GHC would otherwise resolve an import of one of their modules
  # to the uninstrumented package, both in the module graph and when
  # compiling, instead of to the source.
  compiledFromSource = [ library testPackage ];
  dependenciesOf = pkgName:
    let deps = (pkgs.haskell.lib.doCheck haskellPackages.${pkgName}).getCabalDeps;
    in deps.libraryHaskellDepends or [ ] ++ deps.testHaskellDepends or [ ];
  ghc = haskellPackages.ghcWithPackages (_:
    builtins.filter (d: !(builtins.elem (d.pname or "") compiledFromSource))
      (dependenciesOf library ++ dependenciesOf testPackage)
    ++ [ haskellPackages.sydtest-mutation-plugin ]);

  assertNotInPackageSet = ''
    for pkg in ${lib.escapeShellArgs compiledFromSource}; do
      if ghc-pkg describe "$pkg" > /dev/null 2>&1; then
        echo "$pkg is in the package set, probably through a dependency, so its modules would be taken from it instead of from the source."
        exit 1
      fi
    done
  '';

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
  specModules = builtins.filter (m: lib.hasSuffix "Spec" m && m != lib.removeSuffix ".hs" testMain) (modulesUnder specDir);

  relativeFileOf = moduleName: builtins.replaceStrings [ "." ] [ "/" ] moduleName + ".hs";

  # The builder exports every output as a shell variable, so an output name
  # must be a shell identifier.  Two specs with the same output name make the
  # derivation invalid rather than share an output.
  specOutput = specModule: "spec_" + builtins.replaceStrings [ "." ] [ "__" ] specModule;

  # The import closure of every spec, and of the library modules that no spec
  # imports, each laid out under 'src', with the library's files under 'lib'
  # and the tests' under 'test'.  Keeping the sides apart is how a build tells
  # a library module from a test module.
  # Each closure also lists its library modules and its other modules.
  # 'out' holds the module graph, for looking into what the closures hold.
  closures = pkgs.runCommand "${name}-closures"
    (contentAddressed // {
      __structuredAttrs = true;
      outputs = [ "out" "unreached" ] ++ map specOutput specModules;
      nativeBuildInputs = [ ghc pkgs.jq ];
    }) ''
    ${assertNotInPackageSet}
    mkdir -p src/lib src/test
    ${lib.concatMapStringsSep "\n" (dir: ''cp -rn --no-preserve=mode ${dir}/. src/lib/'') librarySourceDirs}
    ${lib.concatMapStringsSep "\n" (dir: ''cp -rn --no-preserve=mode ${dir}/. src/test/'') testSourceDirs}
    ${lib.concatStrings (lib.mapAttrsToList (moduleName: file: ''
      if [ -e "src/lib/${relativeFileOf moduleName}" ]; then
        cp --no-preserve=mode ${file} "src/lib/${relativeFileOf moduleName}"
      elif [ -e "src/test/${relativeFileOf moduleName}" ]; then
        cp --no-preserve=mode ${file} "src/test/${relativeFileOf moduleName}"
      else
        echo "There is no module ${moduleName} to override."
        exit 1
      fi
    '') moduleOverrides)}

    ghc -M -dep-makefile deps -outputdir build -isrc/lib -isrc/test \
      ${lib.escapeShellArgs (libraryModules ++ specModules)}

    graph="''${outputs[out]}"
    mkdir -p "$graph"
    # Each rule says that a module's object depends on a source file, which is
    # that module's, or on another module's interface, which it imports.
    jq -R -n '
      def moduleOf: sub("^build/"; "") | sub("\\.[a-z-]+$"; "") | gsub("/"; ".");
      [inputs | select(test("^[^#]")) | split(" : ") | {module: (.[0] | moduleOf), dep: .[1]}]
      | group_by(.module)
      | map({
          key: .[0].module,
          value: {
            files: [.[].dep | select(startswith("src/")) | sub("^src/"; "")],
            imports: [.[].dep | select(startswith("build/")) | moduleOf]
          }
        })
      | from_entries as $graph
      | def closure:
          {seen: [.], todo: [.]}
          | until(.todo == [];
              (.todo | map($graph[.].imports // []) | add // [] | unique) as $next
              | ($next - .seen) as $new
              | {seen: (.seen + $new), todo: $new})
          | .seen | sort;
      $graph | with_entries(.key as $m | .value = ($m | closure | {
        modules: .,
        files: (map($graph[.].files) | add | unique)
      }))
    ' deps > "$graph/closures.json"
    jq --argjson specs ${lib.escapeShellArg (builtins.toJSON specModules)} \
      '[.[$specs[]].modules[]] | unique' "$graph/closures.json" > "$graph/reached.json"
    jq --argjson libs ${lib.escapeShellArg (builtins.toJSON libraryModules)} \
      '$libs - .' "$graph/reached.json" > "$graph/unreached.json"

    # Copies the union of the closures of the given modules, as a JSON list,
    # to a directory.
    copyClosure() {
      local modules="$1"
      local dest="$2"
      mkdir -p "$dest/src/lib" "$dest/src/test"
      jq -r --argjson ms "$modules" '[.[$ms[]].files[]] | unique[]' "$graph/closures.json" | while read -r file; do
        mkdir -p "$dest/src/$(dirname "$file")"
        cp "src/$file" "$dest/src/$file"
      done
      (cd "$dest/src/lib" && find . -name '*.hs' | sed 's|^\./||; s|\.hs$||; s|/|.|g' | sort) > "$dest/library-modules"
      jq -r --argjson ms "$modules" '[.[$ms[]].modules[]] | unique[]' "$graph/closures.json" \
        | { grep -vxF -f "$dest/library-modules" || true; } > "$dest/other-modules"
    }

    ${lib.concatMapStrings (specModule: ''
      copyClosure ${lib.escapeShellArg (builtins.toJSON [ specModule ])} "''${outputs[${specOutput specModule}]}"
      cp src/test/${testMain} "''${outputs[${specOutput specModule}]}/src/test/${testMain}"
    '') specModules}
    copyClosure "$(cat "$graph/unreached.json")" "''${outputs[unreached]}"
    cp "$graph/unreached.json" "''${outputs[unreached]}/unreached.json"
  '';

  configFlag = lib.optionalString (configFile != null)
    "-fplugin-opt=Test.Syd.Mutation.Plugin:--config-file=${configFile}";

  # Compiling a closure with the plugin, instrumenting only the library's
  # modules and writing their manifest to $MUTATION_PLUGIN_MANIFEST_DIR.
  # The plugin leaves alone every other module of the closure, and the suite's
  # main, which is always called Main.
  # It compiles from inside the source tree, because sydtest-discover looks
  # for the specs relative to the working directory.
  compileInstrumented = closure: ''
    ${assertNotInPackageSet}
    cp -r ${closure}/src src
    chmod -R u+w src
    cd src
    mkdir -p "$MUTATION_PLUGIN_MANIFEST_DIR"
    exceptions="$( (echo Main; cat ${closure}/other-modules) | paste -sd, -)"
    ghc --make -O0 -outputdir ../build -ilib -itest \
      -fplugin=Test.Syd.Mutation.Plugin \
      -plugin-package=sydtest-mutation-plugin \
      -package=sydtest-mutation-plugin \
      ${configFlag} \
      "-fplugin-opt=Test.Syd.Mutation.Plugin:--exceptions=$exceptions" \
  '';

  # The suite's main compiled from one spec's closure, installed where the
  # driver looks for a package's test suites, with the plugin's manifest of
  # the library modules it instrumented.  A spec that reaches none of the
  # library's modules cannot cover any of its mutations, so it gets an empty
  # output here and in the derivations after this one.
  exeOf = specModule: closure:
    pkgs.runCommand "${name}-exe-${specModule}"
      (contentAddressed // {
        outputs = [ "out" "manifest" ];
        nativeBuildInputs = [ ghc haskellPackages.sydtest-discover ];
      }) ''
      export MUTATION_PLUGIN_MANIFEST_DIR="$manifest"
      mkdir -p "$out" "$manifest"
      if [ -s ${closure}/library-modules ]; then
        mkdir -p "$out/test"
        ${compileInstrumented closure} \
          ${lib.escapeShellArgs testGhcOptions} \
          "test/${testMain}" -o "$out/test/${suiteName}"
      fi
    '';

  # The manifest of the library modules that no spec imports: every mutation
  # in them is uncovered, and this says which mutations those are.
  # Built from their closures, so it reruns only when one of those changes.
  # One derivation for all of them, because which modules they are is only
  # known at build time, and a derivation per library module would cost a
  # build for each module that a spec does import.
  unreachedManifest = pkgs.runCommand "${name}-manifest-unreached"
    (contentAddressed // {
      nativeBuildInputs = [ ghc pkgs.jq ];
      passthru.closure = closures.unreached;
    }) ''
    export MUTATION_PLUGIN_MANIFEST_DIR="$out"
    mkdir -p "$out"
    if [ -s ${closures.unreached}/library-modules ]; then
      ${compileInstrumented closures.unreached} \
        -no-link $(jq -r '.[] | gsub("\\."; "/") | "lib/\(.).hs"' ${closures.unreached}/unreached.json)
    fi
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

  # Every manifest of the library's modules: those the spec executables
  # instrumented and those of the modules no spec reaches.
  manifestDirs = map (s: s.exe.manifest) (builtins.attrValues perSpec) ++ [ unreachedManifest ];

  # One outcome per mutation id, from every spec that ran it: a failed control
  # anywhere, because it makes that spec's verdicts unsound, otherwise the
  # most detecting outcome any spec gave it, and 'uncovered' for a mutation
  # that no spec reached.
  aggregate = pkgs.runCommand "${name}-mutation-per-spec"
    (contentAddressed // {
      nativeBuildInputs = [ pkgs.jq ];
      passthru = { inherit closures perSpec unreachedManifest resources testToolDepends localeEnv; };
    }) ''
    mkdir -p "$out"
    find ${lib.concatStringsSep " " manifestDirs} -name '*.json' -print0 \
      | xargs -0 jq -s '[.[][][] | .id | join("/")] | unique' > all-ids.json
    find ${lib.concatMapStringsSep " " (s: "${s.report}") (builtins.attrValues perSpec)} \
      -maxdepth 1 -name report.json -print0 \
      | xargs -0 jq -s --slurpfile all all-ids.json '
      def rank: {"killed": 0, "control_failed": 0, "timed_out": 1, "survived": 2,
                 "control_passed": 3, "skipped": 4, "uncovered": 5}[.];
      ([.[].groups[][] | {id: (.mutation.id | join("/")), outcome}]
        | group_by(.id)
        | map({key: .[0].id, value: (map(.outcome) | min_by(rank))})
        | from_entries) as $reached
      | $all[0] | map({key: ., value: ($reached[.] // "uncovered")}) | from_entries
    ' > "$out/outcomes.json"
    jq 'to_entries | group_by(.value) | map({key: .[0].value, value: length}) | from_entries' \
      "$out/outcomes.json" > "$out/tallies.json"
    cat "$out/tallies.json"
  '';
in
assert lib.assertMsg (testResourceDirs == [ ] || testPackageRoot != null)
  "mutationCheckPerSpec: testResourceDirs are relative to testPackageRoot, which is not given.";
aggregate
