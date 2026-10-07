{ lib
, haskell
, libredirect
, redis
, postgresql
, sqitchPg
, iana-etc
, chromedriver
, chromium
, selenium-server-standalone
, symlinkJoin
, callPackage
, ...
}:

self: super:
with lib;
with haskell.lib;

let
  sydtestPkg =
    name:
    buildFromSdist (
      overrideCabal (self.callPackage (../${name}) { })
        (old: {
          doBenchmark = true;
          configureFlags = (old.configureFlags or [ ]) ++ [
            # Optimisations
            "--ghc-options=-O2"
            # Extra warnings
            "--ghc-options=-Wall"
            "--ghc-options=-Wincomplete-uni-patterns"
            "--ghc-options=-Wincomplete-record-updates"
            "--ghc-options=-Wpartial-fields"
            "--ghc-options=-Widentities"
            "--ghc-options=-Wredundant-constraints"
            "--ghc-options=-Wcpp-undef"
            "--ghc-options=-Wunused-packages"
            "--ghc-options=-Werror"
            "--ghc-options=-Wno-deprecations"
          ];
        })
    );

  fontsConfig = callPackage ./fonts-conf.nix { };
  setupFontsConfigScript = ''
    export FONTCONFIG_SYSROOT=${fontsConfig}
  '';
  enableWebdriver = haskellPkg: overrideCabal haskellPkg (old:
    let
      webdriverDeps = [
        chromium
        chromedriver
        selenium-server-standalone
      ];
    in
    {
      testDepends = (old.testDepends or [ ]) ++ webdriverDeps;
      preConfigure = (old.preConfigure or "") + setupFontsConfigScript;
      passthru = (old.passthru or { }) // { inherit webdriverDeps; };
    });

  sydtestPackages = {
    "sydtest" = (sydtestPkg "sydtest").overrideAttrs (old:
      let
        addManifest = callPackage ./addManifest.nix {
          mutationDriver = self.sydtest-mutation-driver;
          mutationPlugin = self.sydtest-mutation-plugin;
          mutationCore = self.sydtest-mutation-core;
        };
        addMutationRuntimeDependency = callPackage ./addMutationRuntimeDependency.nix {
          haskellPackages = self;
        };
        assertMutationScore = callPackage ./assertMutationScore.nix {
          mutationDriver = self.sydtest-mutation-driver;
        };
        mutationCheck = callPackage ./mutationCheck.nix {
          inherit addMutationRuntimeDependency;
          haskellPackages = self;
        };
      in
      {
        passthru = (old.passthru or { }) // {
          inherit addManifest addMutationRuntimeDependency assertMutationScore mutationCheck;
        };
      });
    "sydtest-aeson" = sydtestPkg "sydtest-aeson";
    "sydtest-autodocodec" = sydtestPkg "sydtest-autodocodec";
    "sydtest-discover" = sydtestPkg "sydtest-discover";
    "sydtest-hedgehog" = sydtestPkg "sydtest-hedgehog";
    "sydtest-hspec" = sydtestPkg "sydtest-hspec";
    "sydtest-mutation" = sydtestPkg "sydtest-mutation";
    "sydtest-mutation-core" = sydtestPkg "sydtest-mutation-core";
    "sydtest-mutation-driver" = sydtestPkg "sydtest-mutation-driver";
    "sydtest-mutation-driver-gen" = sydtestPkg "sydtest-mutation-driver-gen";
    "sydtest-mutation-example" = sydtestPkg "sydtest-mutation-example";
    "sydtest-mutation-example-cross" = sydtestPkg "sydtest-mutation-example-cross";
    "sydtest-mutation-example-gen" = sydtestPkg "sydtest-mutation-example-gen";
    "sydtest-mutation-plugin" = sydtestPkg "sydtest-mutation-plugin";
    "sydtest-mutation-runtime" = sydtestPkg "sydtest-mutation-runtime";
    "sydtest-persistent" = sydtestPkg "sydtest-persistent";
    "sydtest-persistent-sqlite" = sydtestPkg "sydtest-persistent-sqlite";
    "sydtest-process" = sydtestPkg "sydtest-process";
    "sydtest-servant" = sydtestPkg "sydtest-servant";
    "sydtest-typed-process" = sydtestPkg "sydtest-typed-process";
    "sydtest-wai" = sydtestPkg "sydtest-wai";
    "sydtest-yesod" = sydtestPkg "sydtest-yesod";
    "sydtest-hedis" = addTestToolDepend (sydtestPkg "sydtest-hedis") redis;
    "sydtest-persistent-postgresql" = addTestToolDepend (sydtestPkg "sydtest-persistent-postgresql") postgresql;
    "sydtest-sqitch-postgres" = addTestToolDepends (sydtestPkg "sydtest-sqitch-postgres") [ postgresql sqitchPg ];
    "sydtest-sqitch-postgres-persistent" = addTestToolDepends (sydtestPkg "sydtest-sqitch-postgres-persistent") [ postgresql sqitchPg ];
    "sydtest-webdriver" = (enableWebdriver (sydtestPkg "sydtest-webdriver")).overrideAttrs (old: {
      passthru = (old.passthru or { }) // {
        inherit fontsConfig;
        inherit setupFontsConfigScript;
        inherit enableWebdriver;
      };
    });
    "sydtest-webdriver-screenshot" = enableWebdriver (sydtestPkg "sydtest-webdriver-screenshot");
    "sydtest-webdriver-yesod" = enableWebdriver (sydtestPkg "sydtest-webdriver-yesod");
    "sydtest-test" = overrideCabal (sydtestPkg "sydtest-test") (old: {
      # We turn off tests on other versions because they generate different
      # random data and/or add different data to the callstack.
      # This makes the output tests fail.
      doCheck = self.ghc.version == "9.10.3";
    });
    "sydtest-misbehaved-test-suite" = sydtestPkg "sydtest-misbehaved-test-suite";
  };

  # Mutation packages depend on stm-containers / list-t / a GHC-API-specific
  # plugin, which the forward-compatibility build (horizon-advance) does not
  # ship.  Keep them out of the forward-compat release so it only exercises
  # the non-mutation surface against newer GHCs.
  #
  # This is an explicit list rather than a prefix filter so that a future
  # non-mutation package whose name happens to start with `sydtest-mutation`
  # is not silently excluded.
  mutationPkgNames = [
    "sydtest-mutation"
    "sydtest-mutation-core"
    "sydtest-mutation-driver"
    "sydtest-mutation-driver-gen"
    "sydtest-mutation-example"
    "sydtest-mutation-example-cross"
    "sydtest-mutation-example-gen"
    "sydtest-mutation-plugin"
    "sydtest-mutation-runtime"
  ];
  sydtestPackagesWithoutMutation =
    removeAttrs sydtestPackages mutationPkgNames;
in
{
  inherit sydtestPackages;

  sydtestRelease = symlinkJoin {
    name = "sydtest-release";
    paths = attrValues self.sydtestPackages;
    passthru = self.sydtestPackages;
  };

  # Release containing every sydtest package except the mutation-testing
  # ones — used by the forward-compatibility check, which builds against
  # GHC versions that lack the mutation packages' dependencies.
  sydtestReleaseWithoutMutation = symlinkJoin {
    name = "sydtest-release-without-mutation";
    paths = attrValues sydtestPackagesWithoutMutation;
    passthru = sydtestPackagesWithoutMutation;
  };

  # Until https://github.com/jfischoff/tmp-postgres/issues/281
  tmp-postgres =
    dontCheck (self.callCabal2nix "tmp-postgres"
      (builtins.fetchGit
        {
          url = "https://github.com/jfischoff/tmp-postgres";
          rev = "7f2467a6d6d5f6db7eed59919a6773fe006cf22b";
        })
      { });
} // sydtestPackages
