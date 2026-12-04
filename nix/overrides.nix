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
  sydtestPkg = name: sydtestPkgWith name { };
  sydtestPkgWith =
    name: args:
    buildFromSdist (
      overrideCabal (self.callPackage (../${name}) args)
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
    # sydtest-ctrl-c-suite is an executable of sydtest-test itself, which
    # cabal2nix mistakes for a package.
    # Setup does not put it on the PATH for the test suite, unlike stack and
    # cabal-install, so do that here.
    "sydtest-test" = overrideCabal (sydtestPkgWith "sydtest-test" { sydtest-ctrl-c-suite = null; }) (old: {
      preCheck = (old.preCheck or "") + ''
        export PATH="$PWD/dist/build/sydtest-ctrl-c-suite:$PATH"
      '';
    });
    "sydtest-misbehaved-test-suite" = sydtestPkg "sydtest-misbehaved-test-suite";
  };
in
{
  inherit sydtestPackages;

  sydtestRelease = symlinkJoin {
    name = "sydtest-release";
    paths = attrValues self.sydtestPackages;
    passthru = self.sydtestPackages;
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

  # A dependency of persistent-postgresql.
  # Nixpkgs marks it broken because its test suite needs a running PostgreSQL
  # server on localhost, which the build sandbox does not have.
  postgresql-simple-interval =
    dontCheck (unmarkBroken super.postgresql-simple-interval);

  # sydtest-webdriver is written against the webdriver 0.12 API.
  # The webdriver version in nixpkgs replaced that API (the WebDriver class,
  # WDSessionState and the internal command modules are gone), so stay on
  # 0.12 until sydtest-webdriver is ported.
  webdriver = dontCheck (self.callHackage "webdriver" "0.12.0.1" { });
} // sydtestPackages
