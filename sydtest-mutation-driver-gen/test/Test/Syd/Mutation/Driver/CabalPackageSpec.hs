{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.Syd.Mutation.Driver.CabalPackageSpec (spec) where

import qualified Data.ByteString as SB
import Distribution.Types.Version (mkVersion)
import Path
import Path.IO (ensureDir, withSystemTempDir)
import Test.Syd
import Test.Syd.Mutation.Driver.CabalPackage
import Test.Syd.Mutation.Driver.ModuleGraph (ModuleName (..))

spec :: Spec
spec = do
  describe "readCabalPackage" $
    it "reads what Cabal would compile on this machine, with the package's default flags" $
      withSystemTempDir "cabal-package-test" $ \dir -> do
        let write f contents = do
              ensureDir (parent (dir </> f))
              SB.writeFile (fromAbsFile (dir </> f)) contents
        write [relfile|pkg.cabal|] $
          SB.intercalate
            "\n"
            [ "cabal-version: 2.0",
              "name: pkg",
              "version: 1.2.3",
              "build-type: Simple",
              "extra-source-files: templates/*.hamlet",
              "data-dir: share",
              "data-files: *.json",
              "flag fast",
              "  default: True",
              "  manual: True",
              "library",
              "  exposed-modules: Pkg",
              "  other-modules: Paths_pkg",
              "  hs-source-dirs: src",
              "  include-dirs: include",
              "  build-depends: base, text",
              "  default-language: Haskell2010",
              "  default-extensions: OverloadedStrings NoImplicitPrelude",
              "  cpp-options: -DPKG",
              "  ghc-options: -Wall",
              "  if flag(fast)",
              "    ghc-options: -O2",
              "  if impl(ghc < 8.0)",
              "    build-depends: ancient",
              "test-suite pkg-test",
              "  type: exitcode-stdio-1.0",
              "  main-is: Spec.hs",
              "  other-modules: PkgSpec",
              "  hs-source-dirs: test",
              "  build-depends: base, pkg",
              "  default-language: GHC2021",
              "  ghc-options: -threaded",
              ""
            ]
        write [relfile|templates/home.hamlet|] "<p>Home\n"
        write [relfile|templates/README|] "Not a template\n"
        write [relfile|share/config.json|] "{}\n"
        package <- readCabalPackage (mkVersion [9, 12]) dir [relfile|pkg.cabal|]
        package
          `shouldBe` CabalPackage
            { cabalPackageName = "pkg",
              cabalPackageVersion = mkVersion [1, 2, 3],
              cabalPackageCabalFile = [relfile|pkg.cabal|],
              cabalPackageShippedFiles = [[relfile|templates/home.hamlet|], [relfile|share/config.json|]],
              cabalPackageDataDir = [reldir|share|],
              cabalPackageLibrary =
                Just
                  CabalComponent
                    { cabalComponentSourceDirs = [[reldir|src|]],
                      cabalComponentModules = [ModuleName "Pkg", ModuleName "Paths_pkg"],
                      cabalComponentAutogenModules = [ModuleName "Paths_pkg"],
                      cabalComponentIncludeDirs = [[reldir|include|]],
                      cabalComponentGhcFlags = ["-XHaskell2010", "-XOverloadedStrings", "-XNoImplicitPrelude", "-optP-DPKG", "-Wall", "-O2"],
                      cabalComponentDependencies = ["base", "text"]
                    },
              cabalPackageTestSuites =
                [ CabalTestSuite
                    { cabalTestSuiteName = "pkg-test",
                      cabalTestSuiteMainIs = [relfile|Spec.hs|],
                      cabalTestSuiteComponent =
                        CabalComponent
                          { cabalComponentSourceDirs = [[reldir|test|]],
                            cabalComponentModules = [ModuleName "PkgSpec"],
                            cabalComponentAutogenModules = [],
                            cabalComponentIncludeDirs = [],
                            cabalComponentGhcFlags = ["-XGHC2021", "-threaded"],
                            cabalComponentDependencies = ["base", "pkg"]
                          }
                    }
                ]
            }

  describe "pathsModuleName" $
    it "is Paths_ and the package's name with dashes as underscores" $
      pathsModuleName
        CabalPackage
          { cabalPackageName = "my-pkg",
            cabalPackageVersion = mkVersion [0],
            cabalPackageCabalFile = [relfile|my-pkg.cabal|],
            cabalPackageShippedFiles = [],
            cabalPackageDataDir = [reldir|.|],
            cabalPackageLibrary = Nothing,
            cabalPackageTestSuites = []
          }
        `shouldBe` ModuleName "Paths_my_pkg"

  describe "renderPathsModule" $
    it "renders a Paths_ module with the version and the data directory" $
      pureGoldenStringFile
        "test_resources/per-spec/paths-module.golden"
        ( renderPathsModule
            CabalPackage
              { cabalPackageName = "my-pkg",
                cabalPackageVersion = mkVersion [1, 2, 3],
                cabalPackageCabalFile = [relfile|my-pkg.cabal|],
                cabalPackageShippedFiles = [],
                cabalPackageDataDir = [reldir|.|],
                cabalPackageLibrary = Nothing,
                cabalPackageTestSuites = []
              }
            [absdir|/nix/store/closure/src/lib|]
        )
