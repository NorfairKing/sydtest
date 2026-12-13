{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.Syd.Mutation.Driver.PerSpecSpec (spec) where

import qualified Data.ByteString as SB
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Distribution.Types.Version (mkVersion)
import Path
import Path.IO (ensureDir, listDirRecurRel, withSystemTempDir)
import System.Process.Typed (ExitCodeException (..))
import Test.Syd
import Test.Syd.Mutation.Driver.CabalPackage
import Test.Syd.Mutation.Driver.ModuleGraph
import Test.Syd.Mutation.Driver.OptParse
import Test.Syd.Mutation.Driver.PerSpec
import Test.Syd.Mutation.Driver.PerSpecPlan

spec :: Spec
spec = do
  describe "perSpecPackages" $ do
    it "picks the library and the test package's only suite" $
      perSpecPackages libraryPackage testPackage Nothing `shouldBe` Right examplePackages
    it "refuses a test package with more than one suite when none is named" $
      perSpecPackages
        libraryPackage
        testPackage {cabalPackageTestSuites = [exampleSuite, exampleSuite {cabalTestSuiteName = "other"}]}
        Nothing
        `shouldBe` Left "lib-test has 2 test suites; say which one with --test-suite."
    it "refuses a generated module other than Paths_" $
      perSpecPackages
        libraryPackage {cabalPackageLibrary = Just libraryComponent {cabalComponentAutogenModules = [ModuleName "PackageInfo_lib"]}}
        testPackage
        Nothing
        `shouldBe` Left "Only Paths_ modules can be generated, not [\"PackageInfo_lib\"]"

  describe "specModuleOf" $ do
    it "is the module of a spec next to the suite's main" $
      specModuleOf [reldir|test|] [relfile|Spec.hs|] [relfile|test/Example/LibSpec.hs|]
        `shouldBe` Just (ModuleName "Example.LibSpec")
    it "is nothing for the suite's main" $
      specModuleOf [reldir|test|] [relfile|Spec.hs|] [relfile|test/Spec.hs|] `shouldBe` Nothing
    it "is nothing for a module whose name does not end in Spec" $
      specModuleOf [reldir|test|] [relfile|Spec.hs|] [relfile|test/Example/Helper.hs|] `shouldBe` Nothing
    it "is nothing for a file outside the main's directory" $
      specModuleOf [reldir|test|] [relfile|Spec.hs|] [relfile|src/Example/LibSpec.hs|] `shouldBe` Nothing
    it "is nothing for a file in a hidden directory" $
      specModuleOf [reldir|test|] [relfile|Spec.hs|] [relfile|test/.hidden/LibSpec.hs|] `shouldBe` Nothing
    it "is a spec of a suite whose sources are the package's directory" $
      specModuleOf [reldir|.|] [relfile|Spec.hs|] [relfile|LibSpec.hs|] `shouldBe` Just (ModuleName "LibSpec")

  describe "specClosure" $ do
    it "compiles the spec's closure and the suite's main as Cabal compiles their components, with the files the packages ship" $
      specClosure examplePackages exampleGraph testMain (ModuleName "BSpec")
        `shouldBe` Closure
          { closurePlan =
              ClosureBuild
                BuildPlan
                  { buildPlanUnits =
                      [ UnitPlan
                          { unitPlanId = "per-spec-library",
                            unitPlanSide = LibrarySide,
                            unitPlanInstrumentation = Instrumented,
                            unitPlanDependsOn = [],
                            unitPlanFlags = ["-XHaskell2010", "-i", "-isrc/", "-hide-all-packages", "-package", "base", "-package", "containers", "-Wno-unused-packages"],
                            unitPlanTargets = ["A", "B"]
                          },
                        UnitPlan
                          { unitPlanId = "per-spec-test-suite",
                            unitPlanSide = TestSide,
                            unitPlanInstrumentation = NotInstrumented,
                            unitPlanDependsOn = ["per-spec-library"],
                            unitPlanFlags = ["-XHaskell2010", "-threaded", "-i", "-itest/", "-hide-all-packages", "-package", "base", "-package", "sydtest", "-Wno-unused-packages"],
                            unitPlanTargets = ["BSpec", "Helper", "test/Spec.hs"]
                          }
                      ],
                    buildPlanExecutable =
                      Just
                        ExecutablePlan
                          { executablePlanName = "lib-test-suite",
                            executablePlanLinkFlags = ["-package", "base", "-package", "containers", "-package", "sydtest", "-XHaskell2010", "-threaded"]
                          }
                  },
            closureSourceFiles =
              Set.fromList
                [ SourceFile LibrarySide [relfile|lib.cabal|],
                  SourceFile LibrarySide [relfile|templates/a.txt|],
                  SourceFile LibrarySide [relfile|src/A.hs|],
                  SourceFile LibrarySide [relfile|src/B.hs|],
                  SourceFile TestSide [relfile|lib-test.cabal|],
                  SourceFile TestSide [relfile|test_resources/golden.txt|],
                  SourceFile TestSide [relfile|test/BSpec.hs|],
                  SourceFile TestSide [relfile|test/Helper.hs|],
                  SourceFile TestSide [relfile|test/Spec.hs|]
                ]
          }
    it "has nothing to build for a spec that reaches none of the library's modules" $
      specClosure examplePackages exampleGraph testMain (ModuleName "NothingSpec")
        `shouldBe` Closure (ClosureNothingToBuild ReachesNoLibraryModule) Set.empty

  describe "unreachedClosure" $ do
    it "compiles the library modules that no spec imports, with their closures" $
      unreachedClosure examplePackages exampleGraph (Set.fromList (map ModuleName ["ASpec", "NothingSpec"]))
        `shouldBe` Closure
          { closurePlan =
              ClosureBuild
                BuildPlan
                  { buildPlanUnits =
                      [ UnitPlan
                          { unitPlanId = "per-spec-library",
                            unitPlanSide = LibrarySide,
                            unitPlanInstrumentation = Instrumented,
                            unitPlanDependsOn = [],
                            unitPlanFlags = ["-XHaskell2010", "-i", "-isrc/", "-hide-all-packages", "-package", "base", "-package", "containers", "-Wno-unused-packages"],
                            unitPlanTargets = ["A", "B", "C"]
                          }
                      ],
                    buildPlanExecutable = Nothing
                  },
            closureSourceFiles =
              Set.fromList
                [ SourceFile LibrarySide [relfile|lib.cabal|],
                  SourceFile LibrarySide [relfile|templates/a.txt|],
                  SourceFile LibrarySide [relfile|src/A.hs|],
                  SourceFile LibrarySide [relfile|src/B.hs|],
                  SourceFile LibrarySide [relfile|src/C.hs|]
                ]
          }
    it "has nothing to build when every library module is imported by a spec" $
      unreachedClosure examplePackages exampleGraph (Set.fromList (map ModuleName ["BSpec", "CSpec"]))
        `shouldBe` Closure (ClosureNothingToBuild EveryLibraryModuleIsReached) Set.empty

  describe "runPerSpecClosures" $ do
    it "lets GHC see only the packages a component depends on, as Cabal does" $
      withSystemTempDir "per-spec-closures-test" $ \dir -> do
        let libDir = dir </> [reldir|lib|]
            testDir = dir </> [reldir|lib-test|]
            write d f contents = do
              ensureDir (parent (d </> f))
              SB.writeFile (fromAbsFile (d </> f)) contents
        write libDir [relfile|lib.cabal|] "cabal-version: 2.0\nname: lib\nversion: 0.1\nbuild-type: Simple\nlibrary\n  exposed-modules: A\n  hs-source-dirs: src\n  build-depends: base\n  default-language: Haskell2010\n"
        -- containers is in the compiler's package set, but not in the
        -- library's build-depends.
        write libDir [relfile|src/A.hs|] "module A where\nimport Data.Map ()\n"
        write testDir [relfile|lib-test.cabal|] "cabal-version: 2.0\nname: lib-test\nversion: 0.1\nbuild-type: Simple\ntest-suite lib-test-suite\n  type: exitcode-stdio-1.0\n  main-is: Spec.hs\n  hs-source-dirs: test\n  build-depends: base, lib\n  default-language: Haskell2010\n"
        write testDir [relfile|test/Spec.hs|] "{-# OPTIONS_GHC -F -pgmF sydtest-discover #-}\n"
        runPerSpecClosures
          PerSpecClosuresSettings
            { perSpecClosuresSettingLibrary = PackageSource "lib" libDir,
              perSpecClosuresSettingTestPackage = PackageSource "lib-test" testDir,
              perSpecClosuresSettingTestSuite = Nothing,
              perSpecClosuresSettingSpecs = [],
              perSpecClosuresSettingUnreachedOutDir = dir </> [reldir|out/unreached|],
              perSpecClosuresSettingGraphOutDir = dir </> [reldir|out/graph|],
              perSpecClosuresSettingModuleOverrides = []
            }
          `shouldThrow` (\ExitCodeException {} -> True)
    it "reads the packages' .cabal files, and writes each spec's closure with the flags of its components" $
      withSystemTempDir "per-spec-closures-test" $ \dir -> do
        let libDir = dir </> [reldir|lib|]
            testDir = dir </> [reldir|lib-test|]
            out = dir </> [reldir|out|]
            write d f contents = do
              ensureDir (parent (d </> f))
              SB.writeFile (fromAbsFile (d </> f)) contents
        write libDir [relfile|lib.cabal|] $
          SB.intercalate
            "\n"
            [ "cabal-version: 2.0",
              "name: lib",
              "version: 0.1",
              "build-type: Simple",
              "extra-source-files: templates/*.txt",
              "library",
              "  exposed-modules: A B C",
              "  other-modules: Paths_lib",
              "  autogen-modules: Paths_lib",
              "  hs-source-dirs: src",
              "  build-depends: base",
              "  default-language: Haskell2010",
              "  if impl(ghc >= 9.0)",
              "    cpp-options: -DMODERN",
              ""
            ]
        write libDir [relfile|templates/a.txt|] "A template\n"
        -- Only the library's own C preprocessor options make A import B.
        write libDir [relfile|src/A.hs|] "{-# LANGUAGE CPP #-}\nmodule A where\n#ifdef MODERN\nimport B\n#endif\n"
        write libDir [relfile|src/B.hs|] "module B where\nimport Paths_lib\n"
        write libDir [relfile|src/C.hs|] "module C where\n"
        write testDir [relfile|lib-test.cabal|] $
          SB.intercalate
            "\n"
            [ "cabal-version: 2.0",
              "name: lib-test",
              "version: 0.1",
              "build-type: Simple",
              "test-suite lib-test-suite",
              "  type: exitcode-stdio-1.0",
              "  main-is: Spec.hs",
              "  other-modules: ASpec NothingSpec",
              "  hs-source-dirs: test",
              "  build-depends: base, lib",
              "  default-language: Haskell2010",
              ""
            ]
        write testDir [relfile|test/Spec.hs|] "{-# OPTIONS_GHC -F -pgmF sydtest-discover #-}\n"
        write testDir [relfile|test/ASpec.hs|] "module ASpec where\nimport A\n"
        write testDir [relfile|test/NothingSpec.hs|] "module NothingSpec where\n"
        write dir [relfile|C-edited.hs|] "-- An edit.\nmodule C where\n"
        runPerSpecClosures
          PerSpecClosuresSettings
            { perSpecClosuresSettingLibrary = PackageSource "lib" libDir,
              perSpecClosuresSettingTestPackage = PackageSource "lib-test" testDir,
              perSpecClosuresSettingTestSuite = Nothing,
              perSpecClosuresSettingSpecs =
                [ SpecOutput [relfile|test/ASpec.hs|] (out </> [reldir|ASpec|]),
                  SpecOutput [relfile|test/NothingSpec.hs|] (out </> [reldir|NothingSpec|]),
                  SpecOutput [relfile|test/Spec.hs|] (out </> [reldir|Main|])
                ],
              perSpecClosuresSettingUnreachedOutDir = out </> [reldir|unreached|],
              perSpecClosuresSettingGraphOutDir = out </> [reldir|graph|],
              perSpecClosuresSettingModuleOverrides = [ModuleOverride (ModuleName "C") (dir </> [relfile|C-edited.hs|])]
            }
        (_, files) <- listDirRecurRel out
        plans <-
          mapM
            (\d -> (,) d <$> readClosurePlan (out </> d))
            [[reldir|ASpec|], [reldir|NothingSpec|], [reldir|Main|], [reldir|unreached|]]
        unreachedC <- T.readFile (fromAbsFile (out </> [relfile|unreached/src/lib/src/C.hs|]))
        pathsModule <- T.readFile (fromAbsFile (out </> [relfile|ASpec/src/lib/per-spec-autogen/Paths_lib.hs|]))
        let libraryUnit targets =
              UnitPlan
                { unitPlanId = "per-spec-library",
                  unitPlanSide = LibrarySide,
                  unitPlanInstrumentation = Instrumented,
                  unitPlanDependsOn = [],
                  unitPlanFlags = ["-XHaskell2010", "-optP-DMODERN", "-i", "-isrc/", "-iper-spec-autogen/", "-hide-all-packages", "-package", "base", "-Wno-unused-packages"],
                  unitPlanTargets = targets
                }
        ( Set.fromList (map fromRelFile files),
          Map.fromList plans,
          unreachedC,
          T.pack (fromAbsDir (out </> [reldir|ASpec/src/lib|])) `T.isInfixOf` pathsModule
          )
          `shouldBe` ( Set.fromList
                         [ "ASpec/plan.json",
                           "ASpec/src/lib/lib.cabal",
                           "ASpec/src/lib/templates/a.txt",
                           "ASpec/src/lib/src/A.hs",
                           "ASpec/src/lib/src/B.hs",
                           "ASpec/src/lib/per-spec-autogen/Paths_lib.hs",
                           "ASpec/src/test/lib-test.cabal",
                           "ASpec/src/test/test/ASpec.hs",
                           "ASpec/src/test/test/Spec.hs",
                           "NothingSpec/plan.json",
                           "Main/plan.json",
                           "unreached/plan.json",
                           "unreached/src/lib/lib.cabal",
                           "unreached/src/lib/templates/a.txt",
                           "unreached/src/lib/src/C.hs",
                           "graph/closures.json",
                           "graph/unreached.json"
                         ],
                       Map.fromList
                         [ ( [reldir|ASpec|],
                             ClosureBuild
                               BuildPlan
                                 { buildPlanUnits =
                                     [ libraryUnit ["A", "B", "Paths_lib"],
                                       UnitPlan
                                         { unitPlanId = "per-spec-test-suite",
                                           unitPlanSide = TestSide,
                                           unitPlanInstrumentation = NotInstrumented,
                                           unitPlanDependsOn = ["per-spec-library"],
                                           unitPlanFlags = ["-XHaskell2010", "-i", "-itest/", "-hide-all-packages", "-package", "base", "-Wno-unused-packages"],
                                           unitPlanTargets = ["ASpec", "test/Spec.hs"]
                                         }
                                     ],
                                   buildPlanExecutable =
                                     Just
                                       ExecutablePlan
                                         { executablePlanName = "lib-test-suite",
                                           executablePlanLinkFlags = ["-package", "base", "-XHaskell2010"]
                                         }
                                 }
                           ),
                           ([reldir|NothingSpec|], ClosureNothingToBuild ReachesNoLibraryModule),
                           ([reldir|Main|], ClosureNothingToBuild NotASpecOfTheSuite),
                           ( [reldir|unreached|],
                             ClosureBuild
                               BuildPlan
                                 { buildPlanUnits = [libraryUnit ["C"]],
                                   buildPlanExecutable = Nothing
                                 }
                           )
                         ],
                       "-- An edit.\nmodule C where\n",
                       True
                     )

testMain :: SourceFile
testMain = SourceFile TestSide [relfile|test/Spec.hs|]

libraryComponent :: CabalComponent
libraryComponent =
  CabalComponent
    { cabalComponentSourceDirs = [[reldir|src|]],
      cabalComponentModules = map ModuleName ["A", "B", "C"],
      cabalComponentAutogenModules = [],
      cabalComponentIncludeDirs = [],
      cabalComponentGhcFlags = ["-XHaskell2010"],
      cabalComponentDependencies = ["base", "containers"]
    }

libraryPackage :: CabalPackage
libraryPackage =
  CabalPackage
    { cabalPackageName = "lib",
      cabalPackageVersion = mkVersion [0, 1],
      cabalPackageCabalFile = [relfile|lib.cabal|],
      cabalPackageShippedFiles = [[relfile|templates/a.txt|]],
      cabalPackageDataDir = [reldir|.|],
      cabalPackageLibrary = Just libraryComponent,
      cabalPackageTestSuites = []
    }

exampleSuite :: CabalTestSuite
exampleSuite =
  CabalTestSuite
    { cabalTestSuiteName = "lib-test-suite",
      cabalTestSuiteMainIs = [relfile|Spec.hs|],
      cabalTestSuiteComponent =
        CabalComponent
          { cabalComponentSourceDirs = [[reldir|test|]],
            cabalComponentModules = map ModuleName ["ASpec", "BSpec", "CSpec", "Helper", "NothingSpec"],
            cabalComponentAutogenModules = [],
            cabalComponentIncludeDirs = [],
            cabalComponentGhcFlags = ["-XHaskell2010", "-threaded"],
            cabalComponentDependencies = ["base", "lib", "sydtest"]
          }
    }

testPackage :: CabalPackage
testPackage =
  CabalPackage
    { cabalPackageName = "lib-test",
      cabalPackageVersion = mkVersion [0, 1],
      cabalPackageCabalFile = [relfile|lib-test.cabal|],
      cabalPackageShippedFiles = [[relfile|test_resources/golden.txt|]],
      cabalPackageDataDir = [reldir|.|],
      cabalPackageLibrary = Nothing,
      cabalPackageTestSuites = [exampleSuite]
    }

examplePackages :: PerSpecPackages
examplePackages =
  PerSpecPackages
    { perSpecLibraryPackage = libraryPackage,
      perSpecLibrary = libraryComponent,
      perSpecTestPackage = testPackage,
      perSpecTestLibrary = Nothing,
      perSpecTestSuite = exampleSuite
    }

-- | Library modules A, B (imports A) and C; specs ASpec (imports A), BSpec
-- (imports B and the test module Helper), CSpec (imports C) and NothingSpec
-- (imports nothing).
exampleGraph :: ModuleGraph
exampleGraph =
  let node side file imports =
        ModuleNode
          { moduleNodeFiles = Set.singleton (SourceFile side file),
            moduleNodeImports = Set.fromList (map ModuleName imports)
          }
   in ModuleGraph
        ( Map.fromList
            [ (ModuleName "A", node LibrarySide [relfile|src/A.hs|] []),
              (ModuleName "B", node LibrarySide [relfile|src/B.hs|] ["A"]),
              (ModuleName "C", node LibrarySide [relfile|src/C.hs|] []),
              (ModuleName "Helper", node TestSide [relfile|test/Helper.hs|] []),
              (ModuleName "ASpec", node TestSide [relfile|test/ASpec.hs|] ["A"]),
              (ModuleName "BSpec", node TestSide [relfile|test/BSpec.hs|] ["B", "Helper"]),
              (ModuleName "CSpec", node TestSide [relfile|test/CSpec.hs|] ["C"]),
              (ModuleName "NothingSpec", node TestSide [relfile|test/NothingSpec.hs|] [])
            ]
        )
