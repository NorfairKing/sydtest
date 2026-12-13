{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Test.Syd.Mutation.Driver.ModuleGraphSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Path
import Test.Syd
import Test.Syd.Mutation.Driver.Gen ()
import Test.Syd.Mutation.Driver.ModuleGraph
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "ModuleName" $
    genValidSpec @ModuleName

  describe "ModuleGraph" $
    genValidSpec @ModuleGraph

  describe "parseModuleName" $ do
    it "parses every valid module name" $
      forAllValid $ \m ->
        parseModuleName (moduleNameText m) `shouldBe` Right m
    it "parses a hierarchical module name" $
      parseModuleName "Example.Lib" `shouldBe` Right (ModuleName "Example.Lib")
    it "rejects an empty component" $
      parseModuleName "Example..Lib" `shouldBe` Left "Not a module name: \"Example..Lib\""
    it "rejects a lower-case component" $
      parseModuleName "Example.lib" `shouldBe` Left "Not a module name: \"Example.lib\""

  describe "moduleNameRelFile" $
    it "is the module's path under a source directory" $
      moduleNameRelFile (ModuleName "Example.Lib") `shouldBe` Right [relfile|Example/Lib.hs|]

  describe "moduleNameOfRelFile" $ do
    it "is the inverse of moduleNameRelFile" $
      forAllValid $ \m ->
        (moduleNameRelFile m >>= maybe (Left "no module") Right . moduleNameOfRelFile) `shouldBe` Right m
    it "ignores a file that is not a Haskell module" $
      moduleNameOfRelFile [relfile|Example/README.md|] `shouldBe` Nothing

  describe "parseDependencyMakefile" $ do
    it "reads what ghc -M writes" $
      parseDependencyMakefile
        ( T.unlines
            [ "# DO NOT DELETE: Beginning of Haskell dependencies",
              "build/Example/ExceptionLib.o : src/lib/Example/ExceptionLib.hs",
              "build/Example/Gen.o : src/test/Example/Gen.hs",
              "build/Example/ExceptionLibSpec.o : src/test/Example/ExceptionLibSpec.hs",
              "build/Example/ExceptionLibSpec.o : build/Example/Gen.hi",
              "build/Example/ExceptionLibSpec.o : build/Example/ExceptionLib.hi",
              "build/Example/UntestedLib.o : src/lib/Example/UntestedLib.hs",
              "# DO NOT DELETE: End of Haskell dependencies"
            ]
        )
        `shouldBe` Right
          ( ModuleGraph
              ( Map.fromList
                  [ ( ModuleName "Example.ExceptionLib",
                      ModuleNode
                        { moduleNodeFiles = Set.fromList [SourceFile LibrarySide [relfile|Example/ExceptionLib.hs|]],
                          moduleNodeImports = Set.empty
                        }
                    ),
                    ( ModuleName "Example.Gen",
                      ModuleNode
                        { moduleNodeFiles = Set.fromList [SourceFile TestSide [relfile|Example/Gen.hs|]],
                          moduleNodeImports = Set.empty
                        }
                    ),
                    ( ModuleName "Example.ExceptionLibSpec",
                      ModuleNode
                        { moduleNodeFiles = Set.fromList [SourceFile TestSide [relfile|Example/ExceptionLibSpec.hs|]],
                          moduleNodeImports = Set.fromList [ModuleName "Example.Gen", ModuleName "Example.ExceptionLib"]
                        }
                    ),
                    ( ModuleName "Example.UntestedLib",
                      ModuleNode
                        { moduleNodeFiles = Set.fromList [SourceFile LibrarySide [relfile|Example/UntestedLib.hs|]],
                          moduleNodeImports = Set.empty
                        }
                    )
                  ]
              )
          )

    it "reads a module with a boot file, and an import of it through the boot file" $
      parseDependencyMakefile
        ( T.unlines
            [ "build/A.o-boot : src/lib/A.hs-boot",
              "build/A.o : src/lib/A.hs",
              "build/A.o : build/B.hi",
              "build/B.o : src/lib/B.hs",
              "build/B.o : build/A.hi-boot"
            ]
        )
        `shouldBe` Right
          ( ModuleGraph
              ( Map.fromList
                  [ ( ModuleName "A",
                      ModuleNode
                        { moduleNodeFiles = Set.fromList [SourceFile LibrarySide [relfile|A.hs-boot|], SourceFile LibrarySide [relfile|A.hs|]],
                          moduleNodeImports = Set.fromList [ModuleName "B"]
                        }
                    ),
                    ( ModuleName "B",
                      ModuleNode
                        { moduleNodeFiles = Set.fromList [SourceFile LibrarySide [relfile|B.hs|]],
                          moduleNodeImports = Set.fromList [ModuleName "A"]
                        }
                    )
                  ]
              )
          )

    it "rejects a dependency outside of the source tree" $
      parseDependencyMakefile "build/A.o : /elsewhere/A.hs\n"
        `shouldBe` Left "Not a source file of the source tree: \"/elsewhere/A.hs\""

    it "rejects a line that is not a rule" $
      parseDependencyMakefile "build/A.o src/lib/A.hs\n"
        `shouldBe` Left "Not a dependency rule: \"build/A.o src/lib/A.hs\""

  describe "combineDependencyGraphs" $ do
    let libraryNode imports =
          ModuleNode
            { moduleNodeFiles = Set.singleton (SourceFile LibrarySide [relfile|src/A.hs|]),
              moduleNodeImports = Set.fromList (map ModuleName imports)
            }
        testNode =
          ModuleNode
            { moduleNodeFiles = Set.singleton (SourceFile TestSide [relfile|test/ASpec.hs|]),
              moduleNodeImports = Set.singleton (ModuleName "A")
            }
        ownsSide side _ node = all ((== side) . sourceFileSide) (moduleNodeFiles node)
    it "takes each module from the run of the component it belongs to, whatever other runs found for it" $
      combineDependencyGraphs
        [ (ownsSide LibrarySide, ModuleGraph (Map.fromList [(ModuleName "A", libraryNode ["B"])])),
          ( ownsSide TestSide,
            ModuleGraph
              ( Map.fromList
                  [ (ModuleName "A", libraryNode ["C"]),
                    (ModuleName "ASpec", testNode)
                  ]
              )
          )
        ]
        `shouldBe` Right
          ( ModuleGraph
              ( Map.fromList
                  [ (ModuleName "A", libraryNode ["B"]),
                    (ModuleName "ASpec", testNode)
                  ]
              )
          )
    it "fails when a module belongs to no component" $
      combineDependencyGraphs
        [(ownsSide LibrarySide, ModuleGraph (Map.fromList [(ModuleName "ASpec", testNode)]))]
        `shouldBe` Left "Module \"ASpec\" belongs to no component."
    it "fails when a module belongs to two components" $
      combineDependencyGraphs
        [ (ownsSide LibrarySide, ModuleGraph (Map.fromList [(ModuleName "A", libraryNode [])])),
          (\_ _ -> True, ModuleGraph (Map.fromList [(ModuleName "A", libraryNode [])]))
        ]
        `shouldBe` Left "Module \"A\" belongs to more than one component."

  describe "moduleClosure" $ do
    it "contains its roots" $
      forAllValid $ \graph ->
        forAllValid $ \roots ->
          moduleClosure graph roots `shouldSatisfy` Set.isSubsetOf roots
    it "contains everything its modules import" $
      forAllValid $ \graph ->
        forAllValid $ \roots ->
          let closure = moduleClosure graph roots
           in Set.unions [moduleNodeImports n | (m, n) <- Map.toList (moduleGraphNodes graph), Set.member m closure]
                `shouldSatisfy` (`Set.isSubsetOf` closure)
    it "contains only its roots and what they import" $
      forAllValid $ \graph ->
        forAllValid $ \roots ->
          let closure = moduleClosure graph roots
              imported = Set.unions [moduleNodeImports n | (m, n) <- Map.toList (moduleGraphNodes graph), Set.member m closure]
           in closure `shouldBe` Set.union roots imported
    it "is idempotent" $
      forAllValid $ \graph ->
        forAllValid $ \roots ->
          let closure = moduleClosure graph roots
           in moduleClosure graph closure `shouldBe` closure
    it "follows imports transitively" $
      let node imports =
            ModuleNode
              { moduleNodeFiles = Set.empty,
                moduleNodeImports = Set.fromList (map ModuleName imports)
              }
          graph =
            ModuleGraph
              ( Map.fromList
                  [ (ModuleName "A", node ["B"]),
                    (ModuleName "B", node ["C"]),
                    (ModuleName "C", node []),
                    (ModuleName "D", node ["A"])
                  ]
              )
       in moduleClosure graph (Set.singleton (ModuleName "A"))
            `shouldBe` Set.fromList (map ModuleName ["A", "B", "C"])
