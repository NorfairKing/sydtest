{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The import graph of a source tree, as GHC's own dependency analysis
-- (@ghc -M@) reports it, and the import closures it implies.
--
-- The source tree is laid out under one root, with the library's modules
-- under one side directory and the tests' modules under another, so that a
-- module's side can be read off the file GHC found it in.
module Test.Syd.Mutation.Driver.ModuleGraph
  ( ModuleName (..),
    parseModuleName,
    moduleNameRelFile,
    moduleNameOfRelFile,
    SourceSide (..),
    sourceSideDir,
    SourceFile (..),
    sourceFileUnderRoot,
    ModuleGraph (..),
    ModuleNode (..),
    ghcDependArgs,
    combineDependencyGraphs,
    sourceRootDir,
    parseDependencyMakefile,
    moduleClosure,
    closureFiles,
    isLibraryModule,
    libraryModules,
  )
where

import Data.Char (isAlphaNum, isUpper)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Path

-- | A Haskell module name, such as @Example.Lib@.
newtype ModuleName = ModuleName {moduleNameText :: Text}
  deriving (Show, Eq, Ord, Generic)

-- | Accepts a dot-separated sequence of components that each start with an
-- upper-case letter and continue with letters, digits, underscores or primes,
-- which is what GHC accepts as a hierarchical module name.
parseModuleName :: Text -> Either String ModuleName
parseModuleName t =
  let validComponent c = case T.uncons c of
        Just (h, rest) -> isUpper h && T.all (\x -> isAlphaNum x || x == '_' || x == '\'') rest
        Nothing -> False
   in if all validComponent (T.splitOn "." t)
        then Right (ModuleName t)
        else Left (unwords ["Not a module name:", show t])

-- | Where GHC looks for a module's source, relative to a source directory.
moduleNameRelFile :: ModuleName -> Either String (Path Rel File)
moduleNameRelFile (ModuleName t) =
  case parseRelFile (T.unpack (T.intercalate "/" (T.splitOn "." t)) ++ ".hs") of
    Nothing -> Left (unwords ["No source file path for module", show t])
    Just f -> Right f

-- | The module a @.hs@ file under a source directory holds, if its path is a
-- module name.
moduleNameOfRelFile :: Path Rel File -> Maybe ModuleName
moduleNameOfRelFile f = do
  withoutExtension <- T.stripSuffix ".hs" (T.pack (fromRelFile f))
  either (const Nothing) Just (parseModuleName (T.replace "/" "." withoutExtension))

-- | Which of the two source trees a file is in.
data SourceSide
  = -- | The library under test: its modules are instrumented.
    LibrarySide
  | -- | The test suite and the test package's own library: left alone.
    TestSide
  deriving (Show, Eq, Ord, Generic)

sourceSideDir :: SourceSide -> Path Rel Dir
sourceSideDir = \case
  LibrarySide -> [reldir|lib|]
  TestSide -> [reldir|test|]

-- | A source file, by the side it is on and its path within that side.
data SourceFile = SourceFile
  { sourceFileSide :: !SourceSide,
    sourceFilePath :: !(Path Rel File)
  }
  deriving (Show, Eq, Ord, Generic)

-- | Where a source file is, relative to the root of the source tree.
sourceFileUnderRoot :: SourceFile -> Path Rel File
sourceFileUnderRoot (SourceFile side path) = sourceSideDir side </> path

-- | Every module GHC found, with what it found for it.
newtype ModuleGraph = ModuleGraph
  { moduleGraphNodes :: Map ModuleName ModuleNode
  }
  deriving (Show, Eq, Generic)

data ModuleNode = ModuleNode
  { -- | The module's source file, and its @.hs-boot@ file if it has one.
    moduleNodeFiles :: !(Set SourceFile),
    -- | The modules of the source tree that it imports, including through a
    -- @{-# SOURCE #-}@ import.
    moduleNodeImports :: !(Set ModuleName)
  }
  deriving (Show, Eq, Generic)

mergeModuleNodes :: ModuleNode -> ModuleNode -> ModuleNode
mergeModuleNodes (ModuleNode f1 i1) (ModuleNode f2 i2) = ModuleNode (Set.union f1 f2) (Set.union i1 i2)

-- | The source tree's root, relative to the directory GHC runs in.
sourceRootDir :: Path Rel Dir
sourceRootDir = [reldir|src|]

-- | Where GHC would put build products, relative to the directory it runs in.
-- @ghc -M@ names a module's interface file under it, which is how its output
-- says that one module imports another.
dependencyOutputDir :: Path Rel Dir
dependencyOutputDir = [reldir|build|]

-- | The arguments that make GHC, run in the directory that holds
-- 'sourceRootDir', write the dependencies of the given modules to the given
-- makefile in the form 'parseDependencyMakefile' reads.
--
-- The flags are those of the component the modules belong to, so that GHC
-- reads their imports as it will when it compiles them.
-- The source directories are relative to 'sourceRootDir', and GHC looks for
-- a module in them in the given order.
ghcDependArgs :: FilePath -> [String] -> [Path Rel Dir] -> [ModuleName] -> [String]
ghcDependArgs makefile flags sourceDirs roots =
  [ "-M",
    "-dep-makefile",
    makefile,
    "-outputdir",
    fromRelDir dependencyOutputDir
  ]
    ++ flags
    ++ map (\d -> "-i" ++ fromRelDir (sourceRootDir </> d)) sourceDirs
    ++ map (T.unpack . moduleNameText) roots

-- | Read the makefile that 'ghcDependArgs' has GHC write.
--
-- Each rule says that a module's object file depends either on a source
-- file, which is that module's own, or on another module's interface file,
-- which means that it imports that module.
parseDependencyMakefile :: Text -> Either String ModuleGraph
parseDependencyMakefile contents =
  let rules = filter (\l -> not (T.null (T.strip l)) && not ("#" `T.isPrefixOf` l)) (T.lines contents)
   in ModuleGraph . Map.fromListWith mergeModuleNodes <$> mapM parseRule rules

parseRule :: Text -> Either String (ModuleName, ModuleNode)
parseRule rule = case T.splitOn " : " rule of
  [target, dependency] -> do
    m <- moduleOfBuildProduct target
    node <- case moduleOfBuildProduct dependency of
      Right imported -> Right (ModuleNode Set.empty (Set.singleton imported))
      Left _ -> (\f -> ModuleNode (Set.singleton f) Set.empty) <$> parseSourceFile dependency
    pure (m, node)
  _ -> Left (unwords ["Not a dependency rule:", show rule])

-- | The module an object or interface file under 'dependencyOutputDir' is
-- for, whatever its extension (@.o@, @.hi@, @.o-boot@, @.hi-boot@, ...).
moduleOfBuildProduct :: Text -> Either String ModuleName
moduleOfBuildProduct t =
  case T.stripPrefix (T.pack (fromRelDir dependencyOutputDir)) t of
    Nothing -> Left (unwords ["Not a build product:", show t])
    Just rest ->
      let components = T.splitOn "/" rest
       in case NE.nonEmpty components of
            Nothing -> Left (unwords ["Not a build product:", show t])
            Just cs ->
              let lastComponent = T.takeWhile (/= '.') (NE.last cs)
               in parseModuleName (T.intercalate "." (NE.init cs ++ [lastComponent]))

parseSourceFile :: Text -> Either String SourceFile
parseSourceFile t =
  let underSide side = do
        rest <- T.stripPrefix (T.pack (fromRelDir (sourceRootDir </> sourceSideDir side))) t
        SourceFile side <$> parseRelFile (T.unpack rest)
   in case (underSide LibrarySide, underSide TestSide) of
        (Just f, _) -> Right f
        (Nothing, Just f) -> Right f
        (Nothing, Nothing) -> Left (unwords ["Not a source file of the source tree:", show t])

-- | Combine what several runs of @ghc -M@ found.
--
-- Each run reads the modules it reaches with the flags of one component, so
-- it is right about that component's modules, which the predicate given with
-- it picks out, and about which module each of their imports names.
-- It also reads the modules of the components they import from, because GHC
-- follows every import it can find, but with the wrong flags: a module that
-- needs its own component's C preprocessor options, for example, can import
-- something else under another component's flags.
-- So every module comes from the run of its own component, and what other
-- runs found for it is ignored.
combineDependencyGraphs :: [(ModuleName -> ModuleNode -> Bool, ModuleGraph)] -> Either String ModuleGraph
combineDependencyGraphs runs = do
  let owned =
        Map.fromListWith
          (++)
          [ (m, [node])
          | (owns, ModuleGraph nodes) <- runs,
            (m, node) <- Map.toList nodes,
            owns m node
          ]
  authoritative <-
    Map.traverseWithKey
      ( \m -> \case
          [node] -> Right node
          _ -> Left (unwords ["Module", show (moduleNameText m), "belongs to more than one component."])
      )
      owned
  let unowned =
        [ m
        | (_, ModuleGraph nodes) <- runs,
          m <- Map.keys nodes,
          not (Map.member m authoritative)
        ]
  case unowned of
    [] -> Right (ModuleGraph authoritative)
    m : _ -> Left (unwords ["Module", show (moduleNameText m), "belongs to no component."])

-- | The given modules and every module of the graph that they import,
-- directly or not.
moduleClosure :: ModuleGraph -> Set ModuleName -> Set ModuleName
moduleClosure (ModuleGraph nodes) roots =
  let go :: Set ModuleName -> [ModuleName] -> Set ModuleName
      go seen = \case
        [] -> seen
        m : todo
          | Set.member m seen -> go seen todo
          | otherwise ->
              go
                (Set.insert m seen)
                (maybe [] (Set.toList . moduleNodeImports) (Map.lookup m nodes) ++ todo)
   in go Set.empty (Set.toList roots)

-- | The source files of the given modules.
closureFiles :: ModuleGraph -> Set ModuleName -> Set SourceFile
closureFiles (ModuleGraph nodes) modules =
  Set.unions [moduleNodeFiles node | m <- Set.toList modules, Just node <- [Map.lookup m nodes]]

isLibraryModule :: ModuleGraph -> ModuleName -> Bool
isLibraryModule (ModuleGraph nodes) m =
  case Map.lookup m nodes of
    Nothing -> False
    Just node -> any ((== LibrarySide) . sourceFileSide) (moduleNodeFiles node)

libraryModules :: ModuleGraph -> Set ModuleName
libraryModules graph = Set.filter (isLibraryModule graph) (Map.keysSet (moduleGraphNodes graph))
