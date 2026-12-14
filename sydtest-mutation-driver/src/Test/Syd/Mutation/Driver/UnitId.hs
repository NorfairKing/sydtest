-- | Read the unit id of the library an installed Haskell package registers.
--
-- The Nix harness configures a second build of an instrumented library with
-- the unit id of its first build, so that GHC finds the first build's
-- compiled modules up to date.
-- The @unit-id@ subcommand prints it.
module Test.Syd.Mutation.Driver.UnitId
  ( readUnitId,
    runUnitId,
    UnitIdLookupError (..),
  )
where

import Control.Exception (Exception, throwIO)
import qualified Data.ByteString as SB
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Distribution.InstalledPackageInfo
  ( InstalledPackageInfo (..),
    parseInstalledPackageInfo,
  )
import Distribution.Types.UnitId (UnitId, unUnitId)
import Path
import Path.IO (listDirRel)

-- | Thrown by 'readUnitId' when the package database does not name exactly
-- one library.
data UnitIdLookupError
  = -- | The package database registers no library.
    NoRegisteredLibrary !(Path Abs Dir)
  | -- | The package database registers more than one library, as it does
    -- for a package with an internal library, so it does not say which one
    -- is meant.
    MultipleRegisteredLibraries !(Path Abs Dir) ![Path Rel File]
  | -- | A registration file is not one Cabal can parse.
    UnparseableRegistration !(Path Abs File) !(NonEmpty String)
  deriving (Show)

instance Exception UnitIdLookupError

-- | The unit id of the only library registered in a package database
-- directory, such as the @package.conf.d@ that the Haskell builder installs
-- with a package.
--
-- Throws 'UnitIdLookupError' unless there is exactly one, and an 'IOError'
-- when the directory does not exist.
readUnitId :: Path Abs Dir -> IO UnitId
readUnitId packageDb = do
  (_, files) <- listDirRel packageDb
  case sort (filter ((== Just ".conf") . fileExtension) files) of
    [] -> throwIO (NoRegisteredLibrary packageDb)
    [conf] -> do
      let confFile = packageDb </> conf
      contents <- SB.readFile (fromAbsFile confFile)
      case parseInstalledPackageInfo contents of
        Left errs -> throwIO (UnparseableRegistration confFile errs)
        Right (_, info) -> pure (installedUnitId info)
    confs -> throwIO (MultipleRegisteredLibraries packageDb confs)

-- | Top-level entry point for the @unit-id@ subcommand.
runUnitId :: Path Abs Dir -> IO ()
runUnitId packageDb = do
  unitId <- readUnitId packageDb
  putStrLn (unUnitId unitId)
