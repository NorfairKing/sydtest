{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.Syd.Mutation.Driver.UnitIdSpec (spec) where

import qualified Control.Exception as Exception
import qualified Data.ByteString as SB
import Distribution.InstalledPackageInfo
  ( InstalledPackageInfo (..),
    emptyInstalledPackageInfo,
    showInstalledPackageInfo,
  )
import Distribution.Types.PackageId (PackageIdentifier (..))
import Distribution.Types.PackageName (mkPackageName)
import Distribution.Types.UnitId (mkUnitId)
import Distribution.Version (mkVersion)
import Path
import Path.IO (copyFile, resolveFile', withSystemTempDir)
import System.IO.Error (isDoesNotExistError)
import Test.QuickCheck (elements, forAll, listOf1)
import Test.Syd
import Test.Syd.Mutation.Driver.UnitId (UnitIdLookupError (..), readUnitId)

spec :: Spec
spec = describe "readUnitId" $ do
  it "reads the unit id of the library that the Haskell builder registers" $
    withSystemTempDir "unit-id-registered" $ \dir -> do
      conf <- resolveFile' "test_resources/package-db/sydtest-mutation-example-cross-0.0.0.0-GTuEBjHhiwEHdlxCV3GKQq.conf"
      copyFile conf (dir </> filename conf)
      unitId <- readUnitId dir
      unitId `shouldBe` mkUnitId "sydtest-mutation-example-cross-0.0.0.0-GTuEBjHhiwEHdlxCV3GKQq"

  it "reads back the unit id of a registration that Cabal writes" $
    forAll (listOf1 (elements (['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ "-_.+"))) $ \unitIdString ->
      withSystemTempDir "unit-id-roundtrip" $ \dir -> do
        let info =
              emptyInstalledPackageInfo
                { sourcePackageId =
                    PackageIdentifier
                      { pkgName = mkPackageName "pkg",
                        pkgVersion = mkVersion [0, 1]
                      },
                  installedUnitId = mkUnitId unitIdString
                }
        writeFile (fromAbsFile (dir </> [relfile|pkg-0.1.conf|])) (showInstalledPackageInfo info)
        unitId <- readUnitId dir
        unitId `shouldBe` mkUnitId unitIdString

  it "ignores files other than registrations" $
    withSystemTempDir "unit-id-cache" $ \dir -> do
      conf <- resolveFile' "test_resources/package-db/sydtest-mutation-example-cross-0.0.0.0-GTuEBjHhiwEHdlxCV3GKQq.conf"
      copyFile conf (dir </> filename conf)
      SB.writeFile (fromAbsFile (dir </> [relfile|package.cache|])) "not a registration"
      unitId <- readUnitId dir
      unitId `shouldBe` mkUnitId "sydtest-mutation-example-cross-0.0.0.0-GTuEBjHhiwEHdlxCV3GKQq"

  it "throws NoRegisteredLibrary when the package database registers nothing" $
    withSystemTempDir "unit-id-empty" $ \dir -> do
      result <- Exception.try (readUnitId dir)
      case result of
        Left (NoRegisteredLibrary d) -> d `shouldBe` dir
        Left e -> expectationFailure ("wrong error: " ++ show e)
        Right unitId -> expectationFailure ("expected NoRegisteredLibrary, got " ++ show unitId)

  it "throws MultipleRegisteredLibraries when the package database registers more than one library, as for a package with an internal library" $
    withSystemTempDir "unit-id-internal-library" $ \dir -> do
      SB.writeFile (fromAbsFile (dir </> [relfile|pkg-0.1-abc.conf|])) "name: pkg\nversion: 0.1\nid: pkg-0.1-abc\n"
      SB.writeFile (fromAbsFile (dir </> [relfile|pkg-0.1-abc-internal.conf|])) "name: pkg\nversion: 0.1\nid: pkg-0.1-abc-internal\nlib-name: internal\n"
      result <- Exception.try (readUnitId dir)
      case result of
        Left (MultipleRegisteredLibraries d confs) -> do
          d `shouldBe` dir
          confs `shouldBe` [[relfile|pkg-0.1-abc-internal.conf|], [relfile|pkg-0.1-abc.conf|]]
        Left e -> expectationFailure ("wrong error: " ++ show e)
        Right unitId -> expectationFailure ("expected MultipleRegisteredLibraries, got " ++ show unitId)

  it "throws UnparseableRegistration when the registration cannot be parsed" $
    withSystemTempDir "unit-id-unparseable" $ \dir -> do
      SB.writeFile (fromAbsFile (dir </> [relfile|pkg.conf|])) "id: {\n"
      result <- Exception.try (readUnitId dir)
      case result of
        Left (UnparseableRegistration f _) -> f `shouldBe` dir </> [relfile|pkg.conf|]
        Left e -> expectationFailure ("wrong error: " ++ show e)
        Right unitId -> expectationFailure ("expected UnparseableRegistration, got " ++ show unitId)

  it "throws when the package database does not exist" $
    withSystemTempDir "unit-id-missing" $ \dir -> do
      let missing = dir </> [reldir|lib/package.conf.d|]
      readUnitId missing `shouldThrow` isDoesNotExistError
