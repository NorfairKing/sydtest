{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The RTS options the driver starts its coverage and mutation children
-- with.
module Test.Syd.Mutation.Driver.ChildRts
  ( acceptedChildRtsFlags,
    childCapabilitiesRtsFlags,
    withChildRtsFlags,
  )
where

import qualified Data.ByteString.Lazy as LB
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8Lenient)
import Path
import System.Exit (ExitCode (..))
import System.IO (stderr)
import System.Process.Typed (proc, readProcess, setWorkingDir)
import Test.Syd.Mutation.Driver.OptParse (ChildCapabilities (..))
import Text.Colour (TerminalCapabilities (..), chunk, fore, hPutChunksUtf8With, unlinesChunks, yellow)

-- | The capability flags to start a suite's children with, before
-- 'acceptedChildRtsFlags' has found which of them the suite accepts.
--
-- Given on the command line rather than through @GHCRTS@, which every Haskell
-- program a test starts would inherit, and which a program linked with
-- @-rtsopts=none@ only warns about.
childCapabilitiesRtsFlags :: ChildCapabilities -> [String]
childCapabilitiesRtsFlags = \case
  ChildCapabilitiesAsLinked -> []
  ChildCapabilities n -> ["-N" ++ show n]

-- | Append RTS flags to a child's arguments.
withChildRtsFlags :: [String] -> [String] -> [String]
withChildRtsFlags rtsFlags args = case rtsFlags of
  [] -> args
  _ -> args ++ ["+RTS"] ++ rtsFlags ++ ["-RTS"]

-- | The RTS flags, of those requested, that a suite's children can be started
-- with.
--
-- A suite that refuses one of them exits with a failure before running any
-- test, so starting each of its children with it would score every mutation
-- as killed.
-- Which flags a suite refuses depends on how it was linked: with
-- @-rtsopts=none@ it refuses all of them, with GHC's default
-- @-rtsopts=some@ it refuses @-M@ but accepts @-N@, and without @-threaded@
-- it refuses @-N@ but accepts @-M@ if RTS options are enabled.
--
-- So the suite is started once with all of them, by listing its tests, and
-- only when that fails once with each of them on its own, so that it keeps
-- every flag it accepts.
acceptedChildRtsFlags ::
  -- | Suite name, for the warning.
  Text ->
  -- | The directory its children run in, if not the current one.
  Maybe (Path Abs Dir) ->
  Path Abs File ->
  [String] ->
  IO [String]
acceptedChildRtsFlags suiteName mWorkingDir exe = \case
  [] -> pure []
  [rtsFlag] -> keepIfAccepted rtsFlag
  rtsFlags -> do
    (ec, _) <- startWith rtsFlags
    case ec of
      ExitSuccess -> pure rtsFlags
      ExitFailure _ -> concat <$> mapM keepIfAccepted rtsFlags
  where
    startWith :: [String] -> IO (ExitCode, LB.ByteString)
    startWith rtsFlags = do
      let probe =
            maybe id (setWorkingDir . fromAbsDir) mWorkingDir $
              proc (fromAbsFile exe) (withChildRtsFlags rtsFlags ["--mutation-coverage-list"])
      (ec, _, err) <- readProcess probe
      pure (ec, err)

    keepIfAccepted :: String -> IO [String]
    keepIfAccepted rtsFlag = do
      (ec, err) <- startWith [rtsFlag]
      case ec of
        ExitSuccess -> pure [rtsFlag]
        ExitFailure code -> do
          let refusal =
                unwords
                  [ "suite",
                    T.unpack suiteName,
                    "exited with code",
                    show code,
                    "when started with",
                    unwords (withChildRtsFlags [rtsFlag] []) ++ ","
                  ]
              consequence = unwords ["  so its children start without", rtsFlag ++ "."]
              firstErrorLine = take 1 (T.lines (decodeUtf8Lenient (LB.toStrict err)))
          hPutChunksUtf8With With8BitColours stderr $
            unlinesChunks $
              [ [fore yellow (chunk "warning: "), chunk (T.pack refusal)],
                [chunk (T.pack consequence)]
              ]
                ++ map (\line -> [chunk "  ", chunk line]) firstErrorLine
          pure []
