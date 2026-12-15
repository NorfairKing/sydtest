{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The RTS options the driver starts its coverage and mutation children
-- with.
module Test.Syd.Mutation.Driver.ChildRts
  ( acceptedChildCapabilitiesRtsFlags,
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

-- | The capability flags a suite's children are started with, once
-- 'acceptedChildCapabilitiesRtsFlags' has found that the suite accepts them.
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

-- | The capability flags a suite's children can be started with: the
-- requested ones if the suite starts with them, none otherwise.
--
-- A suite linked with @-rtsopts=none@ refuses every RTS flag on its command
-- line, and one linked without @-threaded@ refuses @-N@.
-- Either exits with a failure before running any test, so starting each of
-- its children that way would score every mutation as killed.
-- Asking the suite once, by listing its tests, tells which it is.
acceptedChildCapabilitiesRtsFlags ::
  ChildCapabilities ->
  -- | Suite name, for the warning.
  Text ->
  -- | The directory its children run in, if not the current one.
  Maybe (Path Abs Dir) ->
  Path Abs File ->
  IO [String]
acceptedChildCapabilitiesRtsFlags childCapabilities suiteName mWorkingDir exe =
  case childCapabilitiesRtsFlags childCapabilities of
    [] -> pure []
    rtsFlags -> do
      let probe =
            maybe id (setWorkingDir . fromAbsDir) mWorkingDir $
              proc (fromAbsFile exe) (withChildRtsFlags rtsFlags ["--mutation-coverage-list"])
      (ec, _, err) <- readProcess probe
      case ec of
        ExitSuccess -> pure rtsFlags
        ExitFailure code -> do
          let refusal =
                unwords
                  [ "suite",
                    T.unpack suiteName,
                    "exited with code",
                    show code,
                    "when started with",
                    unwords (withChildRtsFlags rtsFlags []) ++ ","
                  ]
              firstErrorLine = take 1 (T.lines (decodeUtf8Lenient (LB.toStrict err)))
          hPutChunksUtf8With With8BitColours stderr $
            unlinesChunks $
              [ [fore yellow (chunk "warning: "), chunk (T.pack refusal)],
                [chunk "  so its children start with the RTS options it was linked with."]
              ]
                ++ map (\line -> [chunk "  ", chunk line]) firstErrorLine
          pure []
