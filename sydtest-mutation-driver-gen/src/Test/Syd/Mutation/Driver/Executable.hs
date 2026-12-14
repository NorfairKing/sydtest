-- | Stand-in suite executables for tests that run the driver's phases.
module Test.Syd.Mutation.Driver.Executable (writeExecutableFile) where

import Control.Exception (bracket)
import Path
import System.IO (hClose, hPutStr)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), defaultFileFlags, fdToHandle, openFd)

-- | Write an executable file with the given contents.
--
-- The file is opened close-on-exec, which 'writeFile' does not do.
-- Tests run in parallel, and a child that another test starts while this file
-- is open for writing would otherwise keep it open, so that executing the file
-- fails with "resource busy" (ETXTBSY) for as long as that child lives.
writeExecutableFile :: Path Abs File -> String -> IO ()
writeExecutableFile file contents = do
  let open =
        openFd
          (fromAbsFile file)
          WriteOnly
          defaultFileFlags
            { creat = Just 0o755,
              trunc = True,
              cloexec = True
            }
  bracket (open >>= fdToHandle) hClose $ \h -> hPutStr h contents
