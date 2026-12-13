-- | The steer driver, the impure shell around "Steer.CommandLine" (E3c):
--
-- > steer run dir/hello.stoat
--
-- runs stoatc on the file (stoatc writes dir/hello.c and calls the C
-- compiler), then runs ./dir/hello. Silent on success: only the program's
-- own output appears. stoatc is $STOATC if set, else stoatc from PATH
-- (decisions S019).
module Main
  ( main
  ) where

import Control.Exception (IOException, try)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.IO (hPutStrLn, stderr)
import System.IO.Error (ioeGetErrorString)
import System.Process (rawSystem)

import Steer.CommandLine (Command (..), programPath, readCommand)

-- | Entry point: reads the command line and acts on it. Help goes to stdout
-- with exit code 0; a bad command line prints the same usage to stderr and
-- exits with 1.
main :: IO ()
main = do
  arguments <- getArgs
  case readCommand arguments of
    RunFile sourceFile -> compileAndRun sourceFile
    ShowHelp -> putStrLn usage
    BadUsage -> do
      hPutStrLn stderr usage
      exitFailure

-- | The usage line, shown by @-h@/@--help@ (stdout) and after a bad command
-- line (stderr). One line in v0: run is the only command.
usage :: String
usage = "usage: steer run <file>.stoat"

-- | Compiles the source file with stoatc, then runs the program it built.
-- If stoatc fails (a Stoat diagnostic or a C compiler error, both already
-- printed by stoatc), stops with "could not compile" and exit code 1 without
-- running anything. Otherwise exits with the program's own exit code.
compileAndRun :: FilePath -> IO ()
compileAndRun sourceFile = do
  stoatc <- stoatcCommand
  compileResult <- runExecutable stoatc [sourceFile]
  case compileResult of
    ExitSuccess -> do
      programResult <- runExecutable (programPath sourceFile) []
      exitWith programResult
    ExitFailure _ -> failWith ("could not compile " ++ sourceFile)

-- | The stoatc to run: the path in $STOATC if it is set (the golden tests
-- set it with cabal list-bin), else "stoatc", found on PATH (the dev
-- symlink). Decisions S018 Tests and S019.
stoatcCommand :: IO FilePath
stoatcCommand = do
  override <- lookupEnv "STOATC"
  case override of
    Just path -> pure path
    Nothing   -> pure "stoatc"

-- | Runs an executable with its arguments and waits for it; its stdin,
-- stdout and stderr are the terminal's. Returns its exit code. Stops with
-- "cannot run" if it cannot be started (not found, not executable).
runExecutable :: FilePath -> [String] -> IO ExitCode
runExecutable executable executableArguments = do
  result <- try (rawSystem executable executableArguments) :: IO (Either IOException ExitCode)
  case result of
    Right exitCode -> pure exitCode
    Left problem   -> failWith ("cannot run " ++ executable ++ ": " ++ ioeGetErrorString problem)

-- | Stops steer with its own error: prints "steer: error: <message>" to
-- stderr and exits with code 1.
failWith :: String -> IO a
failWith message = do
  hPutStrLn stderr ("steer: error: " ++ message)
  exitFailure
