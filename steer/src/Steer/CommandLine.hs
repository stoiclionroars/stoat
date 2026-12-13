-- | The pure core of steer (E3c): reads the command line into a 'Command'
-- and computes the path of the program that stoatc builds. No IO here; the
-- shell (app/Main.hs) acts on the result.
module Steer.CommandLine
  ( Command (..)
  , readCommand
  , programPath
  ) where

import System.FilePath (dropExtension, normalise, takeExtension, (</>))

-- | What steer was asked to do.
data Command
  = RunFile FilePath  -- ^ @steer run <file>.stoat@: compile with stoatc, then run
  | ShowHelp          -- ^ @-h@ or @--help@: usage on stdout, exit 0
  | BadUsage          -- ^ anything else: usage on stderr, exit 1
  deriving (Eq, Show)

-- | Reads steer's arguments. Only @run@ with exactly one @.stoat@ file runs
-- anything; the extension rule is the same as stoatc's (the binary from
-- 'dropExtension' could overwrite the source). Any other command line is
-- 'BadUsage'.
readCommand :: [String] -> Command
readCommand arguments =
  case arguments of
    ["run", sourceFile] | takeExtension sourceFile == ".stoat" -> RunFile sourceFile
    ["-h"]     -> ShowHelp
    ["--help"] -> ShowHelp
    _          -> BadUsage

-- | The path of the program that stoatc builds from a source file, ready to
-- run: the source path without its extension, with @./@ in front of a
-- relative path so that the system runs that file instead of searching PATH.
-- A leading @./@ is normalised away first, so the result never starts with
-- @././@; an absolute path is kept as it is.
programPath :: FilePath -> FilePath
programPath sourceFile = "." </> normalise (dropExtension sourceFile)
