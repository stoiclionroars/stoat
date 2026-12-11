-- | The stoatc driver, the impure shell around the pure phases (E3c): reads
-- a @.stoat@ file, compiles it to C with 'compileSource' and calls gcc.
--
-- > stoatc dir/hello.stoat
--
-- writes @dir/hello.c@ and builds @dir/hello@, without running it (running
-- belongs to steer). Paths are taken relative to the project root, where
-- stoatc is run (decisions S018).
module Main
  ( main
  ) where

import Control.Exception (IOException, try)
import System.Environment (getArgs)
import System.Exit (ExitCode, exitFailure, exitWith)
import System.FilePath (dropExtension, replaceExtension, takeExtension)
import System.IO (hPutStrLn, readFile', stderr)
import System.IO.Error (ioeGetErrorString)
import System.Process (rawSystem)

import Stoat.CodeGen (genProgram)
import Stoat.CPrint (printCFile)
import Stoat.Diagnostic (Diagnostic, renderDiagnostic)
import Stoat.Lexer (lexStoat)
import Stoat.Parser (parseProgram)

-- | Entry point: @stoatc <file>.stoat@, run from the project root. Any other
-- command line prints the usage line to stderr and exits with code 1.
main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    [sourceFile] | takeExtension sourceFile == ".stoat" -> compileFile sourceFile
    _ -> do
      hPutStrLn stderr "usage: stoatc <file>.stoat"
      exitFailure

-- | Compiles one @.stoat@ file: reads it, runs 'compileSource', writes the C
-- next to it (@file.c@) and calls gcc to build the binary (@file@). Exits
-- with 1 after a Stoat diagnostic or an unreadable file (gcc is not called),
-- otherwise with gcc's own exit code. Does not run the binary (decisions S018).
compileFile :: FilePath -> IO ()
compileFile sourceFile = do
  source <- readSource sourceFile
  case compileSource sourceFile source of
    Left diagnostic -> do
      hPutStrLn stderr (renderDiagnostic sourceFile diagnostic)
      exitFailure
    Right cText -> do
      writeFile cFile cText
      exitCode <- runGcc cFile binaryFile
      exitWith exitCode
  where
    cFile      = replaceExtension sourceFile "c"
    binaryFile = dropExtension sourceFile

-- | The whole pure pipeline, without IO: lexer, parser, code generator, C
-- printer. Returns the C text, or the first diagnostic of the lexer or the
-- parser (v0 stops at the first error). @sourceFile@ is only written into
-- the @#line@ directives. Golden tests (P8) will call this directly.
compileSource :: FilePath -> String -> Either Diagnostic String
compileSource sourceFile source = do
  tokens  <- lexStoat source
  program <- parseProgram tokens
  pure (printCFile sourceFile (genProgram program))

-- | Reads the whole source file at once (strict, so every read error happens
-- here). Stops with "cannot read" if the file is missing or unreadable.
readSource :: FilePath -> IO String
readSource sourceFile = do
  result <- try (readFile' sourceFile) :: IO (Either IOException String)
  case result of
    Right source -> pure source
    Left problem -> failWith ("cannot read " ++ sourceFile ++ ": " ++ ioeGetErrorString problem)

-- | Runs gcc on the C file to build the binary, with the flags of decisions
-- S018; gcc's own messages go straight to the terminal. Returns gcc's exit
-- code. Stops with "cannot run gcc" if gcc cannot be started.
runGcc :: FilePath -> FilePath -> IO ExitCode
runGcc cFile binaryFile = do
  result <- try (rawSystem "gcc" gccArguments) :: IO (Either IOException ExitCode)
  case result of
    Right exitCode -> pure exitCode
    Left problem   -> failWith ("cannot run gcc: " ++ ioeGetErrorString problem)
  where
    gccArguments = ["-std=c23", "-Wall", "-Wformat", "-o", binaryFile, cFile]

-- | Stops stoatc with an error that has no source position: prints
-- "stoatc: error: <message>" to stderr and exits with code 1.
failWith :: String -> IO a
failWith message = do
  hPutStrLn stderr ("stoatc: error: " ++ message)
  exitFailure
