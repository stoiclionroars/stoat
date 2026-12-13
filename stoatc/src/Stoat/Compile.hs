-- | The whole pure compiler pipeline in one function, shared by the stoatc
-- driver and the tests: Stoat source text in, C text or the first
-- diagnostic out. No IO here (E3c).
module Stoat.Compile
  ( compileSource
  ) where

import Stoat.Checker (checkProgram)
import Stoat.CodeGenerator (lowerProgram)
import Stoat.CPrinter (printCFile)
import Stoat.Diagnostic (Diagnostic)
import Stoat.Lexer (lexSource)
import Stoat.Parser (parseProgram)

-- | The whole pure pipeline, without IO: lexer, parser, Checker, code
-- generator, C printer. Returns the C text, or the first diagnostic of the
-- lexer, the parser or Checker (v0 stops at the first error). @sourceFile@ is
-- only written into the @#line@ directives.
compileSource :: FilePath -> String -> Either Diagnostic String
compileSource sourceFile source = do
  tokens  <- lexSource source
  program <- parseProgram tokens
  checkProgram program
  pure (printCFile sourceFile (lowerProgram program))
