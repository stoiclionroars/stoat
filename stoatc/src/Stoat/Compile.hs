-- | The whole pure compiler pipeline in one function, shared by the stoatc
-- driver and the tests: Stoat source text in, C text or the first
-- diagnostic out. No IO here (E3c).
module Stoat.Compile
  ( compileSource
  ) where

import Stoat.Check (checkProgram)
import Stoat.CodeGen (genProgram)
import Stoat.CPrint (printCFile)
import Stoat.Diagnostic (Diagnostic)
import Stoat.Lexer (lexStoat)
import Stoat.Parser (parseProgram)

-- | The whole pure pipeline, without IO: lexer, parser, Check, code
-- generator, C printer. Returns the C text, or the first diagnostic of the
-- lexer, the parser or Check (v0 stops at the first error). @sourceFile@ is
-- only written into the @#line@ directives.
compileSource :: FilePath -> String -> Either Diagnostic String
compileSource sourceFile source = do
  tokens  <- lexStoat source
  program <- parseProgram tokens
  checkProgram program
  pure (printCFile sourceFile (genProgram program))
