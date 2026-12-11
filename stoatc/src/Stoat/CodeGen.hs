-- | Code generator, phase 3 of the M1 pipeline: lowers the Stoat AST
-- ("Stoat.Syntax") to the C AST ("Stoat.CAST"), which "Stoat.CPrint" turns
-- into text. Pure and total: every program that parsed has a C translation.
-- No checker phase yet (M2 adds one before this).
module Stoat.CodeGen
  ( genProgram
  ) where

import qualified Stoat.CAST as C
import Stoat.Diagnostic (Position (..), Span (..))
import Stoat.Syntax (Program (..), Statement (..), StatementKind (..))

-- | Lowers one Stoat statement to one C statement, tagged with the line where
-- the statement starts, for @#line@ (P7). A @print@ becomes a @printf@ call:
-- the user's format, then a separate @"\\n"@ literal that C joins to it
-- (decisions S018), so every print ends its own line.
genStatement :: Statement -> C.CStatement
genStatement statement = C.CStatement
  { sourceLine = statement.span.start.line
  , expression = case statement.kind of
      Print format -> C.Call "printf" [C.StringLiteral [format, "\\n"]]
  }

-- | Lowers a whole program to a C file. Cannot fail: bad programs were already
-- rejected by the parser (and, from M2, by the checker). Headers in a fixed
-- order: @stdio.h@ only if some statement needs it, then @stdlib.h@ always,
-- for the @return EXIT_SUCCESS;@ that the printer writes.
genProgram :: Program -> C.CFile
genProgram program = C.CFile
  { includes = stdioHeader ++ ["stdlib.h"]
  , mainBody = map genStatement program.statements
  }
  where
    usesStdio   = any (\statement -> needsStdio statement.kind) program.statements
    stdioHeader = if usesStdio then ["stdio.h"] else []

-- | Whether the C for this kind of statement calls something from @stdio.h@.
needsStdio :: StatementKind -> Bool
needsStdio kind = case kind of
  Print _ -> True
