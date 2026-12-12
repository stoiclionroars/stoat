-- | Code generator, phase 3 of the pipeline: lowers the Stoat AST
-- ("Stoat.Syntax") to the C AST ("Stoat.CAST"), which "Stoat.CPrint" turns
-- into text. Pure and total: every program that parsed has a C translation.
-- No checker phase yet (M2 adds one before this).
module Stoat.CodeGen
  ( genProgram
  ) where

import Data.List (nub)
import qualified Stoat.CAST as C
import Stoat.Commands (Command (headers, lower), lookupCommand)
import Stoat.Diagnostic (Position (..), Span (..), ice)
import qualified Stoat.Syntax as S

-- | Lowers one Stoat statement to one C statement, tagged with the line where
-- the statement starts, for @#line@ (P7). A command's C comes from its row's
-- template (Stoat.Commands).
genStatement :: S.Statement -> C.CStatement
genStatement statement = C.CStatement
  { sourceLine = statement.span.start.line
  , expression = case statement.kind of
      S.Command call -> (rowFor call).lower call.arguments
  }

-- | Lowers a whole program to a C file. Cannot fail: bad programs were already
-- rejected by the parser. Headers: those of the commands used, each once, in
-- order of first use, then @stdlib.h@ for the @return EXIT_SUCCESS;@ that the
-- printer writes.
genProgram :: S.Program -> C.CFile
genProgram program = C.CFile
  { includes = nub (concatMap headersOf program.statements ++ ["stdlib.h"])
  , mainBody = map genStatement program.statements
  }

-- | The C headers one statement needs.
headersOf :: S.Statement -> [String]
headersOf statement = case statement.kind of
  S.Command call -> (rowFor call).headers

-- | The table row of a call. The parser has already checked that it exists.
rowFor :: S.CommandCall -> Command
rowFor call = case lookupCommand call.sigilKind call.name of
  Just command -> command
  Nothing      -> ice ("rowFor: unknown command '" ++ call.name ++ "' passed the parser")
