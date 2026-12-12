-- | Code generator, phase 3 of the pipeline: lowers the Stoat AST
-- ("Stoat.Syntax") to the C AST ("Stoat.CAST"), which "Stoat.CPrint" turns
-- into text. Pure and total: every program that passed the parser and Check
-- has a C translation.
module Stoat.CodeGen
  ( genProgram
  ) where

import Data.List (nub)
import qualified Stoat.CAST as C
import Stoat.CNames (variableName)
import Stoat.Commands (Command (headers, lower), lookupCommand)
import Stoat.Diagnostic (Position (..), Span (..), ice)
import Stoat.IntegerLiteral (minimumI64)
import qualified Stoat.Syntax as S

-- | Lowers one Stoat statement to one C statement, tagged with the line where
-- the statement starts, for @#line@ (P7). A command's C comes from its row's
-- template (Stoat.Commands); a let becomes a declaration.
genStatement :: S.Statement -> C.CStatement
genStatement statement = C.CStatement
  { sourceLine = statement.span.start.line
  , kind = case statement.kind of
      S.Command call ->
        let row        = rowFor call
            cArguments = map genArgument call.arguments
        in C.ExpressionStatement (row.lower cArguments)
      S.Let binding -> genLet binding
  }

-- | Lowers a let to a C declaration: the type and value come from the
-- literal, the name gets its C prefix (Stoat.CNames).
genLet :: S.LetBinding -> C.CStatementKind
genLet binding = case genLiteral binding.value of
  (declaredType, initialValue) -> C.Declaration declaredType (variableName binding.name.text) initialValue

-- | Lowers one command argument to C; the command's template then arranges
-- the C pieces (Stoat.Commands). A name becomes its prefixed C name
-- (Stoat.CNames); Check has already made sure it is defined.
genArgument :: S.Argument -> C.CExpression
genArgument argument = case argument of
  S.StringArgument text           -> C.StringLiteral [text]
  S.IdentifierArgument identifier -> C.Name (variableName identifier.text)

-- | Lowers a let's literal to its C type and C value. A let never changes,
-- so both types are const: str is @const char *const@ (S017), i64 is
-- @const int64_t@. The smallest i64 is written @INT64_MIN@: C has no
-- negative literals, and @-9223372036854775808@ would be minus applied to a
-- constant too big for int64_t.
genLiteral :: S.Literal -> (String, C.CExpression)
genLiteral literal = case literal of
  S.StringLiteral text -> ("const char *const", C.StringLiteral [text])
  S.IntegerLiteral value ->
    if value == minimumI64
      then ("const int64_t", C.Name "INT64_MIN")
      else ("const int64_t", C.IntegerLiteral value)

-- | Lowers a whole program to a C file. Cannot fail: bad programs were already
-- rejected by the parser and Check. Headers: those of the commands used, each once, in
-- order of first use, then @stdlib.h@ for the @return EXIT_SUCCESS;@ that the
-- printer writes.
genProgram :: S.Program -> C.CFile
genProgram program = C.CFile
  { includes = nub (concatMap headersOf program.statements ++ ["stdlib.h"])
  , mainBody = map genStatement program.statements
  }

-- | The C headers one statement needs: a command's come from its row; an
-- integer let needs stdint.h for int64_t (and INT64_MIN).
headersOf :: S.Statement -> [String]
headersOf statement = case statement.kind of
  S.Command call -> (rowFor call).headers
  S.Let binding  -> case binding.value of
    S.StringLiteral _  -> []
    S.IntegerLiteral _ -> ["stdint.h"]

-- | The table row of a call. The parser has already checked that it exists.
rowFor :: S.CommandCall -> Command
rowFor call = case lookupCommand call.sigilKind call.name of
  Just command -> command
  Nothing      -> ice ("rowFor: unknown command '" ++ call.name ++ "' passed the parser")
