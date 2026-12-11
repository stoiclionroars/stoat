-- | C printer, the last pure phase of the pipeline: turns the C AST
-- ("Stoat.CAST") into the text of the @.c@ file. It only formats: every
-- decision about what to emit was taken by "Stoat.CodeGen". Every statement
-- gets a @#line@ directive, so gcc reports errors at Stoat source lines (P7).
module Stoat.CPrint
  ( printCFile
  ) where

import Data.List (intercalate)
import Stoat.CAST (CExpression (..), CFile (..), CStatement (..))

-- | Prints a whole C file: one @#include <...>@ per header in list order, a
-- blank line, then @int main(void)@ with every statement (each preceded by
-- its @#line@) and the final @return EXIT_SUCCESS;@. The text ends with a
-- newline. @sourceFile@ is the name gcc shows in its messages.
printCFile :: FilePath -> CFile -> String
printCFile sourceFile cFile = unlines (includeLines ++ [""] ++ mainLines)
  where
    includeLines = map (\header -> "#include <" ++ header ++ ">") cFile.includes
    mainLines =
      ["int main(void) {"]
        ++ concatMap (printStatement sourceFile) cFile.mainBody
        ++ ["    return EXIT_SUCCESS;", "}"]

-- | Prints one statement of @main@ as two lines: a @#line@ directive, which
-- makes gcc report the next line as line N of the Stoat file (P7), then the
-- statement itself, indented by four spaces and ended by @;@.
printStatement :: FilePath -> CStatement -> [String]
printStatement sourceFile statement =
  [ "#line " ++ show statement.sourceLine ++ " " ++ cFileName sourceFile
  , "    " ++ printExpression statement.expression ++ ";"
  ]

-- | Writes a file name as a C string literal for @#line@: backslashes and
-- double quotes are escaped, every other character is kept as it is.
cFileName :: FilePath -> String
cFileName path = "\"" ++ concatMap escape path ++ "\""
  where
    escape character
      | character == '\\' || character == '"' = ['\\', character]
      | otherwise                             = [character]

-- | Prints one C expression. Call arguments are separated by @", "@. String
-- pieces are printed between double quotes, separated by one space, exactly
-- as given (never re-escaped); no pieces prints @""@.
printExpression :: CExpression -> String
printExpression expression = case expression of
  Call name arguments ->
    name ++ "(" ++ intercalate ", " (map printExpression arguments) ++ ")"
  StringLiteral []     -> quote ""
  StringLiteral pieces -> unwords (map quote pieces)
  where
    quote piece = "\"" ++ piece ++ "\""
