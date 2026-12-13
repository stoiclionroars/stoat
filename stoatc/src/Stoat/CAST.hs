-- | The C AST: the subset of C that the code generator emits (P5), built by
-- "Stoat.CodeGenerator" and turned into text by "Stoat.CPrinter". It holds only what
-- v0 needs; each new Stoat feature adds the C forms it uses, nothing more.
--
-- Some constructor names clash with other modules (e.g. 'StringLiteral' in
-- "Stoat.Lexer"), so import this module qualified: @import qualified Stoat.CAST as C@.
module Stoat.CAST
  ( CFile (..)
  , CStatement (..)
  , CStatementKind (..)
  , CExpression (..)
  ) where

-- | A whole generated C file: the headers to include and the body of @main@.
-- The printer adds the parts that never change: the @int main(void)@ wrapper
-- and the final @return EXIT_SUCCESS;@ (which needs @stdlib.h@ in 'headers').
data CFile = CFile
  { headers  :: [String]      -- ^ system headers, e.g. @"stdio.h"@, printed
                              --   as @#include <stdio.h>@ in list order
  , mainBody :: [CStatement]  -- ^ the statements of @main@, in source order
  }
  deriving (Eq, Show)

-- | One C statement of @main@, tagged with the Stoat source line it came from.
-- The printer writes a @#line@ directive before it, so gcc reports errors
-- and warnings at the @.stoat@ line instead of the @.c@ line (P7).
data CStatement = CStatement
  { sourceLine :: Int             -- ^ 1-based line in the @.stoat@ file
  , kind       :: CStatementKind  -- ^ what the statement is
  }
  deriving (Eq, Show)

-- | The forms of C statement the code generator emits (P5).
data CStatementKind
  = ExpressionStatement CExpression
    -- ^ an expression followed by @;@, e.g. a call
  | Declaration
      { declaredType :: String       -- ^ the full C type, e.g. @"const int64_t"@ or @"const char *const"@
      , name         :: String       -- ^ the C name, already prefixed (Stoat.CNames)
      , initial      :: CExpression  -- ^ the initial value
      }
    -- ^ @type name = initial;@
  deriving (Eq, Show)

-- | A C expression: only the forms the code generator emits (P5).
data CExpression
  = Call String [CExpression]
    -- ^ @f(a, b)@: the function name, then the arguments in order
  | StringLiteral [String]
    -- ^ adjacent string literals @"a" "b"@, which C joins into one; each
    -- piece is the text between the quotes, already valid C (escapes kept,
    -- never re-escaped by the printer); @[]@ prints as @""@
  | Name String
    -- ^ a C name used as a value, printed as it is: @stoat_main_age@, @INT64_MIN@
  | IntegerLiteral Integer
    -- ^ a decimal integer, printed with @-@ when negative; never the smallest
    -- i64 (CodeGenerator writes @INT64_MIN@, since C has no negative literals)
  deriving (Eq, Show)
