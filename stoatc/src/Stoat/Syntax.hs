-- | The Stoat AST, built by the parser (phase 2) and read by the code
-- generator. M1 covers @print@ statements only.
module Stoat.Syntax
  ( Program (..)
  , Statement (..)
  , StatementKind (..)
  ) where

import Stoat.Diagnostic (Span)

-- | A whole @.stoat@ file: its statements in source order.
newtype Program = Program
  { statements :: [Statement]  -- ^ in source order; empty for an empty file
  }
  deriving (Eq, Show)

-- | One statement of the program and where it is in the source.
data Statement = Statement
  { kind :: StatementKind  -- ^ what the statement does
  , span :: Span           -- ^ from the first token to the end of the last one
  }
  deriving (Eq, Show)

-- | What a statement does. M1 has only @print@; M2 adds @let@ and @var@.
data StatementKind
  = Print String  -- ^ @print "..."@: the format text, verbatim (C escapes kept)
  deriving (Eq, Show)
