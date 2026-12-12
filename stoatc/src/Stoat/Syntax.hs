-- | The Stoat AST, built by the parser (phase 2) and read by the code
-- generator. v0 covers commands (@#name@, @:name@) and @let@.
module Stoat.Syntax
  ( Program (..)
  , Statement (..)
  , StatementKind (..)
  , CommandCall (..)
  , LetBinding (..)
  , Identifier (..)
  , Literal (..)
  , SigilKind (..)
  , sigil
  , Argument (..)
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

-- | What a statement does. v0: commands and @let@.
data StatementKind
  = Command CommandCall  -- ^ @#name args@ or @:name args@
  | Let LetBinding       -- ^ @let name = literal@
  deriving (Eq, Show)

-- | A @let@: gives a name to a value that never changes. v0: the value is a
-- literal, and the name's type is the literal's type (str or i64).
data LetBinding = LetBinding
  { name  :: Identifier  -- ^ the name being defined
  , value :: Literal     -- ^ its value
  }
  deriving (Eq, Show)

-- | An identifier as written in the source, with its position, so that
-- errors about it (E0010 undefined, E0011 already defined) point at it.
-- The AST form of the lexer's identifier token.
data Identifier = Identifier
  { text :: String  -- ^ the identifier itself: @"age"@
  , span :: Span    -- ^ where it is written
  }
  deriving (Eq, Show)

-- | A literal value. v0: strings and i64 integers.
data Literal
  = StringLiteral String    -- ^ the text between the quotes, verbatim (C escapes kept)
  | IntegerLiteral Integer  -- ^ the value, already checked to be in i64 range
  deriving (Eq, Show)

-- | One use of a command in the source: which sigil, which name, which
-- arguments. Whether the name exists and the arguments fit was checked by
-- the parser against the command's row (Stoat.Commands).
data CommandCall = CommandCall
  { sigilKind :: SigilKind   -- ^ @#@ or @:@
  , name      :: String      -- ^ without the sigil: @"print"@ for @#print@
  , arguments :: [Argument]  -- ^ in source order
  }
  deriving (Eq, Show)

-- | Which sigil starts a command, and so where the command is implemented
-- (decisions S018): a C template maps to C23 or C standard library code;
-- a Stoat primitive is a std function written in C23, Stoat or Haskell.
data SigilKind
  = CTemplate       -- ^ @#name@: the @#@ recalls the C preprocessor
  | StoatPrimitive  -- ^ @:name@
  deriving (Eq, Show)

-- | The character that writes the sigil in the source.
sigil :: SigilKind -> Char
sigil sigilKind = case sigilKind of
  CTemplate      -> '#'
  StoatPrimitive -> ':'

-- | One argument of a command, as written after the command name. Which
-- kinds a command accepts comes from its row in the table (Stoat.Commands).
data Argument
  = StringArgument String          -- ^ the text between the quotes, verbatim (C escapes kept)
  | IdentifierArgument Identifier  -- ^ a name defined by an earlier @let@
  deriving (Eq, Show)
