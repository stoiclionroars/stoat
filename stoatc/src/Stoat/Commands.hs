-- | The table of commands (decisions S018): C templates (@#name@) and Stoat
-- primitives (@:name@). One row per command holds everything the phases need:
-- the parser reads the argument kinds, the code generator the headers and the
-- C template. The single source of truth for what a command is.
module Stoat.Commands
  ( ArgumentKind (..)
  , Command (..)
  , lookupCommand
  ) where

import qualified Stoat.CAST as C
import Stoat.Diagnostic (ice)
import qualified Stoat.Syntax as S

-- | What kind of argument a command expects in one position.
-- #scan will add a type-name kind.
data ArgumentKind
  = StringKind      -- ^ a string literal
  | IdentifierKind  -- ^ a name defined by @let@
  deriving (Eq, Show)

-- | One row of the table: a command and how to compile it.
data Command = Command
  { sigilKind     :: S.SigilKind                       -- ^ @#@ or @:@
  , name          :: String                            -- ^ without the sigil
  , headers       :: [String]                          -- ^ C headers its code needs
  , argumentKinds :: [ArgumentKind]                    -- ^ exactly these first, in this order
  , restKind      :: Maybe ArgumentKind                -- ^ then, if Just, zero or more @, kind@
  , template      :: [C.CExpression] -> C.CExpression  -- ^ the C template: arranges the arguments,
                                                       --   already in C; called only with
                                                       --   arguments that fit the row
  }

-- | The row for a command, or Nothing if no such command exists. The key is
-- the sigil and the name together; one line per command.
lookupCommand :: S.SigilKind -> String -> Maybe Command
lookupCommand sigilKind name = case (sigilKind, name) of
  (S.CTemplate, "print") -> Just printCommand
  _                      -> Nothing

-- | @#print "format"@: prints the format with printf, then a newline.
printCommand :: Command
printCommand = Command
  { sigilKind     = S.CTemplate
  , name          = "print"
  , headers       = ["stdio.h"]
  , argumentKinds = [StringKind]
  , restKind      = Just IdentifierKind
  , template      = printTemplate
  }

-- | The C template of @#print@: printf gets the format with a separate
-- @"\\n"@ literal that C joins to it (decisions S018), so every print ends its
-- own line; the other arguments follow unchanged.
printTemplate :: [C.CExpression] -> C.CExpression
printTemplate arguments = case arguments of
  C.StringLiteral format : others -> C.Call "printf" (C.StringLiteral (format ++ ["\\n"]) : others)
  _ -> ice "printTemplate: arguments the parser should have rejected"
