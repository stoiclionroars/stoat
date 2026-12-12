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
-- v0 has strings only; #scan will add a type-name kind.
data ArgumentKind
  = StringKind  -- ^ a string literal
  deriving (Eq, Show)

-- | One row of the table: a command and how to compile it.
data Command = Command
  { sigilKind :: S.SigilKind                     -- ^ @#@ or @:@
  , name      :: String                          -- ^ without the sigil
  , headers   :: [String]                        -- ^ C headers its code needs
  , arguments :: [ArgumentKind]                  -- ^ exactly these, in this order
  , lower     :: [S.Argument] -> C.CExpression   -- ^ the C template; called only
                                                 --   with arguments that fit 'arguments'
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
  { sigilKind = S.CTemplate
  , name      = "print"
  , headers   = ["stdio.h"]
  , arguments = [StringKind]
  , lower     = lowerPrint
  }

-- | The C template of @#print@: the format goes to printf unchanged, followed
-- by a separate @"\\n"@ literal that C joins to it (decisions S018), so every
-- print ends its own line.
lowerPrint :: [S.Argument] -> C.CExpression
lowerPrint given = case given of
  [S.StringArgument format] -> C.Call "printf" [C.StringLiteral [format, "\\n"]]
  _ -> ice "lowerPrint: arguments the parser should have rejected"
