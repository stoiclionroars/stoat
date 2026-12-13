-- | Source positions and diagnostics: errors found in the user's @.stoat@
-- code, kept as data by every phase and printed only by the driver.
module Stoat.Diagnostic
  ( Position (..)
  , Span (..)
  , Diagnostic (..)
  , formatDiagnostic
  , ice
  ) where

-- | A point in a @.stoat@ source file, as shown to the user.
-- Both numbers start at 1, like gcc's messages.
data Position = Position
  { line   :: Int  -- ^ line number, from 1
  , column :: Int  -- ^ column, from 1, counted in characters (not bytes)
  }
  deriving (Eq, Show)

-- | A stretch of source text, attached to tokens, AST nodes and diagnostics.
-- The end is exclusive: @print@ at line 1, column 1 is
-- @Span (Position 1 1) (Position 1 6)@.
data Span = Span
  { start :: Position  -- ^ first character
  , end   :: Position  -- ^ position just after the last character
  }
  deriving (Eq, Show)

-- | An error found in the user's source, as data (P2): the phases return it,
-- only the driver prints it (see 'formatDiagnostic').
-- v0 has errors only; warnings and fix-its are added when first needed.
data Diagnostic = Diagnostic
  { span    :: Span    -- ^ the source text the error refers to
  , code    :: String  -- ^ stable id such as @"E0002"@ (temporary v0 numbering)
  , message :: String  -- ^ one line, lower case, no final period, like gcc
  }
  deriving (Eq, Show)

-- | Formats a diagnostic like gcc's messages, so editors and terminals that
-- understand gcc output understand ours too:
--
-- > hello.stoat:1:7: error[E0002]: unterminated string literal
formatDiagnostic :: FilePath -> Diagnostic -> String
formatDiagnostic file diagnostic =
  file ++ ":" ++ show position.line ++ ":" ++ show position.column
    ++ ": error[" ++ diagnostic.code ++ "]: " ++ diagnostic.message
  where
    position = diagnostic.span.start

-- | Stops the compiler on a state that should be impossible: a bug in
-- stoatc, not in the user's program. The one sanctioned use of 'error'.
ice :: String -> a
ice details = error ("internal compiler error: " ++ details ++ " (please report)")
