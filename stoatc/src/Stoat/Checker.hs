-- | Phase 3, after the parser: checks that every name is defined before it
-- is used (E0010) and defined only once (E0011). Stops at the first error.
-- v0 returns () (types still come from the literals); it will return an
-- annotated program when types are written in the source.
module Stoat.Checker
  ( checkProgram
  ) where

import qualified Data.Set as Set

import Stoat.Diagnostic (Diagnostic (..))
import Stoat.Syntax (Argument (..), CommandCall (..), Identifier (..), LetBinding (..), Program (..), Statement (..),
                     StatementKind (..))

-- | Checks a whole program, starting with no names defined.
checkProgram :: Program -> Either Diagnostic ()
checkProgram program = checkStatements Set.empty program.statements

-- | Checks statements in source order. @definedNames@ holds the names defined by
-- the lets seen so far.
checkStatements :: Set.Set String -> [Statement] -> Either Diagnostic ()
checkStatements definedNames statements = case statements of
  [] -> Right ()
  statement : rest -> case statement.kind of
    Let binding ->
      if Set.member binding.name.text definedNames
        then Left (Diagnostic binding.name.span "E0011" ("'" ++ binding.name.text ++ "' is already defined"))
        else checkStatements (Set.insert binding.name.text definedNames) rest
    Command call -> do
      checkArguments definedNames call.arguments
      checkStatements definedNames rest

-- | Checks the arguments of one command: every identifier must be defined.
checkArguments :: Set.Set String -> [Argument] -> Either Diagnostic ()
checkArguments definedNames arguments = case arguments of
  [] -> Right ()
  argument : rest -> case argument of
    StringArgument _ -> checkArguments definedNames rest
    IdentifierArgument identifier ->
      if Set.member identifier.text definedNames
        then checkArguments definedNames rest
        else Left (Diagnostic identifier.span "E0010" ("undefined name '" ++ identifier.text ++ "'"))
