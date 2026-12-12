-- | Parser, phase 2 of the pipeline: turns tokens into the Stoat AST.
-- Plain recursive descent, one function per grammar rule:
--
-- > program   = { NEWLINE | statement end } EOF
-- > end       = NEWLINE | (nothing, directly before EOF)
-- > statement = COMMAND_NAME arguments
-- > arguments = as the command's row says (Stoat.Commands); v0: STRING only
module Stoat.Parser
  ( parseProgram
  ) where

import Stoat.Commands (ArgumentKind (..), Command (arguments), lookupCommand)
import Stoat.Diagnostic (Diagnostic (..), Position, Span (..), ice)
import Stoat.Lexer (Token (..), TokenKind (..))
import Stoat.Syntax (Argument (..), CommandCall (..), Program (..), SigilKind (..), Statement (..),
                     StatementKind (..), sigil)

-- | Parses a whole token list, as produced by @lexStoat@, into a program.
-- Blank lines are allowed; every statement must end its line. Stops at
-- the first error (v0): E0003, E0004 or E0007 from a statement, E0005 if more
-- tokens follow a statement on its line.
parseProgram :: [Token] -> Either Diagnostic Program
parseProgram tokens = parseStatements [] tokens

-- | The loop: @parsed@ holds the statements found so far, newest first.
parseStatements :: [Statement] -> [Token] -> Either Diagnostic Program
parseStatements parsed tokens = case tokens of
  Token { kind = EndOfFile } : _ -> Right (Program { statements = reverse parsed })
  Token { kind = Newline } : rest -> parseStatements parsed rest
  _ -> do
    (statement, afterStatement) <- parseStatement tokens
    rest <- endOfStatement afterStatement
    parseStatements (statement : parsed) rest

-- | Parses one statement at the start of the token list. The caller has
-- already skipped blank lines. Returns the statement and the tokens after it.
-- Fails with E0003 if no statement starts here, or with E0004 or E0007 from
-- @parseCommand@.
parseStatement :: [Token] -> Either Diagnostic (Statement, [Token])
parseStatement tokens = case tokens of
  Token { kind = CommandName sigilKind name, span = nameSpan } : rest ->
    parseCommand nameSpan sigilKind name rest
  token : _ -> Left (expected "E0003" "a statement" token)
  [] -> ice "parseStatement: token list without EndOfFile"

-- | Parses a command statement. The caller has already consumed the name
-- token and passes its parts. Looks the command up (E0007 at the name if
-- unknown), then reads exactly the arguments its row asks for (E0004).
parseCommand :: Span -> SigilKind -> String -> [Token] -> Either Diagnostic (Statement, [Token])
parseCommand nameSpan sigilKind name tokens = case lookupCommand sigilKind name of
  Nothing -> Left Diagnostic
    { span    = nameSpan
    , code    = "E0007"
    , message = "unknown " ++ kindName sigilKind ++ " '" ++ written ++ "'"
    }
  Just command -> do
    (arguments, end, rest) <- parseArguments written nameSpan.end command.arguments tokens
    let call = CommandCall { sigilKind = sigilKind, name = name, arguments = arguments }
    Right (Statement { kind = Command call, span = Span nameSpan.start end }, rest)
  where
    written = sigil sigilKind : name  -- as in the source: "#print"

-- | Reads one argument per kind, in order. @written@ names the command in
-- messages; @end@ is where the statement ends so far. Returns the arguments,
-- the end of the last one (@end@ if there are none) and the tokens after them.
parseArguments :: String -> Position -> [ArgumentKind] -> [Token]
               -> Either Diagnostic ([Argument], Position, [Token])
parseArguments written end kinds tokens = case (kinds, tokens) of
  ([], _) -> Right ([], end, tokens)
  (StringKind : moreKinds, Token { kind = StringLiteral text, span = stringSpan } : rest) -> do
    (more, lastEnd, remaining) <- parseArguments written stringSpan.end moreKinds rest
    Right (StringArgument text : more, lastEnd, remaining)
  (StringKind : _, token : _) -> Left (expected "E0004" ("a string after '" ++ written ++ "'") token)
  (_ : _, []) -> ice "parseArguments: token list without EndOfFile"

-- | The sigil kind as named in messages.
kindName :: SigilKind -> String
kindName sigilKind = case sigilKind of
  CTemplate      -> "C template"
  StoatPrimitive -> "Stoat primitive"

-- | Checks that a statement ends its line: consumes the 'Newline' after it,
-- or leaves 'EndOfFile' in place for the loop to see. Fails with E0005.
endOfStatement :: [Token] -> Either Diagnostic [Token]
endOfStatement tokens = case tokens of
  Token { kind = Newline } : rest -> Right rest
  Token { kind = EndOfFile } : _  -> Right tokens
  token : _ -> Left (expected "E0005" "end of line after the statement" token)
  [] -> ice "endOfStatement: token list without EndOfFile"

-- | The error "expected <what>, found <token>", located at the token found.
expected :: String -> String -> Token -> Diagnostic
expected errorCode what token = Diagnostic
  { span    = token.span
  , code    = errorCode
  , message = "expected " ++ what ++ ", found " ++ describe token.kind
  }

-- | A token as named in error messages.
describe :: TokenKind -> String
describe tokenKind = case tokenKind of
  Identifier name -> "'" ++ name ++ "'"
  CommandName sigilKind name -> "'" ++ [sigil sigilKind] ++ name ++ "'"
  StringLiteral _ -> "a string"
  Newline         -> "end of line"
  EndOfFile       -> "end of file"
