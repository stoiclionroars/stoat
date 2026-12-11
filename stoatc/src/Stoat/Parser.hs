-- | Parser, phase 2 of the pipeline: turns tokens into the Stoat AST.
-- Plain recursive descent, one function per grammar rule:
--
-- > program   = { NEWLINE | statement end } EOF
-- > end       = NEWLINE | (nothing, directly before EOF)
-- > statement = "print" STRING
module Stoat.Parser
  ( parseProgram
  ) where

import Stoat.Diagnostic (Diagnostic (..), Span (..), ice)
import Stoat.Lexer (Token (..), TokenKind (..))
import Stoat.Syntax (Program (..), Statement (..), StatementKind (..))

-- | Parses a whole token list, as produced by @lexStoat@, into a program.
-- Blank lines are allowed; every statement must end its line. Stops at
-- the first error (v0): E0003 or E0004 from a statement, E0005 if more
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
-- Fails with E0003 if no statement starts here, or with E0004 from @parsePrint@.
parseStatement :: [Token] -> Either Diagnostic (Statement, [Token])
parseStatement tokens = case tokens of
  Token { kind = Identifier "print", span = printSpan } : rest -> parsePrint printSpan rest
  token : _ -> Left (expected "E0003" "a statement" token)
  [] -> ice "parseStatement: token list without EndOfFile"

-- | Parses the rest of a @print@ statement. The caller has already consumed
-- the @print@ token, whose span is @printSpan@; a string must follow.
-- Returns the statement and the tokens after it. Fails with E0004.
parsePrint :: Span -> [Token] -> Either Diagnostic (Statement, [Token])
parsePrint printSpan tokens = case tokens of
  Token { kind = StringLiteral format, span = stringSpan } : rest ->
    Right (Statement { kind = Print format, span = Span printSpan.start stringSpan.end }, rest)
  token : _ -> Left (expected "E0004" "a string after 'print'" token)
  [] -> ice "parsePrint: token list without EndOfFile"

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
  StringLiteral _ -> "a string"
  Newline         -> "end of line"
  EndOfFile       -> "end of file"
