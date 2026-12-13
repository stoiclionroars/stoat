-- | Parser, phase 2 of the pipeline: turns tokens into the Stoat AST.
-- Plain recursive descent, one function per grammar rule:
--
-- > program   = { NEWLINE | statement end } EOF
-- > end       = NEWLINE | (nothing, directly before EOF)
-- > statement = COMMAND_NAME arguments | let
-- > let       = LET IDENTIFIER EQUALS literal
-- > literal   = STRING | [ MINUS ] INTEGER
-- > arguments = the command's fixed kinds, then { COMMA kind } if it has a rest kind (Stoat.Commands)
--
-- Imports Lexer and Syntax qualified (L., S.): the parser translates tokens into the AST (imports rule, option B).
module Stoat.Parser
  ( parseProgram
  ) where

import Stoat.Commands (ArgumentKind (..), Command (argumentKinds, restKind), lookupCommand)
import Stoat.Diagnostic (Diagnostic (..), Position, Span (..), ice)
import Stoat.IntegerLiteral (checkI64Range)
import qualified Stoat.Lexer as L
import qualified Stoat.Syntax as S

-- | Parses a whole token list, as produced by @lexSource@, into a program.
-- Blank lines are allowed; every statement must end its line. Stops at
-- the first error (v0): E0003, E0004 or E0007 from a statement, E0005 if more
-- tokens follow a statement on its line.
parseProgram :: [L.Token] -> Either Diagnostic S.Program
parseProgram tokens = parseStatements [] tokens

-- | The loop: @parsed@ holds the statements found so far, newest first.
parseStatements :: [S.Statement] -> [L.Token] -> Either Diagnostic S.Program
parseStatements parsed tokens = case tokens of
  L.Token { kind = L.EndOfFile } : _ -> Right (S.Program { statements = reverse parsed })
  L.Token { kind = L.Newline } : rest -> parseStatements parsed rest
  _ -> do
    (statement, afterStatement) <- parseStatement tokens
    rest <- parseStatementEnd afterStatement
    parseStatements (statement : parsed) rest

-- | Parses one statement at the start of the token list. The caller has
-- already skipped blank lines. Returns the statement and the tokens after it.
-- Fails with E0003 if no statement starts here, with E0004 or E0007 from
-- @parseCommand@, or with E0004 or E0009 from @parseLet@.
parseStatement :: [L.Token] -> Either Diagnostic (S.Statement, [L.Token])
parseStatement tokens = case tokens of
  L.Token { kind = L.CommandName sigilKind name, span = nameSpan } : rest ->
    parseCommand nameSpan sigilKind name rest
  L.Token { kind = L.Let, span = letSpan } : rest -> parseLet letSpan rest
  token : _ -> Left (unexpectedToken "E0003" "a statement" token)
  [] -> ice "parseStatement: token list without EndOfFile"

-- | Parses a command statement. The caller has already consumed the name
-- token and passes its parts. Looks the command up (E0007 at the name if
-- unknown), then reads exactly the fixed arguments its row asks for and, if
-- it has a rest kind, any number of comma-separated ones after them (E0004).
parseCommand :: Span -> S.SigilKind -> String -> [L.Token] -> Either Diagnostic (S.Statement, [L.Token])
parseCommand nameSpan sigilKind name tokens = case lookupCommand sigilKind name of
  Nothing -> Left Diagnostic
    { span    = nameSpan
    , code    = "E0007"
    , message = "unknown " ++ sigilKindName sigilKind ++ " '" ++ writtenName ++ "'"
    }
  Just command -> do
    (arguments, end, rest) <- parseArguments writtenName nameSpan.end command.argumentKinds command.restKind tokens
    let call = S.CommandCall { sigilKind = sigilKind, name = name, arguments = arguments }
    Right (S.Statement { kind = S.Command call, span = Span nameSpan.start end }, rest)
  where
    writtenName = S.sigil sigilKind : name  -- as in the source: "#print"

-- | Parses a let statement. The caller has already consumed 'let' and passes
-- its span. Reads an identifier, '=' and a literal, failing with E0004 at the
-- first one missing (E0009 comes from @parseLiteral@). The statement spans
-- from 'let' to the end of the literal.
parseLet :: Span -> [L.Token] -> Either Diagnostic (S.Statement, [L.Token])
parseLet letSpan tokens = case tokens of
  L.Token { kind = L.Identifier text, span = nameSpan } : afterName -> case afterName of
    L.Token { kind = L.Equals } : afterEquals -> do
      (value, end, rest) <- parseLiteral afterEquals
      let binding = S.LetBinding { name = S.Identifier { text = text, span = nameSpan }, value = value }
      Right (S.Statement { kind = S.Let binding, span = Span letSpan.start end }, rest)
    token : _ -> Left (unexpectedToken "E0004" ("'=' after '" ++ text ++ "'") token)
    [] -> ice "parseLet: token list without EndOfFile"
  token : _ -> Left (unexpectedToken "E0004" "an identifier after 'let'" token)
  [] -> ice "parseLet: token list without EndOfFile"

-- | Parses the literal after '=': a string, or an integer with an optional
-- '-' folded into its value. Returns the literal, its end and the tokens after
-- it. Fails with E0004 if no literal starts here or '-' is not followed by an
-- integer, with E0009 from @checkIntegerLiteral@.
parseLiteral :: [L.Token] -> Either Diagnostic (S.Literal, Position, [L.Token])
parseLiteral tokens = case tokens of
  L.Token { kind = L.StringLiteral text, span = stringSpan } : rest ->
    Right (S.StringLiteral text, stringSpan.end, rest)
  L.Token { kind = L.IntegerLiteral magnitude, span = numberSpan } : rest -> do
    literal <- checkIntegerLiteral numberSpan magnitude
    Right (literal, numberSpan.end, rest)
  L.Token { kind = L.Minus, span = minusSpan } : afterMinus -> case afterMinus of
    L.Token { kind = L.IntegerLiteral magnitude, span = numberSpan } : rest -> do
      literal <- checkIntegerLiteral (Span minusSpan.start numberSpan.end) (negate magnitude)
      Right (literal, numberSpan.end, rest)
    token : _ -> Left (unexpectedToken "E0004" "an integer after '-'" token)
    [] -> ice "parseLiteral: token list without EndOfFile"
  token : _ -> Left (unexpectedToken "E0004" "a literal after '='" token)
  [] -> ice "parseLiteral: token list without EndOfFile"

-- | An integer value as a literal, if it fits in i64; E0009 over @literalSpan@
-- otherwise. The value already carries its sign, so i64 min is accepted.
checkIntegerLiteral :: Span -> Integer -> Either Diagnostic S.Literal
checkIntegerLiteral literalSpan value = case checkI64Range value of
  Right checked -> Right (S.IntegerLiteral checked)
  Left _ -> Left Diagnostic
    { span    = literalSpan
    , code    = "E0009"
    , message = "i64 integer literal out of range"
    }

-- | Reads one argument of the given kind. @previousText@ is the text just before the argument, quoted,
-- for the E0004 message: "'#print'" for a fixed argument, "','" for a rest one.
-- Returns the argument, its end and the tokens after it.
parseArgument :: String -> ArgumentKind -> [L.Token] -> Either Diagnostic (S.Argument, Position, [L.Token])
parseArgument previousText argumentKind tokens = case (argumentKind, tokens) of
  (StringKind, L.Token { kind = L.StringLiteral text, span = stringSpan } : rest) ->
    Right (S.StringArgument text, stringSpan.end, rest)
  (StringKind, token : _) -> Left (unexpectedToken "E0004" ("a string after " ++ previousText) token)
  (IdentifierKind, L.Token { kind = L.Identifier text, span = nameSpan } : rest) ->
    Right (S.IdentifierArgument (S.Identifier { text = text, span = nameSpan }), nameSpan.end, rest)
  (IdentifierKind, token : _) -> Left (unexpectedToken "E0004" ("an identifier after " ++ previousText) token)
  (_, []) -> ice "parseArgument: token list without EndOfFile"

-- | Reads one argument per fixed kind, in order, then the rest arguments if the
-- command has a rest kind. @writtenName@ names the command in messages; @end@ is
-- where the statement ends so far. Returns the arguments, the end of the last
-- one (@end@ if there are none) and the tokens after them.
parseArguments :: String -> Position -> [ArgumentKind] -> Maybe ArgumentKind -> [L.Token]
               -> Either Diagnostic ([S.Argument], Position, [L.Token])
parseArguments writtenName end kinds restKind tokens = case kinds of
  [] -> case restKind of
    Nothing           -> Right ([], end, tokens)
    Just argumentKind -> parseRestArguments argumentKind end tokens
  argumentKind : moreKinds -> do
    (argument, argumentEnd, rest) <- parseArgument ("'" ++ writtenName ++ "'") argumentKind tokens
    (more, lastEnd, remaining) <- parseArguments writtenName argumentEnd moreKinds restKind rest
    Right (argument : more, lastEnd, remaining)

-- | Reads zero or more ", argument" of the given kind, until a token that is
-- not a comma. @end@ is where the statement ends so far. Returns the arguments,
-- the end of the last one (@end@ if there are none) and the tokens after them.
parseRestArguments :: ArgumentKind -> Position -> [L.Token] -> Either Diagnostic ([S.Argument], Position, [L.Token])
parseRestArguments argumentKind end tokens = case tokens of
  L.Token { kind = L.Comma } : afterComma -> do
    (argument, argumentEnd, rest) <- parseArgument "','" argumentKind afterComma
    (more, lastEnd, remaining) <- parseRestArguments argumentKind argumentEnd rest
    Right (argument : more, lastEnd, remaining)
  _ -> Right ([], end, tokens)

-- | The sigil kind as named in messages.
sigilKindName :: S.SigilKind -> String
sigilKindName sigilKind = case sigilKind of
  S.CTemplate      -> "C template"
  S.StoatPrimitive -> "Stoat primitive"

-- | Checks that a statement ends its line: consumes the 'L.Newline' after it,
-- or leaves 'L.EndOfFile' in place for the loop to see. Fails with E0005.
parseStatementEnd :: [L.Token] -> Either Diagnostic [L.Token]
parseStatementEnd tokens = case tokens of
  L.Token { kind = L.Newline } : rest -> Right rest
  L.Token { kind = L.EndOfFile } : _  -> Right tokens
  token : _ -> Left (unexpectedToken "E0005" "end of line after the statement" token)
  [] -> ice "parseStatementEnd: token list without EndOfFile"

-- | The error "expected <what>, found <token>", located at the token found.
unexpectedToken :: String -> String -> L.Token -> Diagnostic
unexpectedToken errorCode what token = Diagnostic
  { span    = token.span
  , code    = errorCode
  , message = "expected " ++ what ++ ", found " ++ describeToken token.kind
  }

-- | A token as named in error messages.
describeToken :: L.TokenKind -> String
describeToken tokenKind = case tokenKind of
  L.Identifier name -> "'" ++ name ++ "'"
  L.CommandName sigilKind name -> "'" ++ [S.sigil sigilKind] ++ name ++ "'"
  L.StringLiteral _ -> "a string"
  L.IntegerLiteral _ -> "an integer"
  L.Let             -> "'let'"
  L.Equals          -> "'='"
  L.Comma           -> "','"
  L.Minus           -> "'-'"
  L.Newline         -> "end of line"
  L.EndOfFile       -> "end of file"
