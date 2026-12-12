-- | Lexer, phase 1 of the pipeline: turns @.stoat@ source text into tokens.
module Stoat.Lexer
  ( TokenKind (..)
  , Token (..)
  , lexStoat
  ) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Stoat.Diagnostic (Diagnostic (..), Position (..), Span (..))
import Stoat.IntegerLiteral (magnitudeOf)
import Stoat.Syntax (SigilKind (..), sigil)

-- | What kind of token the lexer found. The only keyword is @let@ (v0);
-- every other word is an 'Identifier'.
data TokenKind
  = Identifier String     -- ^ a name: a letter or @_@, then letters, digits or @_@
  | CommandName SigilKind String  -- ^ a sigil (@#@ or @:@) directly followed by a name
  | StringLiteral String  -- ^ the text between the double quotes, verbatim (C escapes kept)
  | IntegerLiteral Integer  -- ^ the magnitude of a literal (no sign); range checked by the parser
  | Let                   -- ^ the keyword @let@
  | Equals                -- ^ @=@
  | Comma                 -- ^ @,@
  | Minus                 -- ^ @-@, always an operator; the parser folds it into a following literal
  | Newline               -- ^ ends a statement (S017)
  | EndOfFile             -- ^ end of the input; always the last token
  deriving (Eq, Show)

-- | One token: what the lexer found and where it is in the source.
data Token = Token
  { kind :: TokenKind  -- ^ what was found
  , span :: Span       -- ^ where; a 'StringLiteral' span includes the quotes
  }
  deriving (Eq, Show)

-- | Splits a whole @.stoat@ source into tokens; the list always ends with
-- 'EndOfFile'. Stops at the first error (v0): E0001 for a character that
-- starts no token, E0002 for an unterminated string, E0008 for a malformed
-- integer literal.
lexStoat :: String -> Either Diagnostic [Token]
lexStoat source = lexFrom (Position { line = 1, column = 1 }) source

-- | The loop: all tokens from @position@ to the end of the input.
lexFrom :: Position -> String -> Either Diagnostic [Token]
lexFrom position input = case input of
  [] -> Right [Token { kind = EndOfFile, span = Span position position }]
  '\n' : rest ->
    continueWith (Token { kind = Newline, span = Span position (advance 1 position) })
                 (nextLine position) rest
  c : rest
    | c == ' ' || c == '\t' -> lexFrom (advance 1 position) rest
    | c == '"' -> case lexString position input of
        Left diagnostic -> Left diagnostic
        Right (token, after, remaining) -> continueWith token after remaining
    | c == sigil CTemplate      -> command CTemplate
    | c == sigil StoatPrimitive -> command StoatPrimitive
    | isDigit c -> case lexNumber position input of
        Left diagnostic -> Left diagnostic
        Right (token, after, remaining) -> continueWith token after remaining
    | c == '=' -> single Equals
    | c == ',' -> single Comma
    | c == '-' -> single Minus
    | isIdentifierStart c ->
        let (token, after, remaining) = lexIdentifier position input
        in continueWith token after remaining
    | otherwise -> Left Diagnostic
        { span    = Span position (advance 1 position)
        , code    = "E0001"
        , message = "unexpected character " ++ show c
        }
  where
    -- the token, followed by the tokens of the rest of the input
    continueWith token after remaining = (token :) <$> lexFrom after remaining
    command sigilKind = case lexCommandName sigilKind position input of
      Left diagnostic -> Left diagnostic
      Right (token, after, remaining) -> continueWith token after remaining
    -- a one-character token, then the tokens of the rest of the input
    single tokenKind =
      let after = advance 1 position
          token = Token { kind = tokenKind, span = Span position after }
      in continueWith token after (drop 1 input)

-- | Reads an identifier, or the keyword @let@, at the start of the input. The
-- caller has already checked the first character with 'isIdentifierStart'.
-- Returns the token, the position after it, and the rest of the input.
lexIdentifier :: Position -> String -> (Token, Position, String)
lexIdentifier position input = (token, after, rest)
  where
    (name, rest) = span isIdentifierChar input
    after = advance (length name) position
    token = Token { kind = wordKind name, span = Span position after }

-- | The kind of a whole word: 'Let' for exactly @let@, otherwise an 'Identifier'.
wordKind :: String -> TokenKind
wordKind word = case word of
  "let" -> Let
  _     -> Identifier word

-- | Reads an integer literal at the start of the input. The caller has already
-- checked that the first character is a digit. Takes the whole run of letters,
-- digits and @_@, so @36abc@ is one bad literal, not @36@ then @abc@; a @-@
-- ends the run. Returns the token, the position after it and the rest of the
-- input. Fails with E0008, over the whole run, if it is not a literal.
lexNumber :: Position -> String -> Either Diagnostic (Token, Position, String)
lexNumber position input = case magnitudeOf text of
  Right magnitude -> Right (Token { kind = IntegerLiteral magnitude, span = whole }, after, rest)
  Left _ -> Left Diagnostic
    { span    = whole
    , code    = "E0008"
    , message = "malformed integer literal"
    }
  where
    (text, rest) = span isIdentifierChar input
    after = advance (length text) position
    whole = Span position after

-- | Reads a command name at the start of the input: the sigil of @sigilKind@,
-- then directly a name, with the same rules as an identifier. The caller has
-- already checked the sigil. Returns the token, the position after it and the
-- rest of the input. Fails with E0006, on the sigil, if no name starts right
-- after it.
lexCommandName :: SigilKind -> Position -> String -> Either Diagnostic (Token, Position, String)
lexCommandName sigilKind position input = case afterSigil of
  c : _ | isIdentifierStart c ->
    let (name, rest) = span isIdentifierChar afterSigil
        after        = advance (1 + length name) position
    in Right (Token { kind = CommandName sigilKind name, span = Span position after }, after, rest)
  _ -> Left Diagnostic
    { span    = Span position (advance 1 position)
    , code    = "E0006"
    , message = "expected a name after " ++ show (sigil sigilKind)
    }
  where
    afterSigil = drop 1 input

-- | A letter (ASCII only in v0) or @_@: the first character of an identifier.
isIdentifierStart :: Char -> Bool
isIdentifierStart c = isAsciiUpper c || isAsciiLower c || c == '_'

-- | A character allowed after the first one: also digits.
isIdentifierChar :: Char -> Bool
isIdentifierChar c = isIdentifierStart c || isDigit c

-- | Reads a string literal at the start of the input. The caller has already
-- checked that the first character is @"@. The body is kept verbatim: C escapes
-- such as @\\n@ stay two characters, and @\\\"@ does not end the literal.
-- Fails with E0002 if the line or the input ends before the closing quote.
lexString :: Position -> String -> Either Diagnostic (Token, Position, String)
lexString start input = scan [] (drop 1 input)
  where
    scan reversedBody remaining = case remaining of
      '\\' : next : more | next /= '\n' -> scan (next : '\\' : reversedBody) more
      '"' : more ->
        let body  = reverse reversedBody
            after = advance (length body + 2) start
        in Right (Token { kind = StringLiteral body, span = Span start after }, after, more)
      c : more | c /= '\n' -> scan (c : reversedBody) more
      _ -> Left Diagnostic
        { span    = Span start (advance (length reversedBody + 1) start)
        , code    = "E0002"
        , message = "unterminated string literal"
        }

-- | The position @n@ characters further right on the same line.
advance :: Int -> Position -> Position
advance n position = position { column = position.column + n }

-- | The first column of the next line.
nextLine :: Position -> Position
nextLine position = Position { line = position.line + 1, column = 1 }
