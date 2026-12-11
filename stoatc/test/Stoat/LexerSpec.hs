-- | Specs for "Stoat.Lexer": tokens, positions and lexical errors.
module Stoat.LexerSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import Stoat.Diagnostic (Diagnostic (..), Position (..), Span (..))
import Stoat.Lexer (Token (..), TokenKind (..), lexStoat)

-- | All Lexer tests.
spec :: Spec
spec = do
  it "lexes a print statement into name, string, end of file" $
    kindsOf "print \"Hi\"" `shouldBe` Right [Identifier "print", StringLiteral "Hi", EndOfFile]

  -- Stoat text: print "a\nb \"q\" \\"
  it "keeps C escapes verbatim in strings" $
    kindsOf "print \"a\\nb \\\"q\\\" \\\\\""
      `shouldBe` Right [Identifier "print", StringLiteral "a\\nb \\\"q\\\" \\\\", EndOfFile]

  it "puts Newline on its own line and starts the next line at column 1" $
    startsOf "print \"a\"\nprint \"b\""
      `shouldBe` Right [(1, 1), (1, 7), (1, 10), (2, 1), (2, 7), (2, 10)]

  it "skips spaces and tabs, a tab counting as one column" $
    startsOf "  print\t\"Hi\"" `shouldBe` Right [(1, 3), (1, 9), (1, 13)]

  it "lexes an empty file to end of file only" $
    kindsOf "" `shouldBe` Right [EndOfFile]

  it "rejects an alien character with E0001 at its position" $
    failureOf "?" `shouldBe` Just ("E0001", 1, 1)

  it "rejects an alien character inside a good line at its column" $
    failureOf "print ?\"Hi\"" `shouldBe` Just ("E0001", 1, 7)

  it "accepts any character inside a string, UTF-8 included" $
    kindsOf "print \"a?b ìè ✓\""
      `shouldBe` Right [Identifier "print", StringLiteral "a?b ìè ✓", EndOfFile]

  it "rejects a non-ASCII letter in a name (ASCII names in v0)" $
    failureOf "prìnt" `shouldBe` Just ("E0001", 1, 3)

  it "rejects a string unterminated at end of file with E0002 at the opening quote" $
    failureOf "print \"Hi" `shouldBe` Just ("E0002", 1, 7)

  it "rejects a string cut by a line break with E0002 at the opening quote" $
    failureOf "print \"Hi\n\"" `shouldBe` Just ("E0002", 1, 7)

  it "rejects CRLF line ends with E0001 on the carriage return (v0 limit)" $
    failureOf "print \"Hi\"\r\n" `shouldBe` Just ("E0001", 1, 11)

-- | The token kinds only, for tests that ignore positions.
kindsOf :: String -> Either Diagnostic [TokenKind]
kindsOf source = map (\token -> token.kind) <$> lexStoat source

-- | The start (line, column) of every token, for position tests.
startsOf :: String -> Either Diagnostic [(Int, Int)]
startsOf source = map (\token -> (token.span.start.line, token.span.start.column)) <$> lexStoat source

-- | The code and start (line, column) of the error, or Nothing if lexing succeeded.
failureOf :: String -> Maybe (String, Int, Int)
failureOf source = case lexStoat source of
  Left diagnostic -> Just (diagnostic.code, diagnostic.span.start.line, diagnostic.span.start.column)
  Right _         -> Nothing
