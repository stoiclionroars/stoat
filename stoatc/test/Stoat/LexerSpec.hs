-- | Specs for "Stoat.Lexer": tokens, positions and lexical errors.
module Stoat.LexerSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import Stoat.Diagnostic (Diagnostic (..), Position (..), Span (..))
import Stoat.Lexer (Token (..), TokenKind (..), lexSource)
import Stoat.Syntax (SigilKind (..))

-- | All Lexer tests.
spec :: Spec
spec = do
  -- Stoat text: #print "a\nb \"q\" \\"
  it "keeps C escapes verbatim in strings" $
    kindsOf "#print \"a\\nb \\\"q\\\" \\\\\""
      `shouldBe` Right [CommandName CTemplate "print", StringLiteral "a\\nb \\\"q\\\" \\\\", EndOfFile]

  it "puts Newline on its own line and starts the next line at column 1" $
    startsOf "#print \"a\"\n#print \"b\""
      `shouldBe` Right [(1, 1), (1, 8), (1, 11), (2, 1), (2, 8), (2, 11)]

  it "skips spaces and tabs, a tab counting as one column" $
    startsOf "  #print\t\"Hi\"" `shouldBe` Right [(1, 3), (1, 10), (1, 14)]

  it "lexes an empty file to end of file only" $
    kindsOf "" `shouldBe` Right [EndOfFile]

  it "rejects an alien character with E0001 at its position" $
    failureOf "?" `shouldBe` Just ("E0001", 1, 1)

  it "rejects an alien character inside a good line at its column" $
    failureOf "#print ?\"Hi\"" `shouldBe` Just ("E0001", 1, 8)

  it "accepts any character inside a string, UTF-8 included" $
    kindsOf "#print \"a?b ìè ✓\""
      `shouldBe` Right [CommandName CTemplate "print", StringLiteral "a?b ìè ✓", EndOfFile]

  it "rejects a non-ASCII letter in a name (ASCII names in v0)" $
    failureOf "prìnt" `shouldBe` Just ("E0001", 1, 3)

  it "rejects a string unterminated at end of file with E0002 at the opening quote" $
    failureOf "#print \"Hi" `shouldBe` Just ("E0002", 1, 8)

  it "rejects a string cut by a line break with E0002 at the opening quote" $
    failureOf "#print \"Hi\n\"" `shouldBe` Just ("E0002", 1, 8)

  it "rejects CRLF line ends with E0001 on the carriage return (v0 limit)" $
    failureOf "#print \"Hi\"\r\n" `shouldBe` Just ("E0001", 1, 12)

  -- 01.008: command names (#name, :name)
  it "lexes #print into one command-name token spanning sigil and name" $
    lexSource "#print"
      `shouldBe` Right
        [ Token (CommandName CTemplate "print") (Span (Position 1 1) (Position 1 7))
        , Token EndOfFile (Span (Position 1 7) (Position 1 7))
        ]

  it "lexes :toInt as a Stoat-primitive command name" $
    kindsOf ":toInt" `shouldBe` Right [CommandName StoatPrimitive "toInt", EndOfFile]

  it "lexes a command statement into command name, string, end of file" $
    kindsOf "#print \"x\"" `shouldBe` Right [CommandName CTemplate "print", StringLiteral "x", EndOfFile]

  it "needs no space between a command name and its string" $
    kindsOf "#print\"x\"" `shouldBe` Right [CommandName CTemplate "print", StringLiteral "x", EndOfFile]

  it "allows digits and underscores in a command name, like identifiers" $
    kindsOf "#a_1" `shouldBe` Right [CommandName CTemplate "a_1", EndOfFile]

  it "rejects a sigil at end of file with E0006 on the sigil" $
    failureOf "#" `shouldBe` Just ("E0006", 1, 1)

  it "rejects a sigil at end of line with E0006 on the sigil" $
    failureOf "#\n" `shouldBe` Just ("E0006", 1, 1)

  it "rejects a space between sigil and name with E0006" $
    failureOf "# print" `shouldBe` Just ("E0006", 1, 1)

  it "rejects a digit right after the sigil with E0006" $
    failureOf "#1" `shouldBe` Just ("E0006", 1, 1)

  it "rejects a colon with a space after it with E0006 at its column" $
    failureOf "#print : x" `shouldBe` Just ("E0006", 1, 8)

  it "names the sigil in the E0006 message and spans only the sigil" $
    lexSource ":"
      `shouldBe` Left Diagnostic
        { span    = Span (Position 1 1) (Position 1 2)
        , code    = "E0006"
        , message = "expected a name after ':'"
        }

  -- 01.003: let, punctuation, integer literals, minus
  it "lexes let as the keyword Let" $
    kindsOf "let" `shouldBe` Right [Let, EndOfFile]

  it "keeps a word that starts with let as an identifier" $
    kindsOf "letter" `shouldBe` Right [Identifier "letter", EndOfFile]

  it "lexes = and , as Equals and Comma" $
    kindsOf "= ," `shouldBe` Right [Equals, Comma, EndOfFile]

  it "lexes 36 into an integer token spanning its two digits" $
    lexSource "36"
      `shouldBe` Right
        [ Token (IntegerLiteral 36) (Span (Position 1 1) (Position 1 3))
        , Token EndOfFile (Span (Position 1 3) (Position 1 3))
        ]

  it "spans the whole literal text, separators and suffix included" $
    lexSource "1_000i64"
      `shouldBe` Right
        [ Token (IntegerLiteral 1000) (Span (Position 1 1) (Position 1 9))
        , Token EndOfFile (Span (Position 1 9) (Position 1 9))
        ]

  it "rejects 36abc as one malformed literal, E0008 over the whole run" $
    lexSource "36abc"
      `shouldBe` Left Diagnostic
        { span    = Span (Position 1 1) (Position 1 6)
        , code    = "E0008"
        , message = "malformed integer literal"
        }

  it "keeps a magnitude past i64 unchecked: the parser checks the range after the sign" $
    kindsOf "99999999999999999999"
      `shouldBe` Right [IntegerLiteral 99999999999999999999, EndOfFile]

  it "lexes let age = 36 into keyword, name, equals, integer" $
    kindsOf "let age = 36"
      `shouldBe` Right [Let, Identifier "age", Equals, IntegerLiteral 36, EndOfFile]

  it "lexes -5 as Minus, then a literal without sign" $
    kindsOf "-5" `shouldBe` Right [Minus, IntegerLiteral 5, EndOfFile]

  it "lexes every - as Minus, whatever follows, spaces irrelevant" $
    kindsOf "- 5 -x --5"
      `shouldBe` Right [Minus, IntegerLiteral 5, Minus, Identifier "x", Minus, Minus, IntegerLiteral 5, EndOfFile]

  it "ends a literal at a minus" $
    kindsOf "36-5" `shouldBe` Right [IntegerLiteral 36, Minus, IntegerLiteral 5, EndOfFile]

-- | The token kinds only, for tests that ignore positions.
kindsOf :: String -> Either Diagnostic [TokenKind]
kindsOf source = do
  tokens <- lexSource source
  Right (map (\token -> token.kind) tokens)

-- | The start (line, column) of every token, for position tests.
startsOf :: String -> Either Diagnostic [(Int, Int)]
startsOf source = do
  tokens <- lexSource source
  Right (map (\token -> (token.span.start.line, token.span.start.column)) tokens)

-- | The code and start (line, column) of the error, or Nothing if lexing succeeded.
failureOf :: String -> Maybe (String, Int, Int)
failureOf source = case lexSource source of
  Left diagnostic -> Just (diagnostic.code, diagnostic.span.start.line, diagnostic.span.start.column)
  Right _         -> Nothing
