-- | Specs for "Stoat.Parser": statements, spans and syntax errors.
-- Sources go through the real lexer first, so the inputs read as Stoat text.
module Stoat.ParserSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import Stoat.Diagnostic (Diagnostic (..), Position (..), Span (..))
import Stoat.Lexer (lexStoat)
import Stoat.Parser (parseProgram)
import Stoat.Syntax (Program (..), Statement (..), StatementKind (..))

-- | All Parser tests.
spec :: Spec
spec = do
  it "parses one print with a span from 'print' to the closing quote" $
    parseSource "print \"Hi\""
      `shouldBe` Right (Program [Statement (Print "Hi") (Span (Position 1 1) (Position 1 11))])

  it "ignores blank lines" $
    printsOf "\n\nprint \"Hi\"\n\n" `shouldBe` Right [("Hi", 3)]

  it "accepts a last line without newline and keeps statement order" $
    printsOf "print \"a\"\nprint \"b\"" `shouldBe` Right [("a", 1), ("b", 2)]

  it "rejects a line that does not start a statement with E0003" $ do
    failureOf "Print \"Hi\"" `shouldBe` Just ("E0003", 1, 1)
    failureOf "prin \"Hi\""  `shouldBe` Just ("E0003", 1, 1)
    failureOf "\"Hi\""       `shouldBe` Just ("E0003", 1, 1)

  it "rejects print without a string with E0004 at the wrong token" $ do
    failureOf "print print" `shouldBe` Just ("E0004", 1, 7)
    failureOf "print x"     `shouldBe` Just ("E0004", 1, 7)
    failureOf "print"       `shouldBe` Just ("E0004", 1, 6)

  it "rejects the string on the next line with E0004 at the line break" $
    failureOf "print\n\"Hi\"" `shouldBe` Just ("E0004", 1, 6)

  it "rejects extra tokens after a statement with E0005" $ do
    failureOf "print \"a\" \"b\""       `shouldBe` Just ("E0005", 1, 11)
    failureOf "print \"Hi\" x"          `shouldBe` Just ("E0005", 1, 12)
    failureOf "print \"a\" print \"b\"" `shouldBe` Just ("E0005", 1, 11)

  it "reports the error on line 2 after a good line 1" $
    failureOf "print \"a\"\nprint x" `shouldBe` Just ("E0004", 2, 7)

  it "stops at the first error: bad line 1 before a good line 2" $
    failureOf "print x\nprint \"a\"" `shouldBe` Just ("E0004", 1, 7)

-- | Lexes and parses a source; the first diagnostic of either phase.
parseSource :: String -> Either Diagnostic Program
parseSource source = lexStoat source >>= parseProgram

-- | The text and start line of every print, for tests that ignore columns.
printsOf :: String -> Either Diagnostic [(String, Int)]
printsOf source = map textAndLine . (\program -> program.statements) <$> parseSource source
  where
    textAndLine statement = case statement.kind of
      Print text -> (text, statement.span.start.line)

-- | The code and start (line, column) of the error, or Nothing if parsing succeeded.
failureOf :: String -> Maybe (String, Int, Int)
failureOf source = case parseSource source of
  Left diagnostic -> Just (diagnostic.code, diagnostic.span.start.line, diagnostic.span.start.column)
  Right _         -> Nothing
