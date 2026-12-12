-- | Specs for "Stoat.Parser": statements, spans and syntax errors.
-- Sources go through the real lexer first, so the inputs read as Stoat text.
module Stoat.ParserSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import Stoat.Diagnostic (Diagnostic (..), Position (..), Span (..))
import Stoat.Lexer (lexStoat)
import Stoat.Parser (parseProgram)
import Stoat.Syntax (Argument (..), CommandCall (..), Program (..), SigilKind (..), Statement (..),
                     StatementKind (..))

-- | All Parser tests.
spec :: Spec
spec = do
  it "parses #print into a command with its argument, spanning '#' to the closing quote" $
    parseSource "#print \"Hi\""
      `shouldBe` Right (Program [Statement (Command (printCall "Hi")) (Span (Position 1 1) (Position 1 12))])

  it "ignores blank lines" $
    callsOf "\n\n#print \"Hi\"\n\n" `shouldBe` Right [(printCall "Hi", 3)]

  it "accepts a last line without newline and keeps statement order" $
    callsOf "#print \"a\"\n#print \"b\"" `shouldBe` Right [(printCall "a", 1), (printCall "b", 2)]

  it "rejects a line that does not start a statement with E0003, old print included" $ do
    failureOf "print \"Hi\"" `shouldBe` Just ("E0003", 1, 1)
    failureOf "Print \"Hi\"" `shouldBe` Just ("E0003", 1, 1)
    failureOf "\"Hi\""       `shouldBe` Just ("E0003", 1, 1)

  it "rejects an unknown C template with E0007 at its name, arguments or not" $ do
    failureOf "#foo \"x\"" `shouldBe` Just ("E0007", 1, 1)
    failureOf "#foo"       `shouldBe` Just ("E0007", 1, 1)

  it "rejects any Stoat primitive with E0007 (empty table in v0)" $
    failureOf ":foo \"x\"" `shouldBe` Just ("E0007", 1, 1)

  it "names the sigil kind and the full name in the E0007 message" $ do
    messageOf "#foo" `shouldBe` Just "unknown C template '#foo'"
    messageOf ":foo" `shouldBe` Just "unknown Stoat primitive ':foo'"

  it "rejects #print without a string with E0004 at the wrong token" $ do
    failureOf "#print #print" `shouldBe` Just ("E0004", 1, 8)
    failureOf "#print x"      `shouldBe` Just ("E0004", 1, 8)
    failureOf "#print"        `shouldBe` Just ("E0004", 1, 7)

  it "names the command in the E0004 message" $
    messageOf "#print x" `shouldBe` Just "expected a string after '#print', found 'x'"

  it "rejects the string on the next line with E0004 at the line break" $
    failureOf "#print\n\"Hi\"" `shouldBe` Just ("E0004", 1, 7)

  it "rejects extra tokens after a statement with E0005" $ do
    failureOf "#print \"a\" \"b\""        `shouldBe` Just ("E0005", 1, 12)
    failureOf "#print \"Hi\" x"           `shouldBe` Just ("E0005", 1, 13)
    failureOf "#print \"a\" #print \"b\"" `shouldBe` Just ("E0005", 1, 12)

  it "reports the error on line 2 after a good line 1" $ do
    failureOf "#print \"a\"\n#print x"   `shouldBe` Just ("E0004", 2, 8)
    failureOf "#print \"a\"\n#foo \"x\"" `shouldBe` Just ("E0007", 2, 1)

  it "stops at the first error: bad line 1 before a good line 2" $
    failureOf "#print x\n#print \"a\"" `shouldBe` Just ("E0004", 1, 8)

-- | Lexes and parses a source; the first diagnostic of either phase.
parseSource :: String -> Either Diagnostic Program
parseSource source = lexStoat source >>= parseProgram

-- | Every command call with its start line, for tests that ignore columns.
callsOf :: String -> Either Diagnostic [(CommandCall, Int)]
callsOf source = map callAndLine . (\program -> program.statements) <$> parseSource source
  where
    callAndLine statement = case statement.kind of
      Command call -> (call, statement.span.start.line)

-- | The call #print "text".
printCall :: String -> CommandCall
printCall text = CommandCall CTemplate "print" [StringArgument text]

-- | The code and start (line, column) of the error, or Nothing if parsing succeeded.
failureOf :: String -> Maybe (String, Int, Int)
failureOf source = case parseSource source of
  Left diagnostic -> Just (diagnostic.code, diagnostic.span.start.line, diagnostic.span.start.column)
  Right _         -> Nothing

-- | The message of the error, or Nothing if parsing succeeded.
messageOf :: String -> Maybe String
messageOf source = case parseSource source of
  Left diagnostic -> Just diagnostic.message
  Right _         -> Nothing
