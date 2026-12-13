-- | Specs for "Stoat.Parser": statements, spans and syntax errors.
-- Sources go through the real lexer first, so the inputs read as Stoat text.
module Stoat.ParserSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import Stoat.Diagnostic (Diagnostic (..), Position (..), Span (..))
import Stoat.Lexer (lexSource)
import Stoat.Parser (parseProgram)
import Stoat.Syntax (Argument (..), CommandCall (..), Identifier (..), LetBinding (..), Literal (..), Program (..),
                     SigilKind (..), Statement (..), StatementKind (..))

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

  it "parses let with a string or an integer, spanning 'let' to the end of the literal" $ do
    parseSource "let name = \"Leone\"" `shouldBe` Right (Program [letStatement "name" 5 (StringLiteral "Leone") 19])
    parseSource "let age = 36"         `shouldBe` Right (Program [letStatement "age" 5 (IntegerLiteral 36) 13])

  it "folds '-' and an integer into one negative literal, spaces or not" $ do
    parseSource "let x = -5"  `shouldBe` Right (Program [letStatement "x" 5 (IntegerLiteral (-5)) 11])
    parseSource "let x = - 5" `shouldBe` Right (Program [letStatement "x" 5 (IntegerLiteral (-5)) 12])

  it "accepts both i64 bounds, rejects one past either with E0009 (range checked after the sign)" $ do
    parseSource "let m = 9223372036854775807"
      `shouldBe` Right (Program [letStatement "m" 5 (IntegerLiteral 9223372036854775807) 28])
    parseSource "let m = -9223372036854775808"
      `shouldBe` Right (Program [letStatement "m" 5 (IntegerLiteral (-9223372036854775808)) 29])
    failureOf "let m = 9223372036854775808"   `shouldBe` Just ("E0009", 1, 9)   -- at the number
    failureOf "let m = - 9223372036854775809" `shouldBe` Just ("E0009", 1, 9)   -- at '-', not at the number (col 11)
    messageOf "let m = 9223372036854775808"   `shouldBe` Just "i64 integer literal out of range"

  it "rejects let without an identifier with E0004, let itself included (hard keyword)" $ do
    failureOf "let = 1"     `shouldBe` Just ("E0004", 1, 5)
    failureOf "let let = 1" `shouldBe` Just ("E0004", 1, 5)
    messageOf "let let = 1" `shouldBe` Just "expected an identifier after 'let', found 'let'"

  it "rejects let without '=' with E0004, naming the identifier" $ do
    failureOf "let x 1" `shouldBe` Just ("E0004", 1, 7)
    messageOf "let x 1" `shouldBe` Just "expected '=' after 'x', found an integer"

  it "rejects let without a literal value with E0004, identifiers included (literals only in v0)" $ do
    failureOf "let x ="   `shouldBe` Just ("E0004", 1, 8)   -- at end of file
    failureOf "let x = y" `shouldBe` Just ("E0004", 1, 9)
    messageOf "let x = y" `shouldBe` Just "expected a literal after '=', found 'y'"

  it "rejects '-' not followed by an integer with E0004 at the token after it" $ do
    failureOf "let x = -"      `shouldBe` Just ("E0004", 1, 10)  -- at end of file
    failureOf "let x = -\"a\"" `shouldBe` Just ("E0004", 1, 10)
    failureOf "let x = --5"    `shouldBe` Just ("E0004", 1, 10)  -- the second '-'
    messageOf "let x = --5"    `shouldBe` Just "expected an integer after '-', found '-'"

  it "rejects extra tokens after a let with E0005" $
    failureOf "let x = 1 2" `shouldBe` Just ("E0005", 1, 11)

  it "parses #print with extra identifiers after commas, spanning '#' to the last one" $
    parseSource "#print \"%s %d\", name, age"
      `shouldBe` Right (Program [Statement (Command (CommandCall CTemplate "print"
                   [ StringArgument "%s %d"
                   , IdentifierArgument (Identifier "name" (Span (Position 1 17) (Position 1 21)))
                   , IdentifierArgument (Identifier "age"  (Span (Position 1 23) (Position 1 26)))
                   ])) (Span (Position 1 1) (Position 1 26))])

  it "rejects a comma without an identifier after it with E0004, literals included" $ do
    failureOf "#print \"a\","    `shouldBe` Just ("E0004", 1, 12)  -- at end of file
    failureOf "#print \"a\", 36" `shouldBe` Just ("E0004", 1, 13)
    messageOf "#print \"a\", 36" `shouldBe` Just "expected an identifier after ',', found an integer"

  it "rejects an identifier without the comma before it with E0005" $
    failureOf "#print \"a\" name" `shouldBe` Just ("E0005", 1, 12)

-- | Lexes and parses a source; the first diagnostic of either phase.
parseSource :: String -> Either Diagnostic Program
parseSource source = do
  tokens <- lexSource source
  parseProgram tokens

-- | Every command call with its start line, for tests that ignore columns;
-- other statements (let) are skipped.
callsOf :: String -> Either Diagnostic [(CommandCall, Int)]
callsOf source = do
  program <- parseSource source
  Right (concatMap callAndLine program.statements)
  where
    callAndLine statement = case statement.kind of
      Command call -> [(call, statement.span.start.line)]  -- a command: keep it
      Let _        -> []                                   -- a let: nothing

-- | The call #print "text".
printCall :: String -> CommandCall
printCall text = CommandCall CTemplate "print" [StringArgument text]

-- | A let statement on line 1, starting at column 1: the identifier starts
-- at @nameColumn@, the statement ends (one past its last character) at @endColumn@.
letStatement :: String -> Int -> Literal -> Int -> Statement
letStatement name nameColumn literal endColumn =
  Statement (Let (LetBinding (Identifier name nameSpan) literal)) (Span (Position 1 1) (Position 1 endColumn))
  where
    nameSpan = Span (Position 1 nameColumn) (Position 1 (nameColumn + length name))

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
