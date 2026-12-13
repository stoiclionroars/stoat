-- | Specs for "Stoat.Checker": names used before definition (E0010) and
-- names defined twice (E0011). Sources go through the real lexer and
-- parser first, so the inputs read as Stoat text.
module Stoat.CheckerSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import Stoat.Checker (checkProgram)
import Stoat.Diagnostic (Diagnostic (..), Position (..), Span (..))
import Stoat.Lexer (lexSource)
import Stoat.Parser (parseProgram)

-- | All Checker tests.
spec :: Spec
spec = do
  it "accepts an empty program" $
    checkSource "" `shouldBe` Right ()

  it "accepts commands without names when nothing is defined" $
    checkSource "#print \"a\"\n#print \"b\"" `shouldBe` Right ()

  it "accepts names defined by earlier lets (hello_lion shape)" $
    checkSource "let name = \"Leone\"\nlet age = 36\n#print \"%s %d\", name, age" `shouldBe` Right ()

  it "rejects a name never defined with E0010 at the name" $ do
    failureOf "#print \"%s\", x" `shouldBe` Just ("E0010", 1, 14)
    messageOf "#print \"%s\", x" `shouldBe` Just "undefined name 'x'"

  it "rejects a name used before its let with E0010 (order matters)" $
    failureOf "#print \"%s\", x\nlet x = \"a\"" `shouldBe` Just ("E0010", 1, 14)

  it "rejects a second let of the same name with E0011 at the second name" $ do
    failureOf "let x = 1\nlet x = 2" `shouldBe` Just ("E0011", 2, 5)
    messageOf "let x = 1\nlet x = 2" `shouldBe` Just "'x' is already defined"

  it "checks every argument, not only the first" $
    failureOf "let a = 1\n#print \"%d %d\", a, b" `shouldBe` Just ("E0010", 2, 20)

  it "stops at the first error: two undefined names, error at the first" $
    failureOf "#print \"%s %s\", p, q" `shouldBe` Just ("E0010", 1, 17)

-- | Lexes, parses and checks a source; the first diagnostic of any phase.
checkSource :: String -> Either Diagnostic ()
checkSource source = do
  tokens <- lexSource source
  program <- parseProgram tokens
  checkProgram program

-- | The code and start (line, column) of the error, or Nothing if the source is accepted.
failureOf :: String -> Maybe (String, Int, Int)
failureOf source = case checkSource source of
  Left diagnostic -> Just (diagnostic.code, diagnostic.span.start.line, diagnostic.span.start.column)
  Right _         -> Nothing

-- | The message of the error, or Nothing if the source is accepted.
messageOf :: String -> Maybe String
messageOf source = case checkSource source of
  Left diagnostic -> Just diagnostic.message
  Right _         -> Nothing
