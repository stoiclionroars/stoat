-- | Specs for "Stoat.CPrinter": C AST to C text.
module Stoat.CPrinterSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import Stoat.CAST (CExpression (..), CFile (..), CStatement (..), CStatementKind (..))
import Stoat.CPrinter (printCFile)

-- | All CPrinter tests.
spec :: Spec
spec = do
  it "prints hello world as the exact C text" $
    printCFile "hello_world.stoat" helloFile `shouldBe` unlines
      [ "#include <stdio.h>"
      , "#include <stdlib.h>"
      , ""
      , "int main(void) {"
      , "#line 1 \"hello_world.stoat\""
      , "    printf(\"Hello, World!\" \"\\n\");"
      , "    return EXIT_SUCCESS;"
      , "}"
      ]

  it "prints a string literal with no pieces as \"\"" $
    statementLines "a.stoat" (Call "f" [StringLiteral []])
      `shouldBe` ["#line 1 \"a.stoat\"", "    f(\"\");"]

  it "escapes double quotes and backslashes of the file name in #line" $
    statementLines "a\"b\\c.stoat" (Call "f" [])
      `shouldBe` ["#line 1 \"a\\\"b\\\\c.stoat\"", "    f();"]

  it "separates call arguments with a comma and a space" $
    statementLines "a.stoat" (Call "f" [StringLiteral ["a"], StringLiteral ["b"]])
      `shouldBe` ["#line 1 \"a.stoat\"", "    f(\"a\", \"b\");"]

  it "prints a declaration as type, name, '=' and the initial value" $
    kindLines "a.stoat" (Declaration "const int64_t" "stoat_main_age" (IntegerLiteral 36))
      `shouldBe` ["#line 1 \"a.stoat\"", "    const int64_t stoat_main_age = 36;"]

  it "prints a name as it is and an integer in decimal, with '-' when negative" $
    statementLines "a.stoat" (Call "f" [Name "x", IntegerLiteral (-5)])
      `shouldBe` ["#line 1 \"a.stoat\"", "    f(x, -5);"]
  where
    helloFile = CFile
      { headers = ["stdio.h", "stdlib.h"]
      , mainBody = [CStatement 1 (ExpressionStatement (Call "printf" [StringLiteral ["Hello, World!", "\\n"]]))]
      }

-- | The two printed lines of a statement expression (see 'kindLines').
statementLines :: FilePath -> CExpression -> [String]
statementLines sourceFile expression = kindLines sourceFile (ExpressionStatement expression)

-- | The two printed lines (#line and the statement) of a file with no
-- includes and one statement on line 1. Lines 0-1 are the blank line and
-- "int main(void) {", so the statement's lines are 2 and 3.
kindLines :: FilePath -> CStatementKind -> [String]
kindLines sourceFile kind =
  take 2 (drop 2 (lines (printCFile sourceFile (CFile [] [CStatement 1 kind]))))
