-- | Specs for "Stoat.CodeGenerator": Stoat AST to C AST.
module Stoat.CodeGeneratorSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import qualified Stoat.CAST as C
import Stoat.CodeGenerator (lowerProgram)
import Stoat.Diagnostic (Position (..), Span (..))
import qualified Stoat.Syntax as S

-- | All CodeGenerator tests.
spec :: Spec
spec = do
  it "turns #print into printf of the text and \"\\n\", keeping the source line" $
    (lowerProgram (S.Program [printOn 3 "Hi"])).mainBody
      `shouldBe` [C.CStatement 3 (C.ExpressionStatement (C.Call "printf" [C.StringLiteral ["Hi", "\\n"]]))]

  it "takes headers from the commands used, once each, stdlib.h last; only stdlib.h when empty" $ do
    (lowerProgram (S.Program [printOn 1 "Hi"])).headers               `shouldBe` ["stdio.h", "stdlib.h"]
    (lowerProgram (S.Program [printOn 1 "a", printOn 2 "b"])).headers `shouldBe` ["stdio.h", "stdlib.h"]
    (lowerProgram (S.Program [])).headers                             `shouldBe` ["stdlib.h"]

  it "keeps statement order" $
    (lowerProgram (S.Program [printOn 1 "a", printOn 2 "b"])).mainBody
      `shouldBe` [ C.CStatement 1 (C.ExpressionStatement (C.Call "printf" [C.StringLiteral ["a", "\\n"]]))
                 , C.CStatement 2 (C.ExpressionStatement (C.Call "printf" [C.StringLiteral ["b", "\\n"]])) ]

  it "turns a string let into a const char *const declaration with the prefixed name" $
    (lowerProgram (S.Program [letOn 1 "name" (S.StringLiteral "Leone")])).mainBody
      `shouldBe` [C.CStatement 1 (C.Declaration "const char *const" "stoat_main_name" (C.StringLiteral ["Leone"]))]

  it "turns an integer let into a const int64_t declaration with the value" $
    (lowerProgram (S.Program [letOn 1 "age" (S.IntegerLiteral 1000)])).mainBody
      `shouldBe` [C.CStatement 1 (C.Declaration "const int64_t" "stoat_main_age" (C.IntegerLiteral 1000))]

  it "passes names to printf with their C prefix" $
    (lowerProgram (S.Program [printNamesOn 2 "%s" ["name"]])).mainBody
      `shouldBe` [C.CStatement 2 (C.ExpressionStatement
                   (C.Call "printf" [C.StringLiteral ["%s", "\\n"], C.Name "stoat_main_name"]))]

  it "writes the smallest i64 as INT64_MIN and the largest as a number" $ do
    (lowerProgram (S.Program [letOn 1 "m" (S.IntegerLiteral (-9223372036854775808))])).mainBody
      `shouldBe` [C.CStatement 1 (C.Declaration "const int64_t" "stoat_main_m" (C.Name "INT64_MIN"))]
    (lowerProgram (S.Program [letOn 1 "m" (S.IntegerLiteral 9223372036854775807)])).mainBody
      `shouldBe` [C.CStatement 1 (C.Declaration "const int64_t" "stoat_main_m" (C.IntegerLiteral 9223372036854775807))]

  it "adds stdint.h only for an integer let, in order of first use" $ do
    (lowerProgram (S.Program [letOn 1 "age" (S.IntegerLiteral 36), printOn 2 "a"])).headers
      `shouldBe` ["stdint.h", "stdio.h", "stdlib.h"]
    (lowerProgram (S.Program [printOn 1 "a", letOn 2 "age" (S.IntegerLiteral 36)])).headers
      `shouldBe` ["stdio.h", "stdint.h", "stdlib.h"]
    (lowerProgram (S.Program [letOn 1 "name" (S.StringLiteral "Leone")])).headers
      `shouldBe` ["stdlib.h"]

-- | A #print statement on the given line; CodeGenerator reads only the start line.
printOn :: Int -> String -> S.Statement
printOn line text =
  S.Statement (S.Command (S.CommandCall S.CTemplate "print" [S.StringArgument text]))
              (Span (Position line 1) (Position line 1))

-- | A let statement on the given line; CodeGenerator reads only the start line.
letOn :: Int -> String -> S.Literal -> S.Statement
letOn line name literal =
  S.Statement (S.Let (S.LetBinding (S.Identifier name (Span (Position line 5) (Position line 5))) literal))
              (Span (Position line 1) (Position line 1))

-- | A #print statement with a format and names on the given line.
printNamesOn :: Int -> String -> [String] -> S.Statement
printNamesOn line format names =
  S.Statement (S.Command (S.CommandCall S.CTemplate "print" (S.StringArgument format : map nameArgument names)))
              (Span (Position line 1) (Position line 1))
  where
    nameArgument name = S.IdentifierArgument (S.Identifier name (Span (Position line 1) (Position line 1)))
