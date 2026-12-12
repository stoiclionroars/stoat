-- | Specs for "Stoat.CodeGen": Stoat AST to C AST.
module Stoat.CodeGenSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import qualified Stoat.CAST as C
import Stoat.CodeGen (genProgram)
import Stoat.Diagnostic (Position (..), Span (..))
import qualified Stoat.Syntax as S

-- | All CodeGen tests.
spec :: Spec
spec = do
  it "turns #print into printf of the text and \"\\n\", keeping the source line" $
    (genProgram (S.Program [printOn 3 "Hi"])).mainBody
      `shouldBe` [C.CStatement 3 (C.Call "printf" [C.StringLiteral ["Hi", "\\n"]])]

  it "takes headers from the commands used, once each, stdlib.h last; only stdlib.h when empty" $ do
    (genProgram (S.Program [printOn 1 "Hi"])).includes               `shouldBe` ["stdio.h", "stdlib.h"]
    (genProgram (S.Program [printOn 1 "a", printOn 2 "b"])).includes `shouldBe` ["stdio.h", "stdlib.h"]
    (genProgram (S.Program [])).includes                             `shouldBe` ["stdlib.h"]

  it "keeps statement order" $
    (genProgram (S.Program [printOn 1 "a", printOn 2 "b"])).mainBody
      `shouldBe` [ C.CStatement 1 (C.Call "printf" [C.StringLiteral ["a", "\\n"]])
                 , C.CStatement 2 (C.Call "printf" [C.StringLiteral ["b", "\\n"]]) ]

-- | A #print statement on the given line; CodeGen reads only the start line.
printOn :: Int -> String -> S.Statement
printOn line text =
  S.Statement (S.Command (S.CommandCall S.CTemplate "print" [S.StringArgument text]))
              (Span (Position line 1) (Position line 1))
