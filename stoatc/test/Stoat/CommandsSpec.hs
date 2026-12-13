-- | Specs for "Stoat.Commands": the table of C templates and Stoat primitives.
module Stoat.CommandsSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import qualified Stoat.CAST as C
import Stoat.Commands (ArgumentKind (..), Command (..), lookupCommand)
import qualified Stoat.Syntax as S

-- | All Commands tests.
spec :: Spec
spec = do
  it "finds #print: C template, stdio.h, one string, then any number of names" $
    rowOf S.CTemplate "print"
      `shouldBe` Just (S.CTemplate, "print", ["stdio.h"], [StringKind], Just IdentifierKind)

  it "does not find an unknown C template" $
    rowOf S.CTemplate "foo" `shouldBe` Nothing

  it "does not find print under the other sigil" $
    rowOf S.StoatPrimitive "print" `shouldBe` Nothing

  it "finds no Stoat primitive (empty table in v0)" $
    rowOf S.StoatPrimitive "toInt" `shouldBe` Nothing

  it "matches names case-sensitively" $
    rowOf S.CTemplate "Print" `shouldBe` Nothing

  it "lowers #print \"Hi\" to printf with the format and a separate newline" $
    applyTemplate S.CTemplate "print" [C.StringLiteral ["Hi"]]
      `shouldBe` Just (C.Call "printf" [C.StringLiteral ["Hi", "\\n"]])

  it "lowers #print with extra arguments: newline after the format, the rest unchanged" $
    applyTemplate S.CTemplate "print" [C.StringLiteral ["%s"], C.StringLiteral ["x"]]
      `shouldBe` Just (C.Call "printf" [C.StringLiteral ["%s", "\\n"], C.StringLiteral ["x"]])

-- | The comparable fields of a row, or Nothing if the command is unknown.
rowOf :: S.SigilKind -> String -> Maybe (S.SigilKind, String, [String], [ArgumentKind], Maybe ArgumentKind)
rowOf sigilKind name = case lookupCommand sigilKind name of
  Just command -> Just (command.sigilKind, command.name, command.headers, command.argumentKinds, command.restKind)
  Nothing      -> Nothing

-- | The C a row's template gives for these arguments, or Nothing if unknown.
applyTemplate :: S.SigilKind -> String -> [C.CExpression] -> Maybe C.CExpression
applyTemplate sigilKind name arguments = case lookupCommand sigilKind name of
  Just command -> Just (command.template arguments)
  Nothing      -> Nothing
