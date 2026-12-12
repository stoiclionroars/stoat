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
  it "finds #print: C template, stdio.h, one string argument" $
    rowOf S.CTemplate "print" `shouldBe` Just (S.CTemplate, "print", ["stdio.h"], [StringKind])

  it "does not find an unknown C template" $
    rowOf S.CTemplate "foo" `shouldBe` Nothing

  it "does not find print under the other sigil" $
    rowOf S.StoatPrimitive "print" `shouldBe` Nothing

  it "finds no Stoat primitive (empty table in v0)" $
    rowOf S.StoatPrimitive "toInt" `shouldBe` Nothing

  it "matches names case-sensitively" $
    rowOf S.CTemplate "Print" `shouldBe` Nothing

  it "lowers #print \"Hi\" to printf with the format and a separate newline" $
    lowerWith S.CTemplate "print" [S.StringArgument "Hi"]
      `shouldBe` Just (C.Call "printf" [C.StringLiteral ["Hi", "\\n"]])

-- | The comparable fields of a row, or Nothing if the command is unknown.
rowOf :: S.SigilKind -> String -> Maybe (S.SigilKind, String, [String], [ArgumentKind])
rowOf sigilKind name =
  (\command -> (command.sigilKind, command.name, command.headers, command.arguments))
    <$> lookupCommand sigilKind name

-- | The C a row's template gives for these arguments, or Nothing if unknown.
lowerWith :: S.SigilKind -> String -> [S.Argument] -> Maybe C.CExpression
lowerWith sigilKind name arguments = (\command -> command.lower arguments) <$> lookupCommand sigilKind name
