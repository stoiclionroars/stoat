-- | Specs for "Stoat.Diagnostic": the printed form of a diagnostic.
module Stoat.DiagnosticSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import Stoat.Diagnostic (Diagnostic (..), Position (..), Span (..), renderDiagnostic)

-- | All Diagnostic tests.
spec :: Spec
spec =
  it "renders like gcc: file:line:column: error[code]: message" $
    renderDiagnostic "hello.stoat" diagnostic
      `shouldBe` "hello.stoat:1:7: error[E0002]: unterminated string literal"
  where
    diagnostic = Diagnostic
      { span    = Span (Position 1 7) (Position 1 12)
      , code    = "E0002"
      , message = "unterminated string literal"
      }
