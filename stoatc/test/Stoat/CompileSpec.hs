-- | Specs for "Stoat.Compile": the whole pure pipeline, source text to C text.
module Stoat.CompileSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import Stoat.Compile (compileSource)
import Stoat.Diagnostic (Diagnostic (..), Position (..), Span (..))

-- | All pipeline tests.
spec :: Spec
spec = do
  it "compiles hello world to the expected C" $
    compileSource "hello.stoat" "#print \"Hello, World!\"\n"
      `shouldBe` Right helloC

  it "returns the first diagnostic and no C for an erroneous source" $
    compileSource "bad.stoat" "#print ?\"Hi\"\n"
      `shouldBe` Left Diagnostic
        { span    = Span (Position 1 8) (Position 1 9)
        , code    = "E0001"
        , message = "unexpected character '?'"
        }
  where
    helloC = unlines
      [ "#include <stdio.h>"
      , "#include <stdlib.h>"
      , ""
      , "int main(void) {"
      , "#line 1 \"hello.stoat\""
      , "    printf(\"Hello, World!\" \"\\n\");"
      , "    return EXIT_SUCCESS;"
      , "}"
      ]
