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

  it "runs Checker: an undefined name stops the pipeline with E0010" $
    compileSource "bad.stoat" "#print \"%s\", x\n"
      `shouldBe` Left Diagnostic
        { span    = Span (Position 1 14) (Position 1 15)
        , code    = "E0010"
        , message = "undefined name 'x'"
        }

  it "compiles the hello_lion shape: lets, prefixed names, stdint.h first" $
    compileSource "lion.stoat" "let name = \"Leone\"\nlet age = 36\n#print \"%s %ld\", name, age\n"
      `shouldBe` Right lionC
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
    lionC = unlines
      [ "#include <stdint.h>"
      , "#include <stdio.h>"
      , "#include <stdlib.h>"
      , ""
      , "int main(void) {"
      , "#line 1 \"lion.stoat\""
      , "    const char *const stoat_main_name = \"Leone\";"
      , "#line 2 \"lion.stoat\""
      , "    const int64_t stoat_main_age = 36;"
      , "#line 3 \"lion.stoat\""
      , "    printf(\"%s %ld\" \"\\n\", stoat_main_name, stoat_main_age);"
      , "    return EXIT_SUCCESS;"
      , "}"
      ]
