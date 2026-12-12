-- | Specs for "Stoat.IntegerLiteral": the rule for the text of an integer
-- literal (behaviour list I1-I14 of task 01.003). The same rule will be the
-- spec of a future :toInt C runtime function, so it is tested on its own.
module Stoat.IntegerLiteralSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import Stoat.IntegerLiteral (IntegerError (..), maximumI64, minimumI64, parseInteger)

-- | All IntegerLiteral tests.
spec :: Spec
spec = do
  -- the bounds are written as numbers here, not via the constants, so a wrong constant cannot hide a wrong bound
  it "has the i64 bounds -2^63 and 2^63 - 1" $
    (minimumI64, maximumI64) `shouldBe` (-(2 ^ (63 :: Int)), 2 ^ (63 :: Int) - 1)

  it "reads plain digits" $                                          -- I1: base form
    parseInteger "36" `shouldBe` Right 36

  it "allows _ between digits" $                                     -- I2: separator
    parseInteger "1_000" `shouldBe` Right 1000

  it "allows the suffix i64, with or without _ before it" $          -- I3
    map parseInteger ["36i64", "36_i64"] `shouldBe` [Right 36, Right 36]

  it "reads 0 alone" $                                               -- I4: 0 is not a leading zero
    parseInteger "0" `shouldBe` Right 0

  it "rejects leading zeros" $                                       -- I5: C reads 007 as octal
    map parseInteger ["007", "00", "0_1"] `shouldBe` replicate 3 (Left Malformed)

  it "accepts the i64 maximum" $                                     -- I6: upper bound
    parseInteger "9223372036854775807" `shouldBe` Right 9223372036854775807

  it "rejects one past the maximum" $                                -- I7
    parseInteger "9223372036854775808" `shouldBe` Left OutOfRange

  it "rejects _ at the end" $                                        -- I8: _ followed by nothing
    parseInteger "36_" `shouldBe` Left Malformed

  it "rejects two _ in a row" $                                      -- I9: _ followed by _
    parseInteger "1__0" `shouldBe` Left Malformed

  it "rejects other suffixes and text after the number" $            -- I10: i64 is the only suffix
    map parseInteger ["36i32", "36abc", "36_x", "36i64_"] `shouldBe` replicate 4 (Left Malformed)

  it "reads negative numbers" $                                      -- I11: signed
    map parseInteger ["-5", "-1_000i64"] `shouldBe` [Right (-5), Right (-1000)]

  it "accepts the i64 minimum" $                                     -- I12: lower bound
    parseInteger "-9223372036854775808" `shouldBe` Right (-9223372036854775808)

  it "rejects one past the minimum" $                                -- I13
    parseInteger "-9223372036854775809" `shouldBe` Left OutOfRange

  it "reads -0 as 0" $                                               -- I14
    parseInteger "-0" `shouldBe` Right 0

  it "rejects bad signs" $                                           -- I14: one '-', only in front, no '+'
    map parseInteger ["-007", "-", "--5", "+5"] `shouldBe` replicate 4 (Left Malformed)

  it "rejects text without a leading digit" $                        -- the lexer never sends these, :toInt will
    map parseInteger ["", "i64", "_1"] `shouldBe` replicate 3 (Left Malformed)
