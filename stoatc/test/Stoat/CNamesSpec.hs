-- | Specs for "Stoat.CNames": Stoat names -> C names.
module Stoat.CNamesSpec
  ( spec
  ) where

import Test.Hspec (Spec, it, shouldBe)

import Stoat.CNames (variableName)

-- | All CNames tests.
spec :: Spec
spec = do
  it "prefixes a variable with stoat_main_: age -> stoat_main_age" $
    variableName "age" `shouldBe` "stoat_main_age"

  it "keeps a leading underscore: _x -> stoat_main__x (C reserves only names that begin with __)" $
    variableName "_x" `shouldBe` "stoat_main__x"
