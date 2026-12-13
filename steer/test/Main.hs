-- | Entry point of the steer test suite: runs the hspec specs of every
-- module. No hspec-discover: each new spec module is listed here and in
-- the cabal other-modules (decisions S018).
module Main
  ( main
  ) where

import Test.Hspec (describe, hspec)

import qualified Steer.CommandLineSpec

-- | Runs all specs; exit code 0 only if every test passes.
main :: IO ()
main = hspec $ do
  describe "Steer.CommandLine" Steer.CommandLineSpec.spec
