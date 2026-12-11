-- | Entry point of the stoatc test suite: runs the hspec specs of every
-- module. No hspec-discover: each new spec module is listed here and in
-- the cabal other-modules (decisions S018).
module Main
  ( main
  ) where

import Test.Hspec (describe, hspec)

import qualified Stoat.CompileSpec
import qualified Stoat.DiagnosticSpec

-- | Runs all specs; exit code 0 only if every test passes.
main :: IO ()
main = hspec $ do
  describe "Stoat.Diagnostic" Stoat.DiagnosticSpec.spec
  describe "Stoat.Compile"    Stoat.CompileSpec.spec
