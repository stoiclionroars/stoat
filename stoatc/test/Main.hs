-- | Entry point of the stoatc test suite: runs the hspec specs of every
-- module. No hspec-discover: each new spec module is listed here and in
-- the cabal other-modules (decisions S018).
module Main
  ( main
  ) where

import Test.Hspec (describe, hspec)

import qualified Stoat.CheckSpec
import qualified Stoat.CNamesSpec
import qualified Stoat.CodeGenSpec
import qualified Stoat.CommandsSpec
import qualified Stoat.CompileSpec
import qualified Stoat.CPrintSpec
import qualified Stoat.DiagnosticSpec
import qualified Stoat.IntegerLiteralSpec
import qualified Stoat.LexerSpec
import qualified Stoat.ParserSpec

-- | Runs all specs; exit code 0 only if every test passes.
main :: IO ()
main = hspec $ do
  describe "Stoat.Diagnostic" Stoat.DiagnosticSpec.spec
  describe "Stoat.IntegerLiteral" Stoat.IntegerLiteralSpec.spec
  describe "Stoat.Lexer"      Stoat.LexerSpec.spec
  describe "Stoat.Parser"     Stoat.ParserSpec.spec
  describe "Stoat.Check"      Stoat.CheckSpec.spec
  describe "Stoat.Commands"   Stoat.CommandsSpec.spec
  describe "Stoat.CNames"     Stoat.CNamesSpec.spec
  describe "Stoat.CodeGen"    Stoat.CodeGenSpec.spec
  describe "Stoat.CPrint"     Stoat.CPrintSpec.spec
  describe "Stoat.Compile"    Stoat.CompileSpec.spec
