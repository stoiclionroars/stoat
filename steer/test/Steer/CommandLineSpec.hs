-- | Specs for "Steer.CommandLine": reading steer's command line and the path
-- of the program that stoatc builds.
module Steer.CommandLineSpec
  ( spec
  ) where

import Test.Hspec (Spec, describe, it, shouldBe)

import Steer.CommandLine (Command (..), programPath, readCommand)

-- | All CommandLine tests.
spec :: Spec
spec = do
  describe "readCommand" $ do
    it "reads run with one .stoat file" $
      readCommand ["run", "hello.stoat"] `shouldBe` RunFile "hello.stoat"

    it "keeps the file path as typed" $
      readCommand ["run", "dir/hello.stoat"] `shouldBe` RunFile "dir/hello.stoat"

    it "rejects a file without the .stoat extension" $
      readCommand ["run", "hello.txt"] `shouldBe` BadUsage

    it "rejects run without a file" $
      readCommand ["run"] `shouldBe` BadUsage

    it "rejects run with two files" $
      readCommand ["run", "a.stoat", "b.stoat"] `shouldBe` BadUsage

    it "rejects an empty command line" $
      readCommand [] `shouldBe` BadUsage

    it "rejects an unknown command" $
      readCommand ["build", "hello.stoat"] `shouldBe` BadUsage

    it "reads --help" $
      readCommand ["--help"] `shouldBe` ShowHelp

    it "reads -h" $
      readCommand ["-h"] `shouldBe` ShowHelp

  describe "programPath" $ do
    it "puts ./ before a bare name" $
      programPath "hello.stoat" `shouldBe` "./hello"

    it "puts ./ before a relative path" $
      programPath "dir/hello.stoat" `shouldBe` "./dir/hello"

    it "keeps an absolute path" $
      programPath "/tmp/hello.stoat" `shouldBe` "/tmp/hello"

    it "normalises a leading ./ instead of doubling it" $
      programPath "./hello.stoat" `shouldBe` "./hello"
