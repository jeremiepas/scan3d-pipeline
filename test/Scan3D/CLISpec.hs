-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | Tests of the sub-command parser of @scan3d@.
module Scan3D.CLISpec (spec) where

import Data.Text qualified as T
import Scan3D.CLI
import Test.Hspec

-- | The scenarios of the requirement "Sub-command dispatch".
spec :: Spec
spec = describe "parseCommand" $ do
  it "refuses an unknown sub-command, naming it and listing the valid ones" $ do
    let r = parseCommand ["bogus"]
    r `shouldBe` Left (UnknownCommand "bogus" validCommands)
    either renderCliError (const "") r `shouldSatisfy` \t ->
      "bogus" `T.isInfixOf` t && all (`T.isInfixOf` t) ["probe", "frames", "reconstruct", "clean", "openscad", "scan"]
  it "is case-sensitive" $
    parseCommand ["Probe"] `shouldBe` Left (UnknownCommand "Probe" validCommands)
  it "refuses an empty argument list" $
    parseCommand [] `shouldBe` Left (MissingCommand validCommands)
  it "accepts probe with a path" $
    parseCommand ["probe", "a.mp4"] `shouldBe` Right (CmdProbe "a.mp4")
  it "accepts each other sub-command with a valid argument vector" $ do
    parseCommand ["frames", "a.mp4", "w"] `shouldBe` Right (CmdFrames "a.mp4" "w")
    parseCommand ["reconstruct", "w"] `shouldBe` Right (CmdReconstruct "w")
    parseCommand ["clean", "w"] `shouldBe` Right (CmdClean "w")
    parseCommand ["openscad", "w"] `shouldBe` Right (CmdOpenScad "w")
    parseCommand ["scan", "a.mp4", "w"] `shouldBe` Right (CmdScan "a.mp4" "w")
  it "refuses a known sub-command with the wrong arguments" $ do
    parseCommand ["scan", "a.mp4"] `shouldBe` Left (BadArguments "scan")
    parseCommand ["clean"] `shouldBe` Left (BadArguments "clean")
  it "refuses probe without a path or with an extra one" $ do
    parseCommand ["probe"] `shouldBe` Left (BadArguments "probe")
    parseCommand ["probe", "a.mp4", "extra"] `shouldBe` Left (BadArguments "probe")
