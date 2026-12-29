-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | Tests of the 'VideoSource' record and its decoder.
module Scan3D.VideoSourceSpec (spec) where

import Data.Aeson (eitherDecode, encode)
import Data.Either (isLeft)
import Scan3D.CLI.Probe (VideoMeta (..))
import Scan3D.VideoSource
import Test.Hspec

-- | A source to round-trip.
source :: VideoSource
source =
  VideoSource
    { vsPath = "/videos/scan.mp4"
    , vsMeta = VideoMeta {vmDuration = 10.5, vmCodec = "h264", vmWidth = 1920, vmHeight = 1080, vmFps = 29.97, vmRotation = 90}
    , vsWorkDir = "/tmp/scan"
    }

-- | The round-trip of a 'VideoSource'.
spec :: Spec
spec = describe "VideoSource" $ do
  it "survives a round-trip through JSON" $
    eitherDecode (encode source) `shouldBe` Right source
  it "is decoded from its text" $
    decodeVideoSource "{\"path\":\"a.mp4\",\"workDir\":\"w\",\"meta\":{\"duration\":1,\"codec\":\"h264\",\"width\":2,\"height\":3,\"fps\":30,\"rotation\":0}}"
      `shouldBe` Right (VideoSource "a.mp4" (VideoMeta 1 "h264" 2 3 30 0) "w")
  it "refuses a text without the meta" $
    decodeVideoSource "{\"path\":\"a.mp4\",\"workDir\":\"w\"}" `shouldSatisfy` isLeft
