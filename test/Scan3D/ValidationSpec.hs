-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | Tests of the scan validation.
module Scan3D.ValidationSpec (spec) where

import Data.Either (isRight)
import Data.Text qualified as T
import Scan3D.CLI.Probe (VideoMeta (..))
import Scan3D.Validation
import Test.Hspec

-- | A valid video, to be altered by each case.
good :: VideoMeta
good = VideoMeta {vmDuration = 10, vmCodec = "h264", vmWidth = 1920, vmHeight = 1080, vmFps = 30, vmRotation = 0}

-- | Thresholds of 2 s and 640x480.
th :: Thresholds
th = Thresholds {minDuration = 2, minWidth = 640, minHeight = 480}

-- | The rendered text of a refusal, empty for an accepted video.
rendered :: Either ValidationError VideoMeta -> T.Text
rendered = either renderValidationError (const "")

-- | The scenarios of the requirement "Scan validation".
spec :: Spec
spec = describe "validate" $ do
  it "refuses a video of 0.5 s, naming the duration" $ do
    let r = validate th good {vmDuration = 0.5}
    r `shouldBe` Left (DurationTooShort 0.5 2)
    rendered r `shouldSatisfy` T.isInfixOf "duration 0.5"
  it "accepts the bounds and a good video" $ do
    validate th good {vmDuration = 2} `shouldSatisfy` isRight
    validate th good {vmWidth = 640, vmHeight = 480} `shouldSatisfy` isRight
    validate th good `shouldBe` Right good
  it "refuses a duration just under the minimum" $
    validate th good {vmDuration = 1.999} `shouldBe` Left (DurationTooShort 1.999 2)
  it "refuses a width too low, naming the width" $ do
    let r = validate th good {vmWidth = 639}
    r `shouldBe` Left (WidthTooLow 639 640)
    rendered r `shouldSatisfy` T.isInfixOf "width 639"
  it "refuses a height too low, naming the height" $ do
    let r = validate th good {vmHeight = 479}
    r `shouldBe` Left (HeightTooLow 479 480)
    rendered r `shouldSatisfy` T.isInfixOf "height 479"
  it "refuses a video with no usable frame" $ do
    validate th good {vmFps = 0} `shouldBe` Left (NoUsableFrame 0 0)
    validate th {minDuration = 0} good {vmDuration = 0.01} `shouldBe` Left (NoUsableFrame 0 30)
    rendered (validate th good {vmFps = 0}) `shouldSatisfy` T.isInfixOf "frames"
  it "reports the first failing field in the order duration, width" $
    validate th good {vmDuration = 0.5, vmWidth = 100} `shouldBe` Left (DurationTooShort 0.5 2)
