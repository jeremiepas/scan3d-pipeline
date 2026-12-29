-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | Validation that a probed video can produce a scan.
module Scan3D.Validation
  ( Thresholds (..)
  , defaultThresholds
  , ValidationError (..)
  , validate
  , renderValidationError
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Scan3D.CLI.Probe (VideoMeta (..))

-- | The configured minimums a video must reach. Every bound is inclusive. The width and the height
-- are those of the coded frame, before the rotation: a portrait video coded as 480x640 is refused by
-- the default thresholds, while 1920x1080 with a rotation of 90 is accepted.
data Thresholds = Thresholds
  { minDuration :: Double
  -- ^ The minimum duration, in seconds.
  , minWidth :: Int
  -- ^ The minimum width, in pixels.
  , minHeight :: Int
  -- ^ The minimum height, in pixels.
  }
  deriving stock (Eq, Show)

-- | The default thresholds: 2 seconds and 640x480.
defaultThresholds :: Thresholds
defaultThresholds = Thresholds {minDuration = 2, minWidth = 640, minHeight = 480}

-- | Why a video was refused. Each case carries the name of the field and the value that failed.
data ValidationError
  = -- | The duration (field @duration@, in seconds) is under the minimum; carries the value and the minimum.
    DurationTooShort Double Double
  | -- | The width (field @width@) is under the minimum; carries the value and the minimum.
    WidthTooLow Int Int
  | -- | The height (field @height@) is under the minimum; carries the value and the minimum.
    HeightTooLow Int Int
  | -- | There is no usable frame (field @frames@); carries the estimated frame count and the frame rate.
    NoUsableFrame Int Double
  deriving stock (Eq, Show)

-- | Validate a probed video. The checks run in the order duration, width, height, frames, and the
-- first failing one is reported. A video that passes is returned unchanged.
validate :: Thresholds -> VideoMeta -> Either ValidationError VideoMeta
validate t m
  | vmDuration m < minDuration t = Left (DurationTooShort (vmDuration m) (minDuration t))
  | vmWidth m < minWidth t = Left (WidthTooLow (vmWidth m) (minWidth t))
  | vmHeight m < minHeight t = Left (HeightTooLow (vmHeight m) (minHeight t))
  | frames < 1 = Left (NoUsableFrame frames (vmFps m))
  | otherwise = Right m
  where
    frames :: Int
    frames = if vmFps m <= 0 then 0 else floor (vmDuration m * vmFps m)

-- | The text shown to the user for a 'ValidationError'; it names the field and the value.
renderValidationError :: ValidationError -> Text
renderValidationError = \case
  DurationTooShort v lo -> "duration " <> shown v <> " s is under the minimum of " <> shown lo <> " s"
  WidthTooLow v lo -> "width " <> shown v <> " is under the minimum of " <> shown lo
  HeightTooLow v lo -> "height " <> shown v <> " is under the minimum of " <> shown lo
  NoUsableFrame n fps -> "frames: no usable frame (estimated " <> shown n <> ", frame rate " <> shown fps <> ")"
  where
    shown :: Show a => a -> Text
    shown = T.pack . show
