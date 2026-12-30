-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | The entry of the pipeline: a probed video, with the directory where the stages write.
--
-- A 'VideoSource' is written as JSON, so that a stage can hand it to the next one.
-- Frame extraction takes a 'VideoSource' as its input: it decodes the video at 'vsPath'
-- and writes the frames into 'vsWorkDir'.
module Scan3D.VideoSource
  ( VideoSource (..)
  , decodeVideoSource
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict, object, withObject, (.:), (.=))
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Scan3D.CLI.Probe (VideoMeta (..))

-- | A video to scan.
data VideoSource = VideoSource
  { vsPath :: FilePath
  -- ^ The path of the video file.
  , vsMeta :: VideoMeta
  -- ^ The metadata read by the probe.
  , vsWorkDir :: FilePath
  -- ^ The working directory of the stages.
  }
  deriving stock (Eq, Show)

instance ToJSON VideoSource where
  toJSON (VideoSource p m w) =
    object
      [ "path" .= p
      , "workDir" .= w
      , "meta"
          .= object
            [ "duration" .= vmDuration m
            , "codec" .= vmCodec m
            , "width" .= vmWidth m
            , "height" .= vmHeight m
            , "fps" .= vmFps m
            , "rotation" .= vmRotation m
            ]
      ]

instance FromJSON VideoSource where
  parseJSON = withObject "VideoSource" $ \o -> do
    p <- o .: "path"
    w <- o .: "workDir"
    m <- o .: "meta" >>= withObject "VideoMeta" (\mo ->
      VideoMeta <$> mo .: "duration" <*> mo .: "codec" <*> mo .: "width"
        <*> mo .: "height" <*> mo .: "fps" <*> mo .: "rotation")
    pure (VideoSource p m w)

-- | Decode the JSON text of a 'VideoSource'.
decodeVideoSource :: Text -> Either String VideoSource
decodeVideoSource = eitherDecodeStrict . encodeUtf8
