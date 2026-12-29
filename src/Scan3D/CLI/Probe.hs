-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | Read the metadata of a video file with @ffprobe@, through "System.Process.Argv" (an argument
-- vector, never a shell).
--
-- The output is the JSON of @ffprobe -print_format json -show_streams -show_format@ (see the ffprobe
-- documentation, \"Writers: json\"). The rotation comes from the @rotation@ field of the
-- @side_data_list@ of the stream (recent ffmpeg) or from the @rotate@ tag (older ffmpeg).
--
-- The two sources use opposite directions. The @rotate@ tag is the clockwise rotation to apply on
-- display. The @rotation@ of the @display_matrix@ side data comes from @av_display_rotation_get@ and
-- is counter-clockwise (see the @display_matrix@ documentation of libavutil). Both are converted to
-- the clockwise rotation, so one file gives the same 'vmRotation' with any ffmpeg version.
module Scan3D.CLI.Probe
  ( VideoMeta (..)
  , Stream (..)
  , ProbeError (..)
  , probe
  , classifyProbe
  , parseProbeOutput
  , renderProbeError
  ) where

import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict, withObject, (.:?))
import Data.Aeson.Types (Parser)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Scientific (toRealFloat)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Read qualified as TR
import System.Directory (doesFileExist)
import System.Process.Argv (End (..), Options (..), Result (..), StartError (..), defaultOptions, describeStartError, runWith)

-- | The metadata of a video.
data VideoMeta = VideoMeta
  { vmDuration :: Double
  -- ^ The duration, in seconds.
  , vmCodec :: Text
  -- ^ The name of the video codec, such as @h264@.
  , vmWidth :: Int
  -- ^ The width of the coded frame, in pixels (before the rotation).
  , vmHeight :: Int
  -- ^ The height of the coded frame, in pixels (before the rotation).
  , vmFps :: Double
  -- ^ The frame rate, in frames per second.
  , vmRotation :: Int
  -- ^ The clockwise rotation to apply on display, in degrees, from 0 to 359.
  }
  deriving stock (Eq, Show)

-- | A stream of a probed file, as far as the probe needs it. It is exposed for the tests.
data Stream = Stream
  { streamIsVideo :: Bool
  -- ^ Whether the @codec_type@ of the stream is @video@ and it is not a cover picture
  -- (@disposition.attached_pic@).
  , streamMeta :: VideoMeta
  -- ^ Its metadata; a field @ffprobe@ did not give is 0, or @unknown@ for the codec.
  }
  deriving stock (Eq, Show)

-- | Why a probe failed. Every case carries the path of the file.
data ProbeError
  = -- | The file does not exist.
    MissingFile FilePath
  | -- | @ffprobe@ could not be started; carries the path and the reason.
    ProbeToolUnavailable FilePath Text
  | -- | @ffprobe@ could not read the file, or gave no video stream; carries the path and the reason.
    Unreadable FilePath Text
  deriving stock (Eq, Show)

-- | The text shown to the user for a 'ProbeError'.
renderProbeError :: ProbeError -> Text
renderProbeError = \case
  MissingFile p -> "the file does not exist: " <> T.pack p
  ProbeToolUnavailable p why -> "cannot probe " <> T.pack p <> ": " <> why
  Unreadable p why -> "cannot read " <> T.pack p <> ": " <> why

-- | Probe a video file with @ffprobe@ (30 seconds at most).
probe :: FilePath -> IO (Either ProbeError VideoMeta)
probe path = do
  exists <- doesFileExist path
  if not exists
    then pure (Left (MissingFile path))
    else do
      r <-
        runWith
          defaultOptions {timeLimitSeconds = Just 30}
          ["ffprobe", "-v", "error", "-print_format", "json", "-show_streams", "-show_format", "file:" <> T.pack path]
      pure $ classifyProbe path True r $ case r of
        Right (Result (Exited 0) out _) -> parseProbeOutput out
        _ -> Left "ffprobe gave no output"

-- | Decide the outcome of a probe. The arguments are the path, whether the file exists, how @ffprobe@
-- ran, and the streams decoded from its output (or the reason why they could not be decoded).
-- It is exposed for the tests.
--
-- A missing file wins over everything else. A non-zero exit is never a success.
classifyProbe :: FilePath -> Bool -> Either StartError Result -> Either String [Stream] -> Either ProbeError VideoMeta
classifyProbe path exists started streams
  | not exists = Left (MissingFile path)
  | otherwise = case started of
      Left e -> Left (ProbeToolUnavailable path (describeStartError e))
      Right (Result TimedOut _ _) -> Left (Unreadable path "timed out")
      Right (Result (Exited n) _ err)
        | n /= 0 -> Left (Unreadable path (nonEmpty ("ffprobe exited with " <> T.pack (show n)) (T.strip err)))
        | otherwise -> case streams of
            Left why -> Left (Unreadable path ("cannot decode the output of ffprobe: " <> T.pack why))
            Right ss -> case filter streamIsVideo ss of
              [] -> Left (Unreadable path "no video stream")
              s : _ -> Right (streamMeta s)
  where
    nonEmpty d t = if T.null t then d else t

-- | Decode the JSON output of @ffprobe@ into its streams.
parseProbeOutput :: Text -> Either String [Stream]
parseProbeOutput t = unProbed <$> eitherDecodeStrict (encodeUtf8 t)

newtype Probed = Probed {unProbed :: [Stream]}

instance FromJSON Probed where
  parseJSON = withObject "ffprobe output" $ \o -> do
    fmt <- o .:? "format"
    fmtDuration <- case fmt of
      Just f -> withObject "format" (\fo -> (>>= readNumber) <$> fo .:? "duration") f
      Nothing -> pure Nothing
    ss <- fromMaybe [] <$> o .:? "streams"
    Probed <$> traverse (parseStream (fromMaybe 0 fmtDuration)) ss

-- | A number that @ffprobe@ writes as a JSON number or as a string.
readNumber :: Value -> Maybe Double
readNumber = \case
  Number n -> Just (toRealFloat n)
  String s -> either (const Nothing) (Just . fst) (TR.double s)
  _ -> Nothing

-- | A frame rate written as @30/1@, or as a plain number; 0 when it is unknown.
readRate :: Text -> Double
readRate s = case T.splitOn "/" s of
  [n, d] -> case (TR.double n, TR.double d) of
    (Right (a, _), Right (b, _)) | b /= 0 -> a / b
    _ -> 0
  _ -> fromMaybe 0 (readNumber (String s))

parseStream :: Double -> Value -> Parser Stream
parseStream fmtDuration = withObject "stream" $ \o -> do
  kind <- o .:? "codec_type"
  codec <- o .:? "codec_name"
  w <- o .:? "width"
  h <- o .:? "height"
  rfr <- o .:? "r_frame_rate"
  afr <- o .:? "avg_frame_rate"
  dur <- (>>= readNumber) <$> o .:? "duration"
  tags <- o .:? "tags"
  disposition <- o .:? "disposition"
  attached <- case disposition of
    Just dv -> withObject "disposition" (\d -> (>>= readNumber) <$> d .:? "attached_pic") dv
    Nothing -> pure Nothing
  sides <- fromMaybe [] <$> o .:? "side_data_list"
  tagRot <- case tags of
    Just tv -> withObject "tags" (\to -> (>>= readNumber) <$> to .:? "rotate") tv
    Nothing -> pure Nothing
  sideRots <- traverse (withObject "side data" (\so -> (>>= readNumber) <$> so .:? "rotation")) (sides :: [Value])
  let rate = case filter (> 0) (map readRate (mapMaybe id [afr, rfr])) of
        r : _ -> r
        [] -> 0
      -- The side data is counter-clockwise, the tag is clockwise: both become clockwise.
      rot = case map negate (mapMaybe id (toList sideRots)) ++ toList tagRot of
        r : _ -> ((round r :: Int) `mod` 360 + 360) `mod` 360
        [] -> 0
  pure
    Stream
      { streamIsVideo = kind == Just ("video" :: Text) && attached /= Just 1
      , streamMeta =
          VideoMeta
            { vmDuration = fromMaybe fmtDuration dur
            , vmCodec = fromMaybe "unknown" codec
            , vmWidth = fromMaybe 0 w
            , vmHeight = fromMaybe 0 h
            , vmFps = rate
            , vmRotation = rot
            }
      }
