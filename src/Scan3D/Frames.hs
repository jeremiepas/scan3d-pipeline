-- | Frame extraction: decode a video to sharp, distinct frames with @ffmpeg@.
--
-- The video is decoded with @ffmpeg@ through "System.Process.Argv" (an argument vector, never a
-- shell). The @fps@ filter resamples the video to the target rate (see the ffmpeg filters
-- documentation, \"fps\"), and the frames are written as 8-bit grayscale binary PGM images
-- (@-pix_fmt gray@, one @frame_NNNNNN.pgm@ per frame) into the working directory of the
-- 'VideoSource'. Each image is scaled to 'frameWidth' pixels wide, so the score is cheap to compute.
module Scan3D.Frames
  ( Frame (..)
  , FrameSet (..)
  , FramesError (..)
  , frameWidth
  , extractFrames
  , renderFramesError
  , sourceIndex
  , laplacianVariance
  , parsePgm
  ) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Char (isDigit)
import Data.List (isPrefixOf, isSuffixOf, sort)
import Data.Text (Text)
import Data.Text qualified as T
import Scan3D.CLI.Probe (VideoMeta (..))
import Scan3D.VideoSource (VideoSource (..))
import System.Directory (doesFileExist, listDirectory, removeFile)
import System.FilePath ((</>))
import System.Process.Argv (End (..), Options (..), Result (..), defaultOptions, describeStartError, runWith)

-- | A kept frame.
data Frame = Frame
  { framePath :: FilePath
  -- ^ The image file, in the working directory.
  , frameIndex :: Int
  -- ^ The index of the frame in the source video (not in the decoded sequence).
  , frameScore :: Double
  -- ^ The sharpness: the variance of the Laplacian of the luma.
  }
  deriving stock (Eq, Show)

-- | The result of an extraction.
data FrameSet = FrameSet
  { fsFrames :: [Frame]
  -- ^ The kept frames, in video order.
  , fsDropped :: Int
  -- ^ The number of frames dropped.
  }
  deriving stock (Eq, Show)

-- | Why an extraction failed. Every case carries the path of the source.
data FramesError
  = -- | The source does not exist.
    SourceMissing FilePath
  | -- | @ffmpeg@ could not be started; carries the path and the reason.
    DecoderUnavailable FilePath Text
  | -- | @ffmpeg@ could not decode the source; carries the path and the reason.
    SourceUnreadable FilePath Text
  deriving stock (Eq, Show)

-- | The text shown to the user for a 'FramesError'.
renderFramesError :: FramesError -> Text
renderFramesError = \case
  SourceMissing p -> "the video does not exist: " <> T.pack p
  DecoderUnavailable p why -> "cannot decode " <> T.pack p <> ": " <> why
  SourceUnreadable p why -> "cannot read " <> T.pack p <> ": " <> why

-- | The width, in pixels, of the decoded images.
frameWidth :: Int
frameWidth = 320

-- | The index in the source video of the @k@-th decoded frame. The arguments are the source rate,
-- the target rate and @k@; the result is @floor (k * source / target)@.
sourceIndex :: Double -> Double -> Int -> Int
sourceIndex sourceFps targetFps k
  | targetFps <= 0 = 0
  | otherwise = floor (fromIntegral k * sourceFps / targetFps + 1e-9)

-- | The variance of the 4-neighbour Laplacian over the interior of a grid of luma values.
-- The arguments are the width, the height and the pixels in row-major order. A grid smaller than
-- 3x3 has no interior and scores 0.
laplacianVariance :: Int -> Int -> ByteString -> Double
laplacianVariance w h px
  | w < 3 || h < 3 || B.length px < w * h = 0
  | otherwise = fromIntegral (n * s2 - s1 * s1) / (fromIntegral n * fromIntegral n)
  where
    at x y = fromIntegral (B.index px (y * w + x)) :: Int
    lap x y = 4 * at x y - at (x - 1) y - at (x + 1) y - at x (y - 1) - at x (y + 1)
    n = (w - 2) * (h - 2)
    (s1, s2) = go 1 1 0 0
    go !x !y !a !b
      | y >= h - 1 = (a, b)
      | x >= w - 1 = go 1 (y + 1) a b
      | otherwise = let l = lap x y in go (x + 1) y (a + l) (b + l * l)

-- | Decode a binary PGM (@P5@, 8 bits): the width, the height and the pixels.
parsePgm :: ByteString -> Either String (Int, Int, ByteString)
parsePgm bs = do
  (magic, r0) <- token bs
  if magic /= "P5" then Left "not a binary PGM" else pure ()
  (ws, r1) <- token r0
  (hs, r2) <- token r1
  (ms, r3) <- token r2
  w <- num ws
  h <- num hs
  m <- num ms :: Either String Int
  if m > 255 then Left "not an 8-bit PGM" else pure ()
  let px = B.drop 1 r3
  if B.length px < w * h then Left "truncated PGM" else Right (w, h, B.take (w * h) px)
  where
    token s =
      let (t, r) = BC.break (`elem` (" \t\r\n" :: String)) (BC.dropWhile (`elem` (" \t\r\n" :: String)) s)
       in if B.null t then Left "truncated PGM header" else Right (t, r)
    num t = if BC.all isDigit t then Right (read (BC.unpack t)) else Left "bad PGM header"

-- | Decode a video at a target rate, in frames per second (10 minutes at most).
-- The frames are written into 'vsWorkDir' (any earlier @frame_*.pgm@ there is removed first).
-- The result keeps every decoded frame; it fails with an error naming the source when the video
-- is missing or cannot be decoded.
extractFrames :: Double -> VideoSource -> IO (Either FramesError FrameSet)
extractFrames rate src = do
  let path = vsPath src
      dir = vsWorkDir src
  exists <- doesFileExist path
  if not exists
    then pure (Left (SourceMissing path))
    else do
      old <- listDirectory dir
      mapM_ (removeFile . (dir </>)) (filter isFrameFile old)
      r <-
        runWith
          defaultOptions {timeLimitSeconds = Just 600}
          [ "ffmpeg", "-nostdin", "-v", "error", "-y"
          , "-i", "file:" <> T.pack path
          , "-vf", "fps=" <> T.pack (show rate) <> ",scale=" <> T.pack (show frameWidth) <> ":-2"
          , "-pix_fmt", "gray"
          , "-start_number", "0"
          , T.pack (dir </> "frame_%06d.pgm")
          ]
      case r of
        Left e -> pure (Left (DecoderUnavailable path (describeStartError e)))
        Right (Result TimedOut _ _) -> pure (Left (SourceUnreadable path "timed out"))
        Right (Result (Exited n) _ err)
          | n /= 0 ->
              pure (Left (SourceUnreadable path (nonEmpty ("ffmpeg exited with " <> T.pack (show n)) (T.strip err))))
          | otherwise -> do
              files <- sort . filter isFrameFile <$> listDirectory dir
              scored <- mapM (readFrame dir) (zip [0 ..] files)
              pure $ case sequence scored of
                Left why -> Left (SourceUnreadable path (T.pack why))
                Right fs -> Right (FrameSet fs 0)
  where
    fps = vmFps (vsMeta src)
    isFrameFile f = "frame_" `isPrefixOf` f && ".pgm" `isSuffixOf` f
    nonEmpty d t = if T.null t then d else t
    readFrame dir (k, f) = do
      bytes <- B.readFile (dir </> f)
      pure $ case parsePgm bytes of
        Left why -> Left (f <> ": " <> why)
        Right (w, h, px) -> Right (Frame (dir </> f) (sourceIndex fps rate k) (laplacianVariance w h px))
