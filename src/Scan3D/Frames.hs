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
  , extractFramesWith
  , defaultMotionThreshold
  , frameDistance
  , dedupBy
  , renderFramesError
  , sourceIndex
  , laplacianVariance
  , parsePgm
  , frameSetFile
  , writeFrameSet
  , readFrameSet
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeFileStrict, encodeFile, object, withObject, (.:), (.=))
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

instance ToJSON Frame where
  toJSON (Frame p i s) = object ["path" .= p, "index" .= i, "score" .= s]

instance FromJSON Frame where
  parseJSON = withObject "Frame" $ \o -> Frame <$> o .: "path" <*> o .: "index" <*> o .: "score"

instance ToJSON FrameSet where
  toJSON (FrameSet fs d) = object ["frames" .= fs, "dropped" .= d]

instance FromJSON FrameSet where
  parseJSON = withObject "FrameSet" $ \o -> FrameSet <$> o .: "frames" <*> o .: "dropped"

-- | The name of the file that holds a 'FrameSet', in the working directory.
frameSetFile :: FilePath
frameSetFile = "frames.json"

-- | Write a 'FrameSet' as JSON to @frames.json@ in the given working directory. Returns the path
-- of the file written.
writeFrameSet :: FilePath -> FrameSet -> IO FilePath
writeFrameSet dir fs = do
  let file = dir </> frameSetFile
  encodeFile file fs
  pure file

-- | Read the 'FrameSet' written by 'writeFrameSet' from the given working directory. A missing or
-- malformed file is a @Left@ carrying the reason.
readFrameSet :: FilePath -> IO (Either String FrameSet)
readFrameSet dir = do
  let file = dir </> frameSetFile
  exists <- doesFileExist file
  if exists then eitherDecodeFileStrict file else pure (Left ("no frame set: " <> file))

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

-- | The default minimum distance, in 'frameDistance' units, between a frame and the last kept one.
defaultMotionThreshold :: Double
defaultMotionThreshold = 1

-- | The mean absolute difference of two grids of luma values, in grey levels (0 to 255). Only the
-- common prefix of the two grids is compared; two empty grids are at distance 0.
frameDistance :: ByteString -> ByteString -> Double
frameDistance a b
  | n == 0 = 0
  | otherwise = fromIntegral total / fromIntegral n
  where
    n = min (B.length a) (B.length b)
    total = foldl' (+) 0 (B.zipWith (\x y -> abs (fromIntegral x - fromIntegral y)) a b) :: Int

-- | Drop every item that is closer than the threshold to the last /kept/ item (not to the previous
-- input). The first item is always kept. Returns the kept items, in order, and the number dropped.
dedupBy :: (a -> a -> Double) -> Double -> [a] -> ([a], Int)
dedupBy _ _ [] = ([], 0)
dedupBy dist m (x : xs) = go x xs [x] 0
  where
    go _ [] acc d = (reverse acc, d)
    go lastKept (y : ys) acc d
      | dist lastKept y >= m = go y ys (y : acc) d
      | otherwise = go lastKept ys acc (d + 1)

-- | 'extractFramesWith' with 'defaultMotionThreshold'.
extractFrames :: Double -> VideoSource -> IO (Either FramesError FrameSet)
extractFrames = extractFramesWith defaultMotionThreshold

-- | Decode a video at a target rate, in frames per second (10 minutes at most).
-- The frames are written into 'vsWorkDir' (any earlier @frame_*.pgm@ there is removed first).
-- A frame whose distance to the last kept frame is below the motion threshold (the first
-- argument) is dropped, its file is removed and it counts in 'fsDropped'. It fails with an error
-- naming the source when the video is missing or cannot be decoded.
extractFramesWith :: Double -> Double -> VideoSource -> IO (Either FramesError FrameSet)
extractFramesWith motion rate src = do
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
              case sequence scored of
                Left why -> pure (Left (SourceUnreadable path (T.pack why)))
                Right fs -> do
                  let (kept, dropped) = dedupBy (\a b -> frameDistance (snd a) (snd b)) motion fs
                      keptPaths = map (framePath . fst) kept
                  mapM_ (removeFile . framePath . fst) (filter ((`notElem` keptPaths) . framePath . fst) fs)
                  pure (Right (FrameSet (map fst kept) dropped))
  where
    fps = vmFps (vsMeta src)
    isFrameFile f = "frame_" `isPrefixOf` f && ".pgm" `isSuffixOf` f
    nonEmpty d t = if T.null t then d else t
    readFrame dir (k, f) = do
      bytes <- B.readFile (dir </> f)
      pure $ case parsePgm bytes of
        Left why -> Left (f <> ": " <> why)
        Right (w, h, px) -> Right (Frame (dir </> f) (sourceIndex fps rate k) (laplacianVariance w h px), px)
