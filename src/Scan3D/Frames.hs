-- | Frame extraction: decode a video to sharp, distinct frames with @ffmpeg@.
--
-- The video is decoded with @ffmpeg@ through "System.Process.Argv" (an argument vector, never a
-- shell). The @select@ filter keeps the frames chosen by 'keepsFrame' (see the ffmpeg filters
-- documentation, \"select\"), by their index in the source and not by their timestamp, so that
-- 'sourceIndexes' gives the exact source index of each kept frame. (The @fps@ filter was not used:
-- the frame it picks for an output instant depends on the container's rounded timestamps, and is
-- not the nearest one.) One decoding writes two images per selected frame into the working
-- directory of the 'VideoSource' (@-fps_mode passthrough@ so ffmpeg neither drops nor duplicates
-- one): @frame_NNNNNN.jpg@, in colour at the resolution of the video, which 'framePath' names and
-- the reconstruction reads, and @frame_NNNNNN.pgm@ ('scoreImage'), an 8-bit grayscale binary PGM
-- scaled to 'frameWidth' pixels wide, from which the score and the motion distance are cheap to
-- compute. The decoder also auto-rotates the
-- video, so 'vmRotation' is ignored on purpose. The tests check the index of each kept frame against
-- its decoded content, with the ffmpeg of the project's devenv shell.
module Scan3D.Frames
  ( Frame (..)
  , FrameSet (..)
  , FramesError (..)
  , FramesOptions (..)
  , defaultFramesOptions
  , frameWidth
  , extractFrames
  , extractFramesWith
  , defaultMotionThreshold
  , defaultSharpnessThreshold
  , sharpFilter
  , sharpFilterBy
  , frameDistance
  , dedupBy
  , renderFramesError
  , sourceIndex
  , sourceIndexes
  , keepsFrame
  , laplacianVariance
  , parsePgm
  , frameSetFile
  , scoreImage
  , writeFrameSet
  , readFrameSet
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeFileStrict, encodeFile, object, withObject, (.:), (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Char (isDigit)
import Data.List (isPrefixOf, isSuffixOf, partition, sort)
import Data.Text (Text)
import Data.Text qualified as T
import Scan3D.CLI.Probe (VideoMeta (..))
import Scan3D.VideoSource (VideoSource (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory, removeFile)
import System.FilePath (makeRelative, replaceExtension, (</>))
import System.Process.Argv (End (..), Options (..), Result (..), defaultOptions, describeStartError, runWith)

-- | A kept frame.
data Frame = Frame
  { framePath :: FilePath
  -- ^ The image file, in colour at the resolution of the video: the working directory joined to
  -- its name, @frame_NNNNNN.jpg@. Its small grayscale copy is 'scoreImage'.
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
  -- ^ The number of frames dropped, as blurred or as near-duplicates.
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

-- | The small grayscale image a frame was scored on, next to its colour image: the path of a
-- 'framePath' with the extension @.pgm@ (read it with 'parsePgm').
scoreImage :: FilePath -> FilePath
scoreImage f = replaceExtension f "pgm"

-- | The name of the file that holds a 'FrameSet', in the working directory.
frameSetFile :: FilePath
frameSetFile = "frames.json"

-- | Write a 'FrameSet' as JSON to @frames.json@ in the given working directory. Returns the path
-- of the file written. The frame paths are stored relative to the working directory (the file
-- name), so the file stays valid whatever the directory the reader runs from.
writeFrameSet :: FilePath -> FrameSet -> IO FilePath
writeFrameSet dir (FrameSet fs d) = do
  let file = dir </> frameSetFile
  encodeFile file (FrameSet [f {framePath = makeRelative dir (framePath f)} | f <- fs] d)
  pure file

-- | Read the 'FrameSet' written by 'writeFrameSet' from the given working directory. A missing or
-- malformed file is a @Left@ carrying the reason. The frame paths are resolved against the
-- working directory.
readFrameSet :: FilePath -> IO (Either String FrameSet)
readFrameSet dir = do
  let file = dir </> frameSetFile
  exists <- doesFileExist file
  if exists
    then fmap (\(FrameSet fs d) -> FrameSet [f {framePath = dir </> framePath f} | f <- fs] d) <$> eitherDecodeFileStrict file
    else pure (Left ("no frame set: " <> file))

-- | Why an extraction failed. Every case but 'InvalidRate' carries the path of the source.
-- A target rate above the source rate is not an error: every frame is kept.
data FramesError
  = -- | The source does not exist.
    SourceMissing FilePath
  | -- | @ffmpeg@ could not be started; carries the path and the reason.
    DecoderUnavailable FilePath Text
  | -- | @ffmpeg@ could not decode the source; carries the path and the reason.
    SourceUnreadable FilePath Text
  | -- | The target rate is not a positive finite number of frames per second.
    InvalidRate Double
  | -- | The rate of the source (@vmFps@) is not a positive finite number; carries the path and the rate.
    InvalidSourceRate FilePath Double
  deriving stock (Eq, Show)

-- | The text shown to the user for a 'FramesError'.
renderFramesError :: FramesError -> Text
renderFramesError = \case
  SourceMissing p -> "the video does not exist: " <> T.pack p
  DecoderUnavailable p why -> "cannot decode " <> T.pack p <> ": " <> why
  SourceUnreadable p why -> "cannot read " <> T.pack p <> ": " <> why
  InvalidRate r -> "the target rate must be a positive number of frames per second, got " <> T.pack (show r)
  InvalidSourceRate p r -> "the frame rate of " <> T.pack p <> " must be a positive number of frames per second, got " <> T.pack (show r)

-- | The width, in pixels, of the decoded images. A constant on purpose, not a 'FramesOptions' field;
-- it is part of the stable API.
frameWidth :: Int
frameWidth = 320

-- | Whether the source frame @n@ (counted from 0) is kept at a target rate: the frame is kept when
-- the window of source frames @[n - 1/2, n + 1/2)@ holds a multiple of @source / target@, that is
-- when @ceil((n + 0.5) * target / source) > ceil((n - 0.5) * target / source)@. This is the very
-- expression the @select@ filter evaluates in 'extractFramesWith', with the same operations in the
-- same order, so the two agree. It keeps the frame nearest each output instant, and at a target
-- rate at or above the source rate it keeps every frame.
keepsFrame :: Double -> Double -> Int -> Bool
keepsFrame sourceFps targetFps n =
  ceiling ((fromIntegral n + 0.5) * targetFps / sourceFps) > (ceiling ((fromIntegral n - 0.5) * targetFps / sourceFps) :: Integer)

-- | The indexes in the source video of the decoded frames, in order. The arguments are the source
-- rate and the target rate. The frames are selected by their index (see 'keepsFrame'), not by their
-- timestamp, so the indexes are exact whatever the container, and a variable-frame-rate video is
-- sampled at the probed average rate. A rate that is not a positive finite number (zero,
-- negative, infinite or NaN) gives an infinite list of 0.
sourceIndexes :: Double -> Double -> [Int]
sourceIndexes sourceFps targetFps
  | not (positiveFinite sourceFps && positiveFinite targetFps) = repeat 0
  | otherwise = filter (keepsFrame sourceFps targetFps) [0 ..]

positiveFinite :: Double -> Bool
positiveFinite x = x > 0 && not (isInfinite x)

-- | The index in the source video of the @k@-th decoded frame: the @k@-th element of
-- 'sourceIndexes' (it takes a time linear in @k@).
sourceIndex :: Double -> Double -> Int -> Int
sourceIndex sourceFps targetFps k = sourceIndexes sourceFps targetFps !! k

-- | The variance of the 4-neighbour Laplacian over the interior of a grid of luma values.
-- The arguments are the width, the height and the pixels in row-major order. A grid smaller than
-- 3x3 has no interior and scores 0. The sums are exact whatever the size of the grid.
laplacianVariance :: Int -> Int -> ByteString -> Double
laplacianVariance w h px
  | w < 3 || h < 3 || B.length px < w * h = 0
  | otherwise = fromInteger (n * s2 - s1 * s1) / (fromInteger n * fromInteger n)
  where
    at x y = fromIntegral (B.index px (y * w + x)) :: Int
    lap x y = fromIntegral (4 * at x y - at (x - 1) y - at (x + 1) y - at x (y - 1) - at x (y + 1)) :: Integer
    n = fromIntegral (w - 2) * fromIntegral (h - 2) :: Integer
    (s1, s2) = go 1 1 0 0
    go !x !y !a !b
      | y >= h - 1 = (a, b)
      | x >= w - 1 = go 1 (y + 1) a b
      | otherwise = let l = lap x y in go (x + 1) y (a + l) (b + l * l)

-- | Decode a binary PGM (@P5@, 8 bits): the width, the height and the pixels. Part of the stable
-- API, for readers of the images a 'FrameSet' points to.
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
  if m < 1 || m > 255 then Left "not an 8-bit PGM" else pure ()
  let px = B.drop 1 r3
  -- The product is formed only once each side is known to fit the data, so it cannot overflow.
  if w > B.length px || h > B.length px || (w > 0 && h > B.length px `div` w)
    then Left "truncated PGM"
    else Right (w, h, B.take (w * h) px)
  where
    token s =
      let (t, r) = BC.break (`elem` (" \t\r\n" :: String)) (BC.dropWhile (`elem` (" \t\r\n" :: String)) s)
       in if B.null t then Left "truncated PGM header" else Right (t, r)
    num t
      | BC.all isDigit t && B.length t <= 9 = Right (read (BC.unpack t))
      | otherwise = Left "bad PGM header"

-- | The default minimum distance, in 'frameDistance' units, between a frame and the last kept one:
-- one grey level of mean absolute difference, a little above the noise that lossy compression
-- leaves between two frames of a still scene, so a repeated view is dropped and real camera
-- movement is kept.
defaultMotionThreshold :: Double
defaultMotionThreshold = 1

-- | The default minimum sharpness: a frame whose 'frameScore' is below it is dropped. The score is
-- a variance of Laplacian values in grey levels squared (grey levels run from 0 to 255), measured
-- on a 'frameWidth'-pixel-wide luma image, so it depends on the content. The value is a
-- conservative floor, not a tuned optimum: it drops the frames that are nearly featureless or
-- smeared by motion blur and keeps any frame with visible detail. Raise it through
-- 'foSharpnessThreshold' for a stricter filter.
defaultSharpnessThreshold :: Double
defaultSharpnessThreshold = 10

-- | The mean absolute difference of two grids of luma values, in grey levels (0 to 255). Only the
-- common prefix of the two grids is compared; two empty grids are at distance 0.
frameDistance :: ByteString -> ByteString -> Double
frameDistance a b
  | n == 0 = 0
  | otherwise = fromIntegral total / fromIntegral n
  where
    n = min (B.length a) (B.length b)
    total = sum (B.zipWith (\x y -> abs (fromIntegral x - fromIntegral y)) a b) :: Int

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

-- | Keep the items whose score is at least the threshold (an item exactly at it is kept). Returns
-- the kept items, in order, and the number dropped.
sharpFilterBy :: (a -> Double) -> Double -> [a] -> ([a], Int)
sharpFilterBy score t xs = let (kept, dropped) = partition ((>= t) . score) xs in (kept, length dropped)

-- | Drop the blurred frames: 'sharpFilterBy' 'frameScore'.
sharpFilter :: Double -> [Frame] -> ([Frame], Int)
sharpFilter = sharpFilterBy frameScore

-- | The options of an extraction.
data FramesOptions = FramesOptions
  { foRate :: Double
  -- ^ The target rate, in frames per second; must be positive.
  , foMotionThreshold :: Double
  -- ^ A frame closer than this ('frameDistance' units) to the last kept frame is dropped.
  , foSharpnessThreshold :: Double
  -- ^ A frame whose 'frameScore' is below this is dropped.
  }
  deriving stock (Eq, Show)

-- | The options for a target rate, with 'defaultMotionThreshold' and 'defaultSharpnessThreshold'.
defaultFramesOptions :: Double -> FramesOptions
defaultFramesOptions r = FramesOptions r defaultMotionThreshold defaultSharpnessThreshold

-- | 'extractFramesWith' with the default thresholds, at a target rate in frames per second.
extractFrames :: Double -> VideoSource -> IO (Either FramesError FrameSet)
extractFrames = extractFramesWith . defaultFramesOptions

-- | Decode a video (10 minutes at most). The working directory is created if it is missing. The
-- frames are written into 'vsWorkDir' (any earlier file named @frame_*.pgm@ or @frame_*.jpg@
-- there is removed first, whatever its origin), as a colour JPEG at the video's resolution and a
-- grayscale PGM 'frameWidth' pixels wide, both auto-rotated by ffmpeg
-- ('vmRotation' is ignored). A frame whose score is below the sharpness threshold is dropped
-- first, so a blurred frame is never the reference of the dedup; then a frame whose distance to
-- the last kept frame is below the motion threshold is dropped. Every dropped frame has its file
-- removed (both images) and counts in 'fsDropped'. It fails with an error naming the source when the video is
-- missing or cannot be decoded, and leaves no frame file behind; a non-positive rate is an
-- 'InvalidRate', and a source whose 'vmFps' is not positive an 'InvalidSourceRate'. A target rate
-- above the source rate keeps every frame, with no duplicate. The pixels of every decoded frame
-- are held in memory until the filters have run (320 by about 180 bytes per frame, so roughly
-- 1 GB for 10 minutes of 30 fps 16:9 video kept whole): use a target rate well below the source
-- rate on long videos. A @frames.json@ left by an earlier run is removed with the old frames, so
-- a failed run never leaves a stale frame set.
extractFramesWith :: FramesOptions -> VideoSource -> IO (Either FramesError FrameSet)
extractFramesWith opts src
  | not (positiveFinite rate) = pure (Left (InvalidRate rate))
  | not (positiveFinite fps) = pure (Left (InvalidSourceRate path fps))
  | otherwise = do
      exists <- doesFileExist path
      if not exists
        then pure (Left (SourceMissing path))
        else do
          createDirectoryIfMissing True dir
          clean
          r <-
            runWith
              defaultOptions {timeLimitSeconds = Just 600}
              [ "ffmpeg", "-nostdin", "-v", "error", "-y"
              , "-i", "file:" <> T.pack path
              , "-filter_complex"
              , "[0:v]select='" <> selectExpr <> "',split=2[score][full];[score]scale="
                  <> T.pack (show frameWidth) <> ":-2,format=gray[gray]"
              , "-map", "[gray]", "-fps_mode", "passthrough", "-pix_fmt", "gray", "-start_number", "0"
              , T.pack (dir </> "frame_%06d.pgm")
              , "-map", "[full]", "-fps_mode", "passthrough", "-q:v", "2", "-start_number", "0"
              , T.pack (dir </> "frame_%06d.jpg")
              ]
          case r of
            Left e -> failWith (DecoderUnavailable path (describeStartError e))
            Right (Result TimedOut _ _) -> failWith (SourceUnreadable path "decoding took longer than 10 minutes")
            Right (Result (Exited n) _ err)
              | n /= 0 ->
                  failWith (SourceUnreadable path (nonEmpty ("ffmpeg exited with " <> T.pack (show n)) (T.strip err)))
              | otherwise -> do
                  files <- sort . filter isScoreFile <$> listDirectory dir
                  scored <- mapM readFrame (zip (sourceIndexes fps rate) files)
                  case sequence scored of
                    Left why -> failWith (SourceUnreadable path (T.pack why))
                    Right fs -> do
                      let (sharp, blurred) = sharpFilterBy (frameScore . fst) (foSharpnessThreshold opts) fs
                          (kept, dup) = dedupBy (\a b -> frameDistance (snd a) (snd b)) (foMotionThreshold opts) sharp
                      mapM_ (\(f, _) -> removeFile (framePath f) >> removeFile (scoreImage (framePath f))) (droppedFrom fs kept)
                      pure (Right (FrameSet (map fst kept) (blurred + dup)))
  where
    path = vsPath src
    dir = vsWorkDir src
    rate = foRate opts
    fps = vmFps (vsMeta src)
    isScoreFile f = "frame_" `isPrefixOf` f && ".pgm" `isSuffixOf` f
    isFrameFile f = "frame_" `isPrefixOf` f && (".pgm" `isSuffixOf` f || ".jpg" `isSuffixOf` f)
    clean = listDirectory dir >>= mapM_ (removeFile . (dir </>)) . filter (\f -> isFrameFile f || f == frameSetFile)
    failWith e = clean >> pure (Left e)
    nonEmpty d t = if T.null t then d else t
    -- The expression of 'keepsFrame', with the same operations in the same order.
    selectExpr =
      let ratio sign = "ceil((n" <> sign <> "0.5)*" <> T.pack (show rate) <> "/" <> T.pack (show fps) <> ")"
       in "gt(" <> ratio "+" <> "," <> ratio "-" <> ")"
    readFrame (i, f) = do
      bytes <- B.readFile (dir </> f)
      let image = dir </> replaceExtension f "jpg"
      hasImage <- doesFileExist image
      pure $ case parsePgm bytes of
        Left why -> Left (f <> ": " <> why)
        Right _ | not hasImage -> Left (f <> ": ffmpeg wrote no colour image " <> replaceExtension f "jpg")
        Right (w, h, px) -> Right (Frame image i (laplacianVariance w h px), px)
    -- The items of the first list that are not in the second, which is a subsequence of it.
    droppedFrom (a : as) (b : bs)
      | framePath (fst a) == framePath (fst b) = droppedFrom as bs
      | otherwise = a : droppedFrom as (b : bs)
    droppedFrom as [] = as
    droppedFrom [] _ = []
