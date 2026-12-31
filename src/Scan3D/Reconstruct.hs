-- | Reconstruction: turn a 'Scan3D.Frames.FrameSet' into a mesh with COLMAP (or GLOMAP, run as
-- @colmap global_mapper@), shelled through "System.Process.Argv".
--
-- Every stage is one or more argument vectors starting with @colmap@, never a shell (see
-- 'stageCommands'). After all the commands of a stage end with @Exited 0@, an empty marker file is
-- written under @.scan3d-reconstruct/@ in the working directory (see 'markerName'); a stage whose
-- marker exists is skipped on a retry. A stage that fails writes no marker and stops the run.
module Scan3D.Reconstruct
  ( Stage (..)
  , allStages
  , Mapper (..)
  , Reconstruction (..)
  , ReconstructError (..)
  , Cause (..)
  , stageLabel
  , markerName
  , markerDir
  , stageCommands
  , pendingStages
  , runStages
  , describeStageFailure
  , renderReconstructError
  , reconstruct
  , reconstructionFile
  , writeReconstruction
  , readReconstruction
  , bestModel
  , modelImageCount
  , promoteLargestModel
  ) where

import Control.Monad (filterM, foldM, when)
import Data.Bits (shiftL)
import Data.ByteString qualified as B
import Data.Char (isDigit)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeFileStrict, encodeFile, object, withObject, (.:), (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Scan3D.Frames (Frame (..), FrameSet (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removePathForcibly, renameDirectory)
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.FilePath (isRelative, makeRelative, normalise, splitDirectories, (</>))
import System.Process.Argv (End (..), Result (..), StartError, describeStartError, run)

-- | One SfM stage of the COLMAP pipeline.
data Stage
  = FeatureExtraction
  | Matching
  | Mapping
  | Undistortion
  | Dense
  | Meshing
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Every stage, in the order they run.
allStages :: [Stage]
allStages = [minBound .. maxBound]

-- | Which mapper runs the 'Mapping' stage. It changes no other stage.
data Mapper
  = -- | Incremental mapping: @colmap mapper@.
    Incremental
  | -- | Global mapping (GLOMAP): @colmap global_mapper@.
    Global
  deriving stock (Eq, Show)

-- | The result of a reconstruction: paths in the working directory, not geometry in memory.
data Reconstruction = Reconstruction
  { reconMesh :: FilePath
  -- ^ The Poisson mesh, @dense/meshed-poisson.ply@.
  , reconSparse :: FilePath
  -- ^ The sparse model, the directory @sparse/0@ (binary @.bin@ files). The incremental mapper may
  -- write several models (@sparse/0@, @sparse/1@, ...) in no particular order; after mapping, the
  -- one with the most registered images is moved to @sparse/0@ ('promoteLargestModel').
  , reconPoses :: FilePath
  -- ^ The camera poses, @sparse/0/images.bin@.
  }
  deriving stock (Eq, Show)

instance ToJSON Reconstruction where
  toJSON (Reconstruction m s p) = object ["mesh" .= m, "sparse" .= s, "poses" .= p]

instance FromJSON Reconstruction where
  parseJSON = withObject "Reconstruction" $ \o -> Reconstruction <$> o .: "mesh" <*> o .: "sparse" <*> o .: "poses"

-- | The name of the file that holds a 'Reconstruction', in the working directory.
reconstructionFile :: FilePath
reconstructionFile = "reconstruction.json"

-- | Write a 'Reconstruction' as JSON to @reconstruction.json@ in the given working directory.
-- Returns the path of the file written. The paths are stored relative to the working directory,
-- so the file stays valid whatever the directory the reader runs from.
writeReconstruction :: FilePath -> Reconstruction -> IO FilePath
writeReconstruction dir (Reconstruction m s p) = do
  let file = dir </> reconstructionFile
      rel = makeRelative dir
  createDirectoryIfMissing True dir
  encodeFile file (Reconstruction (rel m) (rel s) (rel p))
  pure file

-- | Read the 'Reconstruction' written by 'writeReconstruction' from the given working directory.
-- A missing or malformed file is a @Left@ carrying the reason. The paths are resolved against the
-- working directory.
readReconstruction :: FilePath -> IO (Either String Reconstruction)
readReconstruction dir = do
  let file = dir </> reconstructionFile
  exists <- doesFileExist file
  if exists
    then fmap (\(Reconstruction m s p) -> Reconstruction (dir </> m) (dir </> s) (dir </> p)) <$> eitherDecodeFileStrict file
    else pure (Left ("no reconstruction: " <> file))

-- | Why a stage command failed; mirrors 'End' and 'StartError' of "System.Process.Argv".
-- 'reconstruct' sets no time limit (dense runs can last hours), so it never reports
-- 'CauseTimedOut'.
data Cause
  = -- | The tool ended with this non-zero exit code; carries the last lines of its stderr (empty
    -- when it wrote none).
    CauseExited Int Text
  | -- | The tool exceeded its time limit.
    CauseTimedOut
  | -- | The tool could not be started.
    CauseStartError StartError
  deriving stock (Eq, Show)

-- | Why a reconstruction failed.
data ReconstructError
  = -- | The 'FrameSet' holds no frame.
    EmptyFrameSet
  | -- | A stage failed, with the mapper in use and the cause.
    StageFailed Mapper Stage Cause
  | -- | A frame of the set is not under the working directory; carries its path.
    FrameOutsideDir FilePath
  | -- | A stage succeeded but an output the 'Reconstruction' names is missing; carries the stage
    -- that produces it and the path.
    MissingOutput Stage FilePath
  deriving stock (Eq, Show)

-- | The label of a stage, used in messages and in marker names.
stageLabel :: Stage -> Text
stageLabel = \case
  FeatureExtraction -> "feature-extraction"
  Matching -> "matching"
  Mapping -> "mapping"
  Undistortion -> "undistortion"
  Dense -> "dense"
  Meshing -> "meshing"

-- | The name of the marker file of a stage, @\<label\>.done@, in 'markerDir'.
markerName :: Stage -> FilePath
markerName s = T.unpack (stageLabel s) <> ".done"

-- | The directory, relative to the working directory, that holds the markers.
markerDir :: FilePath
markerDir = ".scan3d-reconstruct"

-- | The argument vectors of a stage, for a mapper and a working directory. Each one starts with
-- @colmap@ followed by a sub-command of COLMAP 4.1.1, and is run without a shell. The mapper
-- matters for 'Mapping' only. SIFT extraction and matching run on the CPU
-- (@--FeatureExtraction.use_gpu 0@, @--FeatureMatching.use_gpu 0@): without CUDA, COLMAP's GPU SIFT
-- needs an OpenGL context and aborts on a machine with no display, and on the CPU a few hundred
-- frames take seconds.
stageCommands :: Mapper -> FilePath -> Stage -> [[Text]]
stageCommands m dir = \case
  FeatureExtraction ->
    [ [ "colmap", "feature_extractor", "--database_path", db, "--image_path", p dir
      , "--image_list_path", p (dir </> markerDir </> imageListFile)
      , "--FeatureExtraction.use_gpu", "0"
      , "--ImageReader.single_camera", "1"
      ]
    ]
  Matching ->
    [["colmap", "exhaustive_matcher", "--database_path", db, "--FeatureMatching.use_gpu", "0"]]
  Mapping ->
    [["colmap", mapper, "--database_path", db, "--image_path", p dir, "--output_path", p (dir </> "sparse")]]
  Undistortion ->
    [ [ "colmap", "image_undistorter", "--image_path", p dir
      , "--input_path", p (dir </> "sparse" </> "0"), "--output_path", p dense
      ]
    ]
  Dense ->
    [ ["colmap", "patch_match_stereo", "--workspace_path", p dense]
    , ["colmap", "stereo_fusion", "--workspace_path", p dense, "--output_path", p (dense </> "fused.ply")]
    ]
  Meshing ->
    [ [ "colmap", "poisson_mesher"
      , "--input_path", p (dense </> "fused.ply"), "--output_path", p (dense </> "meshed-poisson.ply")
      ]
    ]
  where
    p = T.pack
    db = p (dir </> "database.db")
    dense = dir </> "dense"
    mapper = case m of
      Incremental -> "mapper"
      Global -> "global_mapper"

-- | The name, in 'markerDir', of the list of the images of the 'FrameSet' (one name per line,
-- relative to the working directory), which is all that feature extraction reads.
imageListFile :: FilePath
imageListFile = "images.txt"

-- | The stages still to run, in order, given the stages whose marker exists.
pendingStages :: [Stage] -> [Stage]
pendingStages done = filter (`notElem` done) allStages

-- | Run the stages of a plan in order. @runStage@ runs one stage; @mark@ writes its marker, and is
-- called only after the stage succeeded. The loop stops at the first failure. Returns the stages
-- marked, in order, and the failure if any, with its stage. Polymorphic in the monad so it can run
-- in @State@ as well as in @IO@.
runStages :: Monad m => (Stage -> m (Either e ())) -> (Stage -> m ()) -> [Stage] -> m ([Stage], Maybe (Stage, e))
runStages runStage mark = go []
  where
    go acc [] = pure (reverse acc, Nothing)
    go acc (s : ss) =
      runStage s >>= \case
        Left e -> pure (reverse acc, Just (s, e))
        Right () -> mark s >> go (s : acc) ss

-- | The message of a failed stage. It names the stage and the tool (@colmap@, and for 'Global'
-- mapping also @global_mapper@), and ends with the tail of its stderr when there is one.
describeStageFailure :: Mapper -> Stage -> Cause -> Text
describeStageFailure m s cause =
  "reconstruction failed at the " <> stageLabel s <> " stage: " <> tool <> " " <> what
  where
    tool = case (m, s) of
      (Global, Mapping) -> "colmap (global_mapper)"
      _ -> "colmap"
    what = case cause of
      CauseExited n err -> "exited with " <> T.pack (show n) <> (if T.null err then "" else ": " <> err)
      CauseTimedOut -> "timed out"
      CauseStartError e -> "could not be started: " <> describeStartError e

-- | The text shown to the user for a 'ReconstructError'.
renderReconstructError :: ReconstructError -> Text
renderReconstructError = \case
  EmptyFrameSet -> "cannot reconstruct: the frame set holds no frame"
  StageFailed m s c -> describeStageFailure m s c
  FrameOutsideDir p -> "cannot reconstruct: the frame is not under the working directory: " <> T.pack p
  MissingOutput s p -> "reconstruction failed at the " <> stageLabel s <> " stage: expected output not found: " <> T.pack p

-- | Reconstruct a 'FrameSet' in a working directory. Every frame must be under the directory
-- ('FrameOutsideDir' otherwise), and only the frames of the set are read by COLMAP (through an
-- image list written in 'markerDir'). The stages whose marker exists are skipped; the others run in
-- order, each writing its marker on success. The first failure stops the run and is reported with
-- the stage and the tool; a retry resumes there. When the frame set differs from the one of the
-- earlier run, every earlier result is discarded; when the mapper differs, the results from the
-- mapping stage on are. Once all stages are done, the three outputs are checked, and a missing one
-- is a 'MissingOutput'; the markers from the stage that should have written it on are then removed,
-- so a retry redoes that work. The @Dense@ stage runs two commands under one marker: a retry after
-- a failed fusion runs the stereo matching again. Returns the paths of the mesh, the sparse model and the camera poses.
--
-- No time limit is set: dense reconstruction can take hours. The output of COLMAP is collected in
-- memory (only the tail of stderr is kept in a failure), and it is verbose on long runs.
reconstruct :: Mapper -> FilePath -> FrameSet -> IO (Either ReconstructError Reconstruction)
reconstruct m dir fset
  | null (fsFrames fset) = pure (Left EmptyFrameSet)
  | (bad : _) <- filter (not . underDir . framePath) (fsFrames fset) = pure (Left (FrameOutsideDir (framePath bad)))
  | otherwise = do
      createDirectoryIfMissing True (dir </> markerDir)
      guardInput "input.txt" inputKey (discard allStages [dir </> "database.db", dir </> "sparse", dir </> "dense"])
      guardInput "mapper.txt" (T.pack (show m)) (discard [Mapping ..] [dir </> "sparse", dir </> "dense"])
      TIO.writeFile (dir </> markerDir </> imageListFile) (T.unlines (map (T.pack . rel . framePath) (fsFrames fset)))
      createDirectoryIfMissing True (dir </> "sparse")
      done <- filterM (doesFileExist . markerPath) allStages
      (_, failure) <- runStages runStage mark (pendingStages done)
      case failure of
        Just (s, c) -> pure (Left (StageFailed m s c))
        Nothing -> do
          let r =
                Reconstruction
                  { reconMesh = dir </> "dense" </> "meshed-poisson.ply"
                  , reconSparse = dir </> "sparse" </> "0"
                  , reconPoses = dir </> "sparse" </> "0" </> "images.bin"
                  }
          missing <- filterM (fmap not . exists . snd) [(Meshing, reconMesh r), (Mapping, reconSparse r), (Mapping, reconPoses r)]
          case missing of
            (s, p) : _ -> do
              -- Forget the stage that should have produced the output, so a retry redoes it; the
              -- dense stages need their directory, so a missing one goes back to undistortion.
              denseThere <- doesDirectoryExist (dir </> "dense")
              let from = if s == Meshing && not denseThere then Undistortion else s
              discard [from ..] []
              pure (Left (MissingOutput s p))
            [] -> pure (Right r)
  where
    markerPath s = dir </> markerDir </> markerName s
    mark s = writeFile (markerPath s) ""
    -- Spelled the same way as 'underDir' reads the paths, so @./work@ and @work@ agree.
    rel p = makeRelative (normalise dir) (normalise p)
    -- Decided on the path relative to the directory, so that @.@ and @..@ are handled: a frame is
    -- under the directory when it is relative to it and never climbs out of it.
    underDir p
      | normalise dir == "." = isRelative p && stays p
      | otherwise = let r = makeRelative (normalise dir) (normalise p) in r /= normalise p && isRelative r && stays r
    stays q = ".." `notElem` splitDirectories q
    -- The fingerprint covers the names, indices and scores of the frames, not the content of the
    -- images; the scores change when the video does, which is all that is relied on.
    inputKey = T.pack (show [(rel (framePath f), frameIndex f, frameScore f) | f <- fsFrames fset])
    -- A directory is an output as much as a file.
    exists p = (||) <$> doesFileExist p <*> doesDirectoryExist p
    -- Keep a fingerprint of an input in 'markerDir'; when it differs from the earlier one, discard
    -- the results that depend on it. A missing fingerprint trusts the markers there are.
    guardInput name key discardResults = do
      let f = dir </> markerDir </> name
      known <- doesFileExist f
      when known $ do
        old <- TIO.readFile f
        when (old /= key) discardResults
      TIO.writeFile f key
    discard stages paths = mapM_ (removePathForcibly . markerPath) stages >> mapM_ removePathForcibly paths
    runStage s = do
      r <- foldM (\acc argv -> either (pure . Left) (const (runOne argv)) acc) (Right ()) (stageCommands m dir s)
      when (s == Mapping && r == Right ()) (promoteLargestModel (dir </> "sparse"))
      pure r
    runOne argv =
      run argv >>= pure . \case
        Left e -> Left (CauseStartError e)
        Right (Result (Exited 0) _ _) -> Right ()
        Right (Result (Exited n) _ err) -> Left (CauseExited n (stderrTail err))
        Right (Result TimedOut _ _) -> Left CauseTimedOut
    stderrTail err = let ls = T.lines (T.strip err) in T.intercalate "\n" (drop (length ls - 5) ls)

-- | The number of registered images of a sparse model directory: the count that opens its
-- @images.bin@ (a little-endian 64-bit integer, COLMAP's binary format). A missing or truncated file
-- counts 0.
modelImageCount :: FilePath -> IO Int
modelImageCount model = do
  let f = model </> "images.bin"
  ok <- doesFileExist f
  if not ok
    then pure 0
    else do
      h <- withBinaryFile f ReadMode (`B.hGet` 8)
      pure $
        if B.length h < 8
          then 0
          else sum [fromIntegral (B.index h i) `shiftL` (8 * i) | i <- [0 .. 7]]

-- | The model to keep among numbered model directories and their image counts: the one with the
-- most registered images; on a tie the lowest number, so @0@ stays when it is as large as any.
-- Names that are not a number are ignored. 'Nothing' when there is no numbered model.
bestModel :: [(FilePath, Int)] -> Maybe FilePath
bestModel models =
  case sortOn (\(n, c) -> (Down c, read n :: Integer)) [m | m@(n, _) <- models, not (null n), all isDigit n] of
    (n, _) : _ -> Just n
    [] -> Nothing

-- | Move the sparse model with the most registered images to @0@ in a @sparse@ directory, swapping
-- it with the model that was there. COLMAP's incremental mapper may write several models and does
-- not number the largest @0@: on a 32-frame phone video, @sparse/0@ held 2 images and @sparse/1@
-- all 32.
promoteLargestModel :: FilePath -> IO ()
promoteLargestModel sparse = do
  there <- doesDirectoryExist sparse
  when there $ do
    names <- filterM (doesDirectoryExist . (sparse </>)) =<< listDirectory sparse
    counts <- mapM (\n -> (,) n <$> modelImageCount (sparse </> n)) names
    case bestModel counts of
      Just best | best /= "0" -> do
        zeroThere <- doesDirectoryExist (sparse </> "0")
        let parked = sparse </> ".swap"
        removePathForcibly parked
        when zeroThere (renameDirectory (sparse </> "0") parked)
        renameDirectory (sparse </> best) (sparse </> "0")
        when zeroThere (renameDirectory parked (sparse </> best))
      _ -> pure ()
