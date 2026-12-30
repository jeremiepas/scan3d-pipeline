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
  ) where

import Control.Monad (filterM, foldM)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeFileStrict, encodeFile, object, withObject, (.:), (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Scan3D.Frames (FrameSet (..))
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (makeRelative, (</>))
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
  -- ^ The sparse model, the directory @sparse/0@ (binary @.bin@ files).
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
data Cause
  = -- | The tool ended with this non-zero exit code.
    CauseExited Int
  | -- | The tool exceeded its time limit.
    CauseTimedOut
  | -- | The tool could not be started.
    CauseStartError StartError
  deriving stock (Show)

-- | Why a reconstruction failed.
data ReconstructError
  = -- | The 'FrameSet' holds no frame.
    EmptyFrameSet
  | -- | A stage failed, with the mapper in use and the cause.
    StageFailed Mapper Stage Cause
  deriving stock (Show)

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
-- matters for 'Mapping' only.
stageCommands :: Mapper -> FilePath -> Stage -> [[Text]]
stageCommands m dir = \case
  FeatureExtraction ->
    [["colmap", "feature_extractor", "--database_path", db, "--image_path", p dir]]
  Matching ->
    [["colmap", "exhaustive_matcher", "--database_path", db]]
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
-- mapping also @global_mapper@).
describeStageFailure :: Mapper -> Stage -> Cause -> Text
describeStageFailure m s cause =
  "reconstruction failed at the " <> stageLabel s <> " stage: " <> tool <> " " <> what
  where
    tool = case (m, s) of
      (Global, Mapping) -> "colmap (global_mapper)"
      _ -> "colmap"
    what = case cause of
      CauseExited n -> "exited with " <> T.pack (show n)
      CauseTimedOut -> "timed out"
      CauseStartError e -> "could not be started: " <> describeStartError e

-- | The text shown to the user for a 'ReconstructError'.
renderReconstructError :: ReconstructError -> Text
renderReconstructError = \case
  EmptyFrameSet -> "cannot reconstruct: the frame set holds no frame"
  StageFailed m s c -> describeStageFailure m s c

-- | Reconstruct a 'FrameSet' in a working directory (the one that holds the frame images). The
-- stages whose marker exists are skipped; the others run in order, each writing its marker on
-- success. The first failure stops the run and is reported with the stage and the tool; a retry
-- resumes there. Returns the paths of the mesh, the sparse model and the camera poses.
reconstruct :: Mapper -> FilePath -> FrameSet -> IO (Either ReconstructError Reconstruction)
reconstruct m dir fset
  | null (fsFrames fset) = pure (Left EmptyFrameSet)
  | otherwise = do
      createDirectoryIfMissing True (dir </> markerDir)
      createDirectoryIfMissing True (dir </> "sparse")
      done <- filterM (doesFileExist . markerPath) allStages
      (_, failure) <- runStages runStage mark (pendingStages done)
      pure $ case failure of
        Just (s, c) -> Left (StageFailed m s c)
        Nothing ->
          Right
            Reconstruction
              { reconMesh = dir </> "dense" </> "meshed-poisson.ply"
              , reconSparse = dir </> "sparse" </> "0"
              , reconPoses = dir </> "sparse" </> "0" </> "images.bin"
              }
  where
    markerPath s = dir </> markerDir </> markerName s
    mark s = writeFile (markerPath s) ""
    runStage s = foldM (\acc argv -> either (pure . Left) (const (runOne argv)) acc) (Right ()) (stageCommands m dir s)
    runOne argv =
      run argv >>= pure . \case
        Left e -> Left (CauseStartError e)
        Right (Result (Exited 0) _ _) -> Right ()
        Right (Result (Exited n) _ _) -> Left (CauseExited n)
        Right (Result TimedOut _ _) -> Left CauseTimedOut
