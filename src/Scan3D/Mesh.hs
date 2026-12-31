-- | Mesh cleaning: turn a 'Scan3D.Reconstruct.Reconstruction' into a cleaned mesh by delegating to
-- a mesh tool run through "System.Process.Argv", never a shell.
--
-- The tool is @tools/scan3d-mesh.py@ (pymeshlab), installed on @PATH@ as 'meshTool'. A cleaning is
-- a list of 'Step's, one tool call each (see 'cleaningPlan'); 'runSteps' runs them in order.
--
-- The metric scale comes from an ArUco marker of a known size, see "Scan3D.Mesh.Scale": when a
-- marker is found, the plan appends a 'Rescale' step, and 'cleanMesh' records the factor and unit on
-- the 'CleanedMesh'. When no marker is found, 'cleanMesh' fails, naming the ArUco marker, and writes
-- no 'CleanedMesh'.
--
-- The result of a cleaning is a 'CleanedMesh': the path of the cleaned mesh (absolute), the scale
-- factor and the unit. It is written to, and read from, @\<work\>/cleaned-mesh.txt@ by
-- 'writeCleaned' and 'readCleaned'.
module Scan3D.Mesh
  ( StepKind (..)
  , Step (..)
  , meshTool
  , cleaningPlan
  , positive
  , number
  , stepArgv
  , runSteps
  , CleanConfig (..)
  , cleanMesh
  , CleanedMesh (..)
  , cleanedFile
  , encodeCleaned
  , decodeCleaned
  , writeCleaned
  , readCleaned
  ) where

import Control.Monad (unless)
import Data.List (find, uncons)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Text.Read qualified as TR
import System.Directory (createDirectoryIfMissing, doesFileExist, makeAbsolute)
import System.FilePath ((</>), dropExtension, takeDirectory, takeExtension)
import System.Process.Argv (End (..), Result (..), describeStartError, run)

import Scan3D.Frames (Frame (framePath), FrameSet (..))
import Scan3D.Mesh.Scale
  ( Calibration (..)
  , Measurement (..)
  , Scale (..)
  , Unit (..)
  , calibrate
  )
import Scan3D.Reconstruct (Reconstruction (reconMesh, reconSparse))

-- | What a step does to the mesh.
data StepKind
  = -- | Quadric edge collapse decimation to this target number of faces
    -- (@meshing_decimation_quadric_edge_collapse@, argument @targetfacenum@).
    Decimate Int
  | -- | Make the winding of the faces coherent (@meshing_re_orient_faces_coherently@).
    Orient
  | -- | Fill the holes whose boundary has at most this many edges (@meshing_close_holes@,
    -- argument @maxholesize@).
    Close Int
  | -- | Multiply every coordinate by the factor, so the mesh unit becomes the scale's unit
    -- (@@Metres@@): the factor from an ArUco marker of a known size (see "Scan3D.Mesh.Scale").
    Rescale Double
  deriving stock (Eq, Show)

-- | One call of the mesh tool: a kind, the mesh it reads and the mesh it writes.
data Step = Step
  { stepKind :: StepKind
  , stepInput :: FilePath
  -- ^ The mesh read by the step.
  , stepOutput :: FilePath
  -- ^ The mesh written by the step.
  }
  deriving stock (Eq, Show)

-- | The name of the mesh tool, looked up on @PATH@ (it is @tools/scan3d-mesh.py@, installed
-- executable).
meshTool :: Text
meshTool = "scan3d-mesh.py"

-- | The steps that clean a mesh, from the source mesh to the target: decimate to the given number
-- of faces, orient, then close the holes of at most the given boundary size, and, when a scale is
-- given, rescale the result to that scale. The first step reads the source, each later step reads
-- the output of the one before, and the last writes the target; the intermediate meshes sit beside
-- the target, so the source is never overwritten. A source equal to the target, an intermediate mesh
-- that would collide with the source or the target, a face target below 1 and a hole size below 1
-- are refused. Rescale is present exactly when a scale is given.
cleaningPlan :: Maybe Scale -> Int -> Int -> FilePath -> FilePath -> Either Text [Step]
cleaningPlan scale faces holes source target
  | faces < 1 = Left ("the face target must be at least 1, got " <> T.pack (show faces))
  | holes < 1 = Left ("the largest hole must be at least 1, got " <> T.pack (show holes))
  | source == target = Left ("the source and the target mesh are the same file: " <> T.pack source)
  | clash : _ <- filter (`elem` [source, target]) [decimated, oriented, closed] =
      Left ("the intermediate mesh would overwrite " <> T.pack clash)
  | otherwise = Right (baseSteps ++ rescaleSteps)
  where
    -- Without a scale the close step writes the target; with one it writes the closed mesh, so a
    -- rescale step can read it and write the target.
    closeTarget = case scale of
      Just _ -> closed
      Nothing -> target
    baseSteps
      = [Step (Decimate faces) source decimated
       , Step Orient decimated oriented
       , Step (Close holes) oriented closeTarget]
    -- A measured scale adds the rescale step, reading the closed mesh and writing the target.
    rescaleSteps = case scale of
      Just (Scale f _) -> [Step (Rescale f) closed target]
      Nothing -> []
    decimated = beside ".decimated"
    oriented = beside ".oriented"
    closed = beside ".closed"
    beside tag = dropExtension target <> tag <> (if null ext then ".ply" else ext)
    ext = takeExtension target

-- | The argument vector of a step, starting with 'meshTool'.
stepArgv :: Step -> [Text]
stepArgv (Step kind input output) = case kind of
  Decimate n -> [meshTool, "decimate", "--targetfacenum", T.pack (show n), T.pack input, T.pack output]
  Orient -> [meshTool, "orient", T.pack input, T.pack output]
  Close n -> [meshTool, "close", "--maxholesize", T.pack (show n), T.pack input, T.pack output]
  Rescale f -> [meshTool, "rescale", T.pack (show f), T.pack input, T.pack output]

-- | Run the steps in order, stopping at the first failure. The @Left@ names the tool and the step
-- that failed, with the tail of the tool's stderr.
runSteps :: [Step] -> IO (Either Text ())
runSteps [] = pure (Right ())
runSteps (s : ss) =
  run (stepArgv s) >>= \case
    Left e -> pure (Left (failed ("could not be started: " <> describeStartError e)))
    Right (Result (Exited 0) _ _) -> runSteps ss
    Right (Result (Exited n) _ err) -> pure (Left (failed ("exited with " <> T.pack (show n) <> tailOf err)))
    Right (Result TimedOut _ _) -> pure (Left (failed "timed out"))
  where
    failed what = "mesh cleaning failed at the " <> label (stepKind s) <> " step: " <> meshTool <> " " <> what
    label = \case
      Decimate _ -> "decimate"
      Orient -> "orient"
      Close _ -> "close"
      Rescale _ -> "rescale"
    tailOf err =
      let ls = T.lines (T.strip err)
       in if null ls then "" else ": " <> T.intercalate "\n" (drop (length ls - 5) ls)

-- | A cleaned mesh: the path of the cleaned mesh, the scale factor and the unit. The path is
-- absolute, so a reader outside the work directory still finds the mesh; it is written to, and read
-- from, @\<work\>/cleaned-mesh.txt@ (see 'writeCleaned' and 'readCleaned').
data CleanedMesh = CleanedMesh
  { cleanedMesh :: FilePath
    -- ^ The absolute path of the cleaned mesh.
  , cleanedScale :: Double
    -- ^ The scale factor, strictly positive and finite.
  , cleanedUnit :: Unit
    -- ^ The unit of the mesh once multiplied by 'cleanedScale' (metres).
  } deriving stock (Eq, Show)

-- | The name of the file that holds a 'CleanedMesh', in the work directory.
cleanedFile :: FilePath
cleanedFile = "cleaned-mesh.txt"

-- | A strictly positive and finite factor.
positive :: Double -> Bool
positive x = x > 0 && not (isInfinite x) && not (isNaN x)

-- | A decimal, parsed with the whole token consumed.
number :: Text -> Either Text Double
number t = case TR.signed TR.double t of
  Right (x, rest) | T.null rest -> Right x
  _ -> Left ("not a number: " <> t)

-- | The label of a unit, written on the @unit@ line of the record.
unitLabel :: Unit -> Text
unitLabel Metres = "m"

-- | The unit of a label, read from the @unit@ line of the record. An unknown label is refused.
unitFromLabel :: Text -> Either Text Unit
unitFromLabel "m" = Right Metres
unitFromLabel u = Left ("unknown unit: " <> u)

-- | The 'CleanedMesh' as @\<work\>/cleaned-mesh.txt@: one field per line, a key, a space and the
-- value. The path, which may contain spaces, is the whole rest of its line.
encodeCleaned :: CleanedMesh -> Text
encodeCleaned cm = T.unlines
  [ "mesh " <> T.pack (cleanedMesh cm)
  , "scale " <> T.pack (show (cleanedScale cm))
  , "unit " <> unitLabel (cleanedUnit cm)
  ]

-- | The 'CleanedMesh' of a @\<work\>/cleaned-mesh.txt@. A missing field, a factor that is not
-- strictly positive and finite or an unknown unit is refused.
decodeCleaned :: Text -> Either Text CleanedMesh
decodeCleaned txt =
  case look "mesh" ls of
    Nothing -> Left "no mesh path in the record"
    Just path ->
      case look "scale" ls of
        Nothing -> Left "no scale in the record"
        Just scaleT ->
          case look "unit" ls of
            Nothing -> Left "no unit in the record"
            Just unitT -> do
              s <- number scaleT
              u <- unitFromLabel unitT
              unless (positive s) (Left "the scale factor must be strictly positive and finite")
              Right (CleanedMesh (T.unpack path) s u)
  where
    ls = T.lines txt
    -- The value is the line with the key and its single separating space removed, spaces kept.
    look key fields = fmap (T.drop 1 . snd . T.breakOn " ") (find (T.isPrefixOf (key <> " ")) fields)

-- | The configuration of a cleaning: the marker side in millimetres, the ArUco dictionary, the
-- wanted marker id (or the one seen in most frames), the face target of the decimate step and the
-- largest hole of the close step.
data CleanConfig = CleanConfig
  { ccSideMm :: Double
    -- ^ The real side of the ArUco marker, in millimetres.
  , ccDictionary :: Text
    -- ^ The ArUco dictionary, for example @DICT_4X4_50@ (OpenCV's own default).
  , ccMarkerId :: Maybe Int
    -- ^ The marker to use, or @Nothing@ for the one seen in most frames.
  , ccFaces :: Int
    -- ^ The target number of faces of the decimate step.
  , ccHoles :: Int
    -- ^ The largest hole, in boundary edges, of the close step.
  }
  deriving stock (Eq, Show)

-- | Clean the mesh of a 'Reconstruction': measure the ArUco marker with
-- 'Scan3D.Mesh.Scale.calibrate', then, only when a marker was found, run the 'cleaningPlan'
-- (decimate, orient, close and, with the scale, rescale) with 'runSteps', and write the 'CleanedMesh'
-- to @\<work\>/cleaned-mesh.txt@. The frames are the ones @colmap@ registered, under the names of
-- @images.txt@. The @Left@ names the failing tool or, when no marker is found, the missing ArUco
-- marker; no 'CleanedMesh' is written on any failure.
cleanMesh :: FrameSet -> Reconstruction -> CleanConfig -> FilePath -> IO (Either Text CleanedMesh)
cleanMesh frames recon cfg work = do
  cal <- calibrate (Calibration (framesDir frames) (reconSparse recon) work (ccDictionary cfg) (ccMarkerId cfg) (ccSideMm cfg))
  case cal of
    -- No marker (or a failing tool) fails here, naming the ArUco marker: nothing is written.
    Left e -> pure (Left e)
    Right m -> do
      let target = work </> "clean.ply"
      case cleaningPlan (Just (measuredScale m)) (ccFaces cfg) (ccHoles cfg) (reconMesh recon) target of
        Left e -> pure (Left e)
        Right steps -> do
          r <- runSteps steps
          case r of
            Left e -> pure (Left e)
            Right () -> do
              absTarget <- makeAbsolute target
              let cm = CleanedMesh absTarget (scaleFactor (measuredScale m)) (scaleUnit (measuredScale m))
              _ <- writeCleaned work cm
              pure (Right cm)
  where
    framesDir fs = case uncons (fsFrames fs) of
      Just (f, _) -> takeDirectory (framePath f)
      Nothing -> work </> "frames"

-- | Write a 'CleanedMesh' to @\<work\>/cleaned-mesh.txt@, creating @\<work\>@ if needed. Returns
-- the path of the file written.
writeCleaned :: FilePath -> CleanedMesh -> IO FilePath
writeCleaned work cm = do
  createDirectoryIfMissing True work
  let file = work </> cleanedFile
  TIO.writeFile file (encodeCleaned cm)
  pure file

-- | Read the 'CleanedMesh' written by 'writeCleaned' from @\<work\>/cleaned-mesh.txt@. A missing or
-- malformed file is a @Left@ carrying the reason.
readCleaned :: FilePath -> IO (Either Text CleanedMesh)
readCleaned work = do
  let file = work </> cleanedFile
  exists <- doesFileExist file
  if exists
    then TIO.readFile file >>= pure . decodeCleaned
    else pure (Left ("no cleaned-mesh record: " <> T.pack file))
