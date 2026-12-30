-- | Mesh cleaning: turn a 'Scan3D.Reconstruct.Reconstruction' into a cleaned mesh by delegating to
-- a mesh tool run through "System.Process.Argv", never a shell.
--
-- The tool is @tools/scan3d-mesh.py@ (pymeshlab), installed on @PATH@ as 'meshTool'. A cleaning is
-- a list of 'Step's, one tool call each (see 'cleaningPlan'); 'runSteps' runs them in order.
--
-- The metric scale comes from an ArUco marker of a known size, see "Scan3D.Mesh.Scale".
module Scan3D.Mesh
  ( StepKind (..)
  , Step (..)
  , meshTool
  , cleaningPlan
  , stepArgv
  , runSteps
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath (dropExtension, takeExtension)
import System.Process.Argv (End (..), Result (..), describeStartError, run)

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
-- of faces, orient, then close the holes of at most the given boundary size. The first step reads
-- the source, each later step reads the output of the one before, and the last writes the target;
-- the intermediate meshes sit beside the target, so the source is never overwritten. A source equal
-- to the target, an intermediate mesh that would collide with the source or the target, a face
-- target below 1 and a hole size below 1 are refused.
cleaningPlan :: Int -> Int -> FilePath -> FilePath -> Either Text [Step]
cleaningPlan faces holes source target
  | faces < 1 = Left ("the face target must be at least 1, got " <> T.pack (show faces))
  | holes < 1 = Left ("the largest hole must be at least 1, got " <> T.pack (show holes))
  | source == target = Left ("the source and the target mesh are the same file: " <> T.pack source)
  | clash : _ <- filter (`elem` [source, target]) [decimated, oriented] =
      Left ("the intermediate mesh would overwrite " <> T.pack clash)
  | otherwise =
      Right [Step (Decimate faces) source decimated, Step Orient decimated oriented, Step (Close holes) oriented target]
  where
    decimated = beside ".decimated"
    oriented = beside ".oriented"
    beside tag = dropExtension target <> tag <> (if null ext then ".ply" else ext)
    ext = takeExtension target

-- | The argument vector of a step, starting with 'meshTool'.
stepArgv :: Step -> [Text]
stepArgv (Step kind input output) = case kind of
  Decimate n -> [meshTool, "decimate", "--targetfacenum", T.pack (show n), T.pack input, T.pack output]
  Orient -> [meshTool, "orient", T.pack input, T.pack output]
  Close n -> [meshTool, "close", "--maxholesize", T.pack (show n), T.pack input, T.pack output]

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
    tailOf err =
      let ls = T.lines (T.strip err)
       in if null ls then "" else ": " <> T.intercalate "\n" (drop (length ls - 5) ls)
