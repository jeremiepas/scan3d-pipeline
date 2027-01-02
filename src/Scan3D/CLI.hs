-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | The command line of @scan3d@: the sub-commands and the parsing of their arguments.
module Scan3D.CLI
  ( Command (..)
  , CliError (..)
  , validCommands
  , parseCommand
  , renderCliError
  , Stage (..)
  , scanPlan
  , runScan
  , framesRate
  , runFrames
  , runReconstruct
  , runClean
  , runOpenScad
  , distributionFile
  , runGranulometry
  ) where

import Control.Exception (IOException, try)
import Data.Text (Text)
import Data.Text qualified as T
import Scan3D.CLI.Probe (probe, renderProbeError)
import Scan3D.Frames (FrameSet (..), extractFrames, readFrameSet, renderFramesError, writeFrameSet)
import Scan3D.Granulometry (Grain (..), SizeDistribution (..), granulometry, sizeDistribution, writeSizeDistribution)
import Scan3D.Mesh (CleanConfig (..), CleanedMesh (..), cleanedFile, cleanMesh, readCleaned)
import Scan3D.Mesh.Scale (Unit (Metres))
import Scan3D.OpenSCAD (exportOpenSCAD)
import Scan3D.Reconstruct (Mapper (..), Reconstruction (..), readReconstruction, reconstruct, renderReconstructError, writeReconstruction)
import System.Directory (makeAbsolute)
import System.FilePath ((</>))
import Scan3D.Validation (defaultThresholds, renderValidationError, validate)
import Scan3D.VideoSource (VideoSource (..))

-- | A parsed sub-command of @scan3d@.
data Command
  = CmdProbe FilePath
  | CmdFrames FilePath FilePath
  | CmdReconstruct FilePath
  | -- | @clean WORKDIR@: clean the reconstructed mesh of the working directory (decimate, orient,
    -- close, rescale to metres).
    CmdClean FilePath
  | CmdOpenScad FilePath
  | -- | @granulometry WORKDIR@: optional, never run by @scan@; segment the grains of the cleaned mesh
    -- and report D10, D50 and D90.
    CmdGranulometry FilePath
  | CmdScan FilePath FilePath
  deriving stock (Eq, Show)

-- | Why the arguments of @scan3d@ were refused.
data CliError
  = -- | No sub-command was given; carries the valid names.
    MissingCommand [Text]
  | -- | The first word is not a sub-command; carries that word and the valid names.
    UnknownCommand Text [Text]
  | -- | A known sub-command got missing or extra arguments; carries its name.
    BadArguments Text
  deriving stock (Eq, Show)

-- | The names of the sub-commands, in the order of the chain.
validCommands :: [Text]
validCommands = ["probe", "frames", "reconstruct", "clean", "openscad", "granulometry", "scan"]

-- | Parse the arguments of @scan3d@ (the sub-command first). It is case-sensitive.
parseCommand :: [Text] -> Either CliError Command
parseCommand [] = Left (MissingCommand validCommands)
parseCommand (name : args) = case (name, map T.unpack args) of
  ("probe", [v]) -> Right (CmdProbe v)
  ("frames", [v, d]) -> Right (CmdFrames v d)
  ("reconstruct", [d]) -> Right (CmdReconstruct d)
  ("clean", [d]) -> Right (CmdClean d)
  ("openscad", [d]) -> Right (CmdOpenScad d)
  ("granulometry", [d]) -> Right (CmdGranulometry d)
  ("scan", [v, d]) -> Right (CmdScan v d)
  _
    | name `elem` validCommands -> Left (BadArguments name)
    | otherwise -> Left (UnknownCommand name validCommands)

-- | The text shown to the user for a 'CliError'.
renderCliError :: CliError -> Text
renderCliError = \case
  MissingCommand valid -> "missing sub-command; valid: " <> T.intercalate ", " valid
  UnknownCommand w valid -> "unknown sub-command " <> w <> "; valid: " <> T.intercalate ", " valid
  BadArguments n -> "wrong arguments for the sub-command " <> n <> "; usage: scan3d " <> usage n

-- | The expected arguments of a sub-command.
usage :: Text -> Text
usage n = n <> " " <> case n of
  "probe" -> "VIDEO"
  "frames" -> "VIDEO WORKDIR"
  "scan" -> "VIDEO WORKDIR"
  _ -> "WORKDIR"

-- | A stage of the chain run by @scan@.
data Stage = StageProbe | StageFrames | StageReconstruct | StageClean | StageOpenScad
  deriving stock (Eq, Show, Enum, Bounded)

-- | The stages @scan@ runs, each once, in order.
scanPlan :: [Stage]
scanPlan = [StageProbe, StageFrames, StageReconstruct, StageClean, StageOpenScad]

-- | Run the stages of 'scanPlan' in order with the given runner. It stops at the first
-- failing stage, returns it with its error, and never runs a later stage.
runScan :: Monad m => (Stage -> m (Either Text ())) -> m (Either (Stage, Text) ())
runScan run = go scanPlan
  where
    go [] = pure (Right ())
    go (st : rest) =
      run st >>= \case
        Left e -> pure (Left (st, e))
        Right () -> go rest

-- | The target rate, in frames per second, at which the @frames@ sub-command decodes the video.
framesRate :: Double
framesRate = 3

-- | The @frames@ sub-command: probe and validate the video, extract its frames at 'framesRate'
-- into the working directory (created if missing) and write the frame set there. Returns the
-- report of the kept and dropped counts, or the error text.
runFrames :: FilePath -> FilePath -> IO (Either Text Text)
runFrames video dir =
  probe video >>= \case
    Left e -> pure (Left (renderProbeError e))
    Right m -> case validate defaultThresholds m of
      Left e -> pure (Left (renderValidationError e))
      Right ok -> do
        extractFrames framesRate (VideoSource video ok dir) >>= \case
          Left e -> pure (Left (renderFramesError e))
          Right set -> do
            file <- writeFrameSet dir set
            pure . Right $
              "kept " <> count (length (fsFrames set)) <> " frames, dropped " <> count (fsDropped set)
                <> "; frame set written to " <> T.pack file
  where
    count = T.pack . show

-- | The @reconstruct@ sub-command: read the frame set of the working directory, run the SfM stages
-- with the incremental mapper, write the reconstruction there and report the mesh path. Returns the
-- report, or the error text (a missing frame set or the failed stage).
runReconstruct :: FilePath -> IO (Either Text Text)
runReconstruct dir =
  readFrameSet dir >>= \case
    Left e -> pure (Left ("cannot read the frame set in " <> T.pack dir <> ": " <> T.pack e))
    Right set ->
      reconstruct Incremental dir set >>= \case
        Left e -> pure (Left (renderReconstructError e))
        Right r -> do
          file <- writeReconstruction dir r
          pure . Right $ "mesh: " <> T.pack (reconMesh r) <> "; reconstruction written to " <> T.pack file

-- | The @clean@ sub-command: read the frame set and reconstruction of the work directory, then clean
-- the mesh with 'Scan3D.Mesh.cleanMesh' (which measures the ArUco marker, runs the decimate, orient,
-- close and, with the scale, rescale steps, and, when a marker was found, writes the
-- @\<work\>/cleaned-mesh.txt@ record), and report the scale and the cleaned mesh. The @Left@ names
-- the failing tool or, when no marker is found, the missing ArUco marker; no record is written on
-- any failure.
runClean :: FilePath -> IO (Either Text Text)
runClean work =
  readFrameSet work >>= \case
    Left e -> pure (Left ("cannot read the frame set in " <> T.pack work <> ": " <> T.pack e))
    Right frames ->
      readReconstruction work >>= \case
        Left e -> pure (Left ("cannot read the reconstruction in " <> T.pack work <> ": " <> T.pack e))
        Right recon -> do
          r <- cleanMesh frames recon cfg work
          case r of
            Left e -> pure (Left e)
            Right cm -> do
              absRecord <- makeAbsolute (work </> cleanedFile)
              pure . Right $
                "scale " <> T.pack (show (cleanedScale cm)) <> " " <> unitText (cleanedUnit cm)
                  <> "; cleaned mesh " <> T.pack (cleanedMesh cm)
                  <> "; record written to " <> T.pack absRecord
  where
    cfg = CleanConfig 100 "DICT_4X4_50" Nothing 500 30
    unitText Metres = "metres"

-- | The name of the @.scad@ file the OpenSCAD stage writes in the working directory.
scadFile :: FilePath
scadFile = "model.scad"

-- | The @openscad@ sub-command: read the cleaned-mesh record @\<dir\>\/cleaned-mesh.txt@ and render
-- the @.scad@ file of the record with 'exportOpenSCAD' at @\<dir\>\/model.scad@. A missing or
-- unreadable record is an error naming the file.
runOpenScad :: FilePath -> IO (Either Text FilePath)
runOpenScad dir =
  readCleaned dir >>= \case
    Left e -> pure (Left e)
    Right m -> do
      let scadPath = dir </> scadFile
      -- 'exportOpenSCAD' throws when the record names a reference the lexer cannot quote; the
      -- contract of this runner is a Left, so the exception is caught here.
      written <- try (exportOpenSCAD m scadPath) :: IO (Either IOException ())
      pure $ case written of
        Left e -> Left ("cannot export OpenSCAD: " <> T.pack (show e))
        Right () -> Right scadPath

-- | The name of the size-distribution file the @granulometry@ sub-command writes in the working directory.
distributionFile :: FilePath
distributionFile = "size-distribution.json"

-- | The optional @granulometry@ sub-command (not part of 'scanPlan'): read the cleaned-mesh record of
-- the working directory, segment its grains with 'granulometry', write the size distribution to
-- @\<dir\>\/size-distribution.json@ and report the grain count and D10, D50, D90 (in metres).
runGranulometry :: FilePath -> IO (Either Text Text)
runGranulometry dir =
  readCleaned dir >>= \case
    Left e -> pure (Left e)
    Right cm ->
      granulometry cm >>= \case
        Left e -> pure (Left e)
        Right grains -> case sizeDistribution (map grainDiameter grains) of
          Left e -> pure (Left ("no size distribution: " <> T.pack (show e)))
          Right d -> do
            let file = dir </> distributionFile
            written <- try (writeSizeDistribution file d) :: IO (Either IOException ())
            pure $ case written of
              Left e -> Left ("cannot write the size distribution: " <> T.pack (show e))
              Right () ->
                Right $
                  T.pack (show (length grains)) <> " grains; D10 " <> num (sdD10 d) <> " m, D50 " <> num (sdD50 d)
                    <> " m, D90 " <> num (sdD90 d) <> " m; size distribution written to " <> T.pack file
  where
    num = T.pack . show
