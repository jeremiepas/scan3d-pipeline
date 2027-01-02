-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | The @scan3d@ executable.
module Main (main) where

import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Scan3D.CLI (Command (..), Stage (..), parseCommand, renderCliError, runClean, runFrames, runGranulometry, runOpenScad, runReconstruct, runScan)
import Scan3D.CLI.Probe (probe, renderProbeError)
import Scan3D.Validation (defaultThresholds, renderValidationError, validate)
import Scan3D.VideoSource (VideoSource (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (stderr)

-- | Parse the sub-command and run it. @probe@, @frames@, @reconstruct@, @clean@, @openscad@ and the
-- optional @granulometry@ are real, and @scan@ probes and validates the video; the other stages of
-- @scan@ are delivered by later changes and fail with \"not implemented yet\" until then.
main :: IO ()
main = do
  args <- getArgs
  case parseCommand (map T.pack args) of
    Left e -> die' (renderCliError e)
    Right (CmdProbe v) ->
      probe v >>= \case
        Left e -> die' (renderProbeError e)
        Right m -> print m
    Right (CmdFrames v w) ->
      runFrames v w >>= \case
        Left e -> die' e
        Right report -> TIO.putStrLn report
    Right (CmdReconstruct w) ->
      runReconstruct w >>= \case
        Left e -> die' e
        Right report -> TIO.putStrLn report
    Right (CmdScan v w) -> do
      source <- newIORef Nothing
      runScan (runStage source v w) >>= \case
        Left (st, e) -> die' (T.pack (show st) <> " failed: " <> e)
        Right () -> pure ()
    Right (CmdClean w) ->
      runClean w >>= \case
        Left e -> die' e
        Right report -> TIO.putStrLn report
    Right (CmdGranulometry w) ->
      runGranulometry w >>= \case
        Left e -> die' e
        Right report -> TIO.putStrLn report
    Right (CmdOpenScad w) ->
      runOpenScad w >>= \case
        Left e -> die' e
        Right report -> TIO.putStrLn (T.pack report)
  where
    die' t = TIO.hPutStrLn stderr t >> exitFailure

-- | Run one stage of @scan@. The entry stage probes the video, validates it with the default
-- thresholds and builds the 'VideoSource' that the later stages consume (it is kept in the
-- reference). The later stages are not implemented yet and fail.
runStage :: IORef (Maybe VideoSource) -> FilePath -> FilePath -> Stage -> IO (Either T.Text ())
runStage ref v w = \case
  StageProbe ->
    probe v >>= \case
      Left e -> pure (Left (renderProbeError e))
      Right m -> case validate defaultThresholds m of
        Left e -> pure (Left (renderValidationError e))
        Right ok -> Right () <$ modifyIORef ref (const (Just (VideoSource v ok w)))
  st -> do
    src <- readIORef ref
    pure (Left ("not implemented yet (video: " <> maybe "none" (T.pack . vsPath) src <> ", stage: " <> T.pack (show st) <> ")"))
