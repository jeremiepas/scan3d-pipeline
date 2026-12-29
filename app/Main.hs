-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | The @scan3d@ executable.
module Main (main) where

import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Scan3D.CLI (Command (..), Stage (..), parseCommand, renderCliError, runScan)
import Scan3D.CLI.Probe (probe, renderProbeError)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (stderr)

-- | Parse the sub-command; the stages themselves are delivered by later tasks.
main :: IO ()
main = do
  args <- getArgs
  case parseCommand (map T.pack args) of
    Left e -> TIO.hPutStrLn stderr (renderCliError e) >> exitFailure
    Right (CmdProbe v) ->
      probe v >>= \case
        Left e -> TIO.hPutStrLn stderr (renderProbeError e) >> exitFailure
        Right m -> print m
    Right (CmdScan v _) ->
      runScan (runStage v) >>= \case
        Left (st, e) -> TIO.hPutStrLn stderr (T.pack (show st) <> " failed: " <> e) >> exitFailure
        Right () -> pure ()
    Right c -> print c

-- | Run one stage of @scan@: the probe is real, the later stages are stubs until their change lands.
runStage :: FilePath -> Stage -> IO (Either T.Text ())
runStage v = \case
  StageProbe -> either (Left . renderProbeError) (Right . const ()) <$> probe v
  st -> Right () <$ TIO.hPutStrLn stderr ("stub: " <> T.pack (show st))
