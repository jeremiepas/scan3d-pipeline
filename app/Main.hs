-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | The @scan3d@ executable.
module Main (main) where

import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Scan3D.CLI (Command (..), parseCommand, renderCliError, runOpenScad)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (stderr)

-- | Parse the arguments and run the sub-command. @openscad@ is implemented; the other stages of
-- the pipeline are delivered by later changes and fail with "not implemented yet" until then.
main :: IO ()
main =
  getArgs >>= \args ->
    case parseCommand (map T.pack args) of
      Left e -> die' (renderCliError e)
      Right (CmdOpenScad dir) ->
        runOpenScad dir >>= \case
          Left e -> die' e
          Right path -> TIO.putStrLn (T.pack path)
      Right cmd -> die' ("not implemented yet: " <> T.pack (show cmd))

die' :: T.Text -> IO ()
die' t = TIO.hPutStrLn stderr t >> exitFailure
