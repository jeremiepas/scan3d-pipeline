-- | The @scan3d@ executable.
module Main (main) where

import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Scan3D.CLI (parseCommand, renderCliError)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (stderr)

-- | Parse the sub-command; the stages themselves are delivered by later tasks.
main :: IO ()
main = do
  args <- getArgs
  case parseCommand (map T.pack args) of
    Left e -> TIO.hPutStrLn stderr (renderCliError e) >> exitFailure
    Right c -> print c
