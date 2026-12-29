module Main (main) where

import Scan3D.CLISpec qualified as CLI
import Test.Hspec (hspec)

main :: IO ()
main = hspec CLI.spec
