module Main (main) where

import Scan3D.CLI.ProbeSpec qualified as Probe
import Scan3D.CLISpec qualified as CLI
import Scan3D.ValidationSpec qualified as Validation
import Test.Hspec (hspec)

main :: IO ()
main = hspec (CLI.spec >> Probe.spec >> Validation.spec)
