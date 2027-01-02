module Main (main) where

import Scan3D.CLI.CleanSpec qualified as Clean
import Scan3D.CLI.ProbeSpec qualified as Probe
import Scan3D.CLISpec qualified as CLI
import Scan3D.FramesSpec qualified as Frames
import Scan3D.GranulometrySpec qualified as Granulometry
import Scan3D.Mesh.CleanedSpec qualified as Cleaned
import Scan3D.Mesh.ScaleSpec qualified as Scale
import Scan3D.MeshSpec qualified as Mesh
import Scan3D.OpenSCADSpec qualified as OpenSCAD
import Scan3D.ReconstructSpec qualified as Reconstruct
import Scan3D.ValidationSpec qualified as Validation
import Scan3D.VideoSourceSpec qualified as VideoSource
import Test.Hspec (hspec)

main :: IO ()
main = hspec (CLI.spec >> Clean.spec >> Probe.spec >> Frames.spec >> Mesh.spec >> OpenSCAD.spec >> Cleaned.spec >> Scale.spec >> Reconstruct.spec >> Validation.spec >> VideoSource.spec >> Granulometry.spec)
