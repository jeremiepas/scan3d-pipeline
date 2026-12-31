-- | Tests of the @clean@ sub-command runner of @scan3d@ (see 'Scan3D.CLI.runClean'): it reads the
-- frame set and reconstruction of the work directory, cleans the mesh, writes the @\<work\>/cleaned-
-- mesh.txt@ record and reports the scale. It is checked against stub tools and a synthetic COLMAP
-- text model, so that a marker is found and the plan ends with the rescale step.
module Scan3D.CLI.CleanSpec (spec) where

import Control.Exception (bracket)
import Data.Text qualified as T
import Data.Text.Read qualified as TR
import Scan3D.CLI (runClean)
import Scan3D.Frames (Frame (..), FrameSet (..), writeFrameSet)
import Scan3D.Mesh (CleanedMesh (..), cleanedFile, readCleaned)
import Scan3D.Mesh.Scale (Point2, Point3, Unit (Metres))
import Scan3D.Reconstruct (Reconstruction (..), writeReconstruction)
import System.Directory
  ( createDirectoryIfMissing, doesFileExist, getPermissions, getTemporaryDirectory, removePathForcibly
  , setOwnerExecutable, setPermissions
  )
import System.Environment (getEnv, setEnv)
import System.FilePath ((</>))
import System.Process (getCurrentPid)
import Test.Hspec

-- | The corners of a 100 mm marker in the plane z = 0, clockwise, in a world scaled by @s@ from the
-- base one where the marker side is 0.73 units.
corners :: Double -> [Point3]
corners s = [(s * x, s * y, 0) | (x, y) <- [(0, 0), (0.73, 0), (0.73, 0.73), (0, 0.73)]]

-- | A camera looking at the marker: the angle of its rotation about y and its centre (base world).
views :: [(String, Double, Point3)]
views = [("a.jpg", 0, (0.3, 0.3, -3)), ("b.jpg", pi / 6, (1.8, 0.365, -3.1)), ("c.jpg", -pi / 7, (-1.2, 0.5, -2.8))]

-- | The rotation (rows) of a turn of @a@ about y, world to camera.
rotation :: Double -> (Point3, Point3, Point3)
rotation a = ((cos a, 0, sin a), (0, 1, 0), (-sin a, 0, cos a))

-- | The pixel of a world point seen by a view of the world scaled by @s@, computed here with no
-- code of the library.
project :: Double -> (String, Double, Point3) -> Point3 -> Point2
project s (_, a, (cx, cy, cz)) (x, y, z) = (800 * xc / zc + 320, 800 * yc / zc + 240)
  where
    ((r11, r12, r13), (r21, r22, r23), (r31, r32, r33)) = rotation a
    (dx, dy, dz) = (x - s * cx, y - s * cy, z - s * cz)
    (xc, yc, zc) = (r11 * dx + r12 * dy + r13 * dz, r21 * dx + r22 * dy + r23 * dz, r31 * dx + r32 * dy + r33 * dz)

-- | @cameras.txt@ of the synthetic model.
camerasTxt :: T.Text
camerasTxt = "# Camera list\n1 PINHOLE 640 480 800 800 320 240\n"

-- | @images.txt@ of the synthetic model (world scaled by @s@): a pose line and an empty points line
-- per image.
imagesTxt :: Double -> T.Text
imagesTxt s = T.pack (unlines ("# Image list" : concat [[pose i v, ""] | (i, v) <- zip [1 :: Int ..] views]))
  where
    pose i (name, a, (cx, cy, cz)) =
      let ((r11, r12, r13), (r21, r22, r23), (r31, r32, r33)) = rotation a
          (px, py, pz) = (s * cx, s * cy, s * cz)
          t = (-(r11 * px + r12 * py + r13 * pz), -(r21 * px + r22 * py + r23 * pz), -(r31 * px + r32 * py + r33 * pz))
          (tx, ty, tz) = t
       in unwords [show i, show (cos (a / 2)), "0", show (sin (a / 2)), "0", show tx, show ty, show tz, "1", name]

-- | The lines the stub detector prints for the given views of the world scaled by @s@, marker id 3.
detectorOutput :: Double -> [(String, Double, Point3)] -> String
detectorOutput s vs =
  unlines
    ( [ name ++ " 3 " ++ unwords [show c | (u, v) <- map (project s view) (corners s), c <- [u, v]]
      | view@(name, _, _) <- vs
      ]
    )

-- | The consistently wound faces of a tetrahedron.
tetraFaces :: [String]
tetraFaces = ["3 0 2 1", "3 0 1 3", "3 1 2 3", "3 0 3 2"]

-- | The header and vertices of an ASCII PLY tetrahedron with the given faces.
tetra :: [String] -> [String]
tetra faces =
  [ "ply", "format ascii 1.0", "element vertex 4"
  , "property float x", "property float y", "property float z"
  , "element face " ++ show (length faces), "property list uchar int vertex_indices", "end_header"
  , "0 0 0", "1 0 0", "0 1 0", "0 0 1"
  ]
    ++ faces

-- | The body of the stub mesh tool for one subcommand: it writes the tetrahedron of the given faces.
writeOut :: String -> [String] -> [String]
writeOut name faces =
  [ "  " ++ name ++ ")"
  , "    cat > \"$out\" <<'EOF'"
  ]
    ++ tetra faces
    ++ ["EOF"
       , "    ;;"]

-- | The @scan3d-mesh.py@ stub: it logs its argv (without the script name) and writes a fixed mesh,
-- a tetrahedron for @decimate@, @orient@, @close@ and @rescale@.
meshStub :: String -> [String]
meshStub root =
  [ "#!/bin/sh"
  , "echo \"$*\" >> " ++ root ++ "/log"
  , "for a; do out=$a; done"
  , "case \"$1\" in"
  ]
    ++ writeOut "decimate" tetraFaces
    ++ writeOut "orient" tetraFaces
    ++ writeOut "close" tetraFaces
    ++ writeOut "rescale" tetraFaces
    ++ ["esac", "exit 0"]

-- | Run an action with stub @scan3d-mesh.py@, @colmap@ and @scan3d-aruco.py@ on @PATH@, and the
-- synthetic text model where @model_converter@ writes it. The stub detector prints the given lines.
-- The frame set and reconstruction of the work directory are written too. Receives the work
-- directory and the mesh tool log file.
withClean :: String -> ((FilePath, FilePath) -> IO a) -> IO a
withClean detected act = bracket setup teardown $ \(_, root) -> act ((root ++ "/work"), (root ++ "/log"))
  where
    setup = do
      tmp <- getTemporaryDirectory
      pid <- getCurrentPid
      let root = tmp ++ "/scan3d-cli-clean-spec-" ++ show pid
          bin = root ++ "/bin"
          txt = root ++ "/work/undistorted/txt"
          script name body = do
            writeFile (bin ++ "/" ++ name) (unlines ("#!/bin/sh" : body))
            p <- getPermissions (bin ++ "/" ++ name)
            setPermissions (bin ++ "/" ++ name) (setOwnerExecutable True p)
      removePathForcibly root
      createDirectoryIfMissing True bin
      createDirectoryIfMissing True (root ++ "/work")
      createDirectoryIfMissing True txt
      writeFile (root ++ "/detected") detected
      writeFile (root ++ "/log") ""
      let stub = bin ++ "/scan3d-mesh.py"
      writeFile stub (unlines (meshStub root))
      getPermissions stub >>= setPermissions stub . setOwnerExecutable True
      writeFile (bin ++ "/colmap") (unlines ("#!/bin/sh" : colmapStub root camerasTxt (imagesTxt 1)))
      getPermissions (bin ++ "/colmap") >>= setPermissions (bin ++ "/colmap") . setOwnerExecutable True
      script "scan3d-aruco.py" ["cat " ++ root ++ "/detected"]
      oldPath <- getEnv "PATH"
      setEnv "PATH" (bin ++ ":" ++ oldPath)
      pure (oldPath, root)
    teardown (oldPath, root) = setEnv "PATH" oldPath >> removePathForcibly root

-- | The stub @colmap@: it logs its argv, and, when asked to convert the model to text, writes the
-- synthetic @cameras.txt@ and @images.txt@ under the @--output_path@ directory, exactly as the real
-- @model_converter@ does. The command under test therefore reads the text model from the tool, not
-- from files the test wrote beside it.
colmapStub :: FilePath -> T.Text -> T.Text -> [String]
colmapStub root cams imgs =
  [ "echo \"$*\" >> " ++ root ++ "/colmap-log"
  , "case \"$*\" in"
  , "  *model_converter*)"
  , "    out=\"\""
  , "    prev=\"\""
  , "    for a in \"$@\"; do"
  , "      [ \"$prev\" = \"--output_path\" ] && out=\"$a\""
  , "      prev=\"$a\""
  , "    done"
  , "    [ -n \"$out\" ] || exit 1"
  , "    mkdir -p \"$out\""
  , "    cat > \"$out/cameras.txt\" <<'CAMERAS'"
  ]
    ++ lines (T.unpack cams)
    ++ [ "CAMERAS"
       , "    cat > \"$out/images.txt\" <<'IMAGES'"
       ]
    ++ lines (T.unpack imgs)
    ++ [ "IMAGES"
       , "    ;;"
       , "esac"
       , "exit 0"
       ]

-- | The fixture mesh, a cube with a hole and a flipped face (see the fixture).
fixture :: FilePath
fixture = "test/fixtures/cube-hole.ply"

-- | Write the frame set and reconstruction the @clean@ sub-command reads from the work directory.
writtenRecon :: FilePath -> IO ()
writtenRecon work = do
  _ <- writeFrameSet work (FrameSet [Frame (work </> "frames" </> "a.jpg") 0 1.0] 0)
  _ <-
    writeReconstruction
      work
      (Reconstruction fixture (work </> "sparse/0") (work </> "sparse/0" </> "images.bin"))
  pure ()

-- | The scale factor the scenario expects, 100 mm over 0.73 units.
expectedFactor :: Double
expectedFactor = 0.1 / 0.73

-- | The scale factor reported in the report of a successful clean, parsed out of the text.
reportedScale :: T.Text -> Maybe Double
reportedScale rt =
  case T.words rt of
    scale : num : _ | scale == "scale" -> either (const Nothing) (Just . fst) (TR.double num)
    _ -> Nothing

-- | The whole spec.
spec :: Spec
spec = cleanSpec

-- | The scenarios "A marker rescales the mesh" and "No marker fails the clean", at the level of the
-- @scan3d clean@ runner.
cleanSpec :: Spec
cleanSpec = describe "runClean" $ do
  it "writes the cleaned mesh and reports the scale" $
    withClean (detectorOutput 1 views) $ \(work, logf) -> do
      writtenRecon work
      r <- runClean work
      case r of
        Left e -> expectationFailure (T.unpack e)
        Right report -> do
          -- the report names the scale, its unit and the cleaned mesh path
          -- (a partial application of T.isInfixOf, not a backtick section, so the
          -- literal is forced to Text rather than defaulting to String).
          report `shouldSatisfy` (T.isInfixOf "scale ")
          report `shouldSatisfy` (T.isInfixOf "metres")
          report `shouldSatisfy` (T.isInfixOf (T.pack (work </> "clean.ply")))
          -- the scale the report names is the scenario's
          reportedScale report `shouldSatisfy` \case
            Just f -> abs (f - expectedFactor) < 1e-9
            Nothing -> False
          -- the mesh tool ran the decimate, orient, close and rescale steps, in that order
          logged <- map words . lines <$> readFile logf
          map (take 1) logged `shouldBe` [["decimate"], ["orient"], ["close"], ["rescale"]]
          -- the cleaned mesh is written
          doesFileExist (work </> "clean.ply") `shouldReturn` True
          -- the record carries the scale factor and the metres unit
          readCleaned work >>= \case
            Left e -> expectationFailure (T.unpack e)
            Right cm' -> do
              cleanedScale cm' `shouldSatisfy` (\x -> abs (x - expectedFactor) < 1e-9)
              cleanedUnit cm' `shouldBe` Metres
              cleanedMesh cm' `shouldBe` (work </> "clean.ply")
  it "fails naming the ArUco marker and writes no record when no marker is found" $
    withClean "" $ \(work, _) -> do
      writtenRecon work
      r <- runClean work
      r `shouldSatisfy` either (T.isInfixOf "ArUco marker") (const False)
      doesFileExist (work </> cleanedFile) `shouldReturn` False
