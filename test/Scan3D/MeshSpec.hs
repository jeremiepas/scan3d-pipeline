-- | Tests of mesh cleaning: the plan, the runner against a stub mesh tool, and 'cleanMesh' against
-- stub tools (mesh, @colmap@, detector) with a synthetic model.
module Scan3D.MeshSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_, when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.List (group, sort)
import Data.Text qualified as T
import Scan3D.Frames (Frame (..), FrameSet (..))
import Scan3D.Mesh
import Scan3D.Mesh.Scale (Point2, Point3, Scale (..), Unit (..))
import Scan3D.Reconstruct (Reconstruction (..))
import System.Directory
  ( createDirectoryIfMissing, doesFileExist, findExecutable, getPermissions, getTemporaryDirectory
  , removeFile, removePathForcibly, setOwnerExecutable, setPermissions
  )
import System.Environment (getEnv, setEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (getCurrentPid, readProcessWithExitCode)
import Test.Hspec

-- | The triangles of an ASCII PLY file.
readFaces :: FilePath -> IO [[Int]]
readFaces file = do
  ls <- lines <$> readFile file
  let body = drop 1 (dropWhile (/= "end_header") ls)
      nv = sum [read n | ["element", "vertex", n] <- map words ls] :: Int
  pure [map read (drop 1 ws) | l <- drop nv body, let ws = words l, take 1 ws == ["3"]]

-- | Watertight: every undirected edge belongs to exactly two faces.
watertight :: [[Int]] -> Bool
watertight fs = all ((== 2) . length) (group (sort [(min a b, max a b) | (a, b) <- directedEdges fs]))

-- | The directed edges of the faces.
directedEdges :: [[Int]] -> [(Int, Int)]
directedEdges fs = concat [zip f (drop 1 f ++ take 1 f) | f <- fs]

-- | Consistent winding: every directed edge appears exactly once.
consistentWinding :: [[Int]] -> Bool
consistentWinding fs = all ((== 1) . length) (group (sort (directedEdges fs)))

-- | The consistently wound faces of a tetrahedron, missing two faces (a hole) and sharing one edge
-- with a flipped face.
baseFaces :: [String]
baseFaces = ["3 0 2 1", "3 0 1 3", "3 1 2 3"]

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
-- a tetrahedron with one face flipped for @decimate@, a consistently wound one with a face missing
-- for @orient@, the closed tetrahedron for @close@ and @rescale@.
meshStub :: String -> [String]
meshStub root =
  [ "#!/bin/sh"
  , "echo \"$*\" >> " ++ root ++ "/log"
  , "for a; do out=$a; done"
  , "case \"$1\" in"
  ]
    ++ writeOut "decimate" (baseFaces ++ ["3 0 2 3"])
    ++ writeOut "orient" baseFaces
    ++ writeOut "close" (baseFaces ++ ["3 0 3 2"])
    ++ writeOut "rescale" (baseFaces ++ ["3 0 3 2"])
    ++ ["esac", "exit 0"]

-- | Run an action with a stub @scan3d-mesh.py@ on @PATH@ (see 'meshStub'). Receives the work
-- directory and the log file.
withStub :: (FilePath -> FilePath -> IO a) -> IO a
withStub act = bracket setup teardown $ \(_, root) -> act (root ++ "/work") (root ++ "/log")
  where
    setup = do
      tmp <- getTemporaryDirectory
      pid <- getCurrentPid
      let root = tmp ++ "/scan3d-mesh-spec-" ++ show pid
          bin = root ++ "/bin"
          stub = bin ++ "/scan3d-mesh.py"
      removePathForcibly root
      createDirectoryIfMissing True bin
      createDirectoryIfMissing True (root ++ "/work")
      writeFile (root ++ "/log") ""
      writeFile stub (unlines (meshStub root))
      getPermissions stub >>= setPermissions stub . setOwnerExecutable True
      oldPath <- getEnv "PATH"
      setEnv "PATH" (bin ++ ":" ++ oldPath)
      pure (oldPath, root)
    teardown (oldPath, root) = setEnv "PATH" oldPath >> removePathForcibly root

-- | The corners of a 100 mm marker in the plane z = 0, clockwise, in a world scaled by @s@ from the
-- base one where the marker side is 0.73.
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

-- | Run an action with stub @scan3d-mesh.py@, @colmap@ and @scan3d-aruco.py@ on @PATH@, and the
-- synthetic text model where @model_converter@ writes it. The stub detector prints the given lines.
-- Receives the work directory and the mesh tool log file.
withClean :: String -> ((FilePath, FilePath) -> IO a) -> IO a
withClean detected act = bracket setup teardown $ \(_, root) -> act ((root ++ "/work"), (root ++ "/log"))
  where
    setup = do
      tmp <- getTemporaryDirectory
      pid <- getCurrentPid
      let root = tmp ++ "/scan3d-mesh-clean-spec-" ++ show pid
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
-- @model_converter@ does. The test therefore exercises the text model through the tool, instead of
-- handing the files to the code under test.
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

-- | A plan that must be accepted.
planOf :: Int -> FilePath -> FilePath -> IO [Step]
planOf n s t = either (\e -> expectationFailure (T.unpack e) >> pure []) pure (cleaningPlan Nothing n 30 s t)

fixture :: FilePath
fixture = "test/fixtures/cube-hole.ply"

-- | The whole spec.
spec :: Spec
spec = planSpec >> runSpec >> edgeSpec >> toolSpec

-- | The verbs the plan spells on the tool's command line.
plannedVerbs :: [String]
plannedVerbs =
  [ T.unpack (stepArgv s !! 1)
  | s <-
      [ Step (Decimate 4) "in.ply" "out.ply"
      , Step Orient "in.ply" "out.ply"
      , Step (Close 3) "in.ply" "out.ply"
      , Step (Rescale 2) "in.ply" "out.ply"
      ]
  ]

-- | The tool that ships with the library, not the stub: it must speak every verb 'stepArgv' emits
-- (a verb the plan uses and the tool does not know is a cleaning that fails in production and is
-- invisible to a stub), and @rescale@ must run on a real mesh.
toolSpec :: Spec
toolSpec = describe "tools/scan3d-mesh.py" $ do
  it "speaks every verb that stepArgv emits" $ do
    python <- findExecutable "python3"
    case python of
      Nothing -> pendingWith "python3 is not on PATH"
      Just py -> forM_ plannedVerbs $ \verb -> do
        (code, _, err) <- readProcessWithExitCode py ["tools/scan3d-mesh.py", verb, "--help"] ""
        when (code /= ExitSuccess) $ expectationFailure (verb ++ " is not a verb of the tool: " ++ err)
  it "rescales a mesh, writing every vertex, on a real PLY" $ do
    python <- findExecutable "python3"
    case python of
      Nothing -> pendingWith "python3 is not on PATH"
      Just py -> do
        (hasLib, _, _) <- readProcessWithExitCode py ["-c", "import pymeshlab"] ""
        if hasLib /= ExitSuccess
          then pendingWith "pymeshlab is not importable"
          else do
            tmp <- getTemporaryDirectory
            let out = tmp </> "scan3d-rescale-real.ply"
            exists <- doesFileExist out
            when exists (removeFile out)
            (code, _, err) <- readProcessWithExitCode py ["tools/scan3d-mesh.py", "rescale", "2", fixture, out] ""
            when (code /= ExitSuccess) $ expectationFailure ("rescale failed: " ++ err)
            -- The tool writes the mesh pymeshlab produced (a binary PLY): the header still declares
            -- the fixture's 8 vertices, so the whole mesh went through the filter.
            raw <- BS.take 1024 <$> BS.readFile out
            BS.isInfixOf (BS8.pack "element vertex 8") raw `shouldBe` True

-- | The pure checks, on the input fixture.
edgeSpec :: Spec
edgeSpec = describe "winding check" $ do
  it "fails on the fixture: a flipped face" $ do
    fs <- readFaces fixture
    length fs `shouldBe` 11
    consistentWinding fs `shouldBe` False
    watertight fs `shouldBe` False
  it "holds on a cube with outward faces" $ do
    let cube =
          [ [0, 2, 1], [0, 3, 2], [4, 5, 6], [4, 6, 7], [0, 1, 5], [0, 5, 4]
          , [3, 7, 6], [3, 6, 2], [0, 4, 7], [0, 7, 3], [1, 2, 6], [1, 6, 5] ]
    consistentWinding cube `shouldBe` True
    watertight cube `shouldBe` True
    watertight (drop 1 cube) `shouldBe` False
    consistentWinding (map reverse (take 1 cube) ++ drop 1 cube) `shouldBe` False

-- | The matrix of 'cleaningPlan'.
planSpec :: Spec
planSpec = describe "cleaningPlan" $ do
  it "decimates, orients then closes, chaining the outputs from the source to the target" $
    cleaningPlan Nothing 500 30 "/w/mesh.ply" "/w/clean.ply"
      `shouldBe` Right
        [ Step (Decimate 500) "/w/mesh.ply" "/w/clean.decimated.ply"
        , Step Orient "/w/clean.decimated.ply" "/w/clean.oriented.ply"
        , Step (Close 30) "/w/clean.oriented.ply" "/w/clean.ply"
        ]
  it "appends a rescale step, with the scale's factor, reading the closed mesh and writing the target" $
    cleaningPlan (Just (Scale (0.1 / 0.73) Metres)) 500 30 "/w/mesh.ply" "/w/clean.ply"
      `shouldBe` Right
        [ Step (Decimate 500) "/w/mesh.ply" "/w/clean.decimated.ply"
        , Step Orient "/w/clean.decimated.ply" "/w/clean.oriented.ply"
        , Step (Close 30) "/w/clean.oriented.ply" "/w/clean.closed.ply"
        , Step (Rescale (0.1 / 0.73)) "/w/clean.closed.ply" "/w/clean.ply"
        ]
  it "works for a source and a target in different directories and for paths with spaces" $
    forM_ [("/a/mesh.ply", "/b/clean.ply"), ("/my dir/mesh.ply", "/my dir/out/clean mesh.ply")] $ \(s, t) -> do
      steps <- planOf 10 s t
      map stepInput (take 1 steps) `shouldBe` [s]
      map stepOutput (drop (length steps - 1) steps) `shouldBe` [t]
      map stepInput (drop 1 steps) `shouldBe` map stepOutput (init steps)
      map stepOutput steps `shouldNotContain` [s]
  it "refuses a source equal to the target" $
    cleaningPlan Nothing 10 30 "/w/m.ply" "/w/m.ply" `shouldSatisfy` either (const True) (const False)
  it "refuses a face target below 1" $
    cleaningPlan Nothing 0 30 "/w/m.ply" "/w/c.ply" `shouldSatisfy` either (const True) (const False)
  it "refuses a hole size below 1" $
    cleaningPlan Nothing 10 0 "/w/m.ply" "/w/c.ply" `shouldSatisfy` either (const True) (const False)
  it "builds argument vectors with targetfacenum, run without a shell" $ do
    steps <- planOf 500 "/w/m.ply" "/w/c.ply"
    map stepArgv steps
      `shouldBe` [ ["scan3d-mesh.py", "decimate", "--targetfacenum", "500", "/w/m.ply", "/w/c.decimated.ply"]
                 , ["scan3d-mesh.py", "orient", "/w/c.decimated.ply", "/w/c.oriented.ply"]
                 , ["scan3d-mesh.py", "close", "--maxholesize", "30", "/w/c.oriented.ply", "/w/c.ply"]
                 ]

-- | The scenario "A mesh is decimated and closed" (with a marker found, so the plan ends with
-- rescale), and its failure without one.
runSpec :: Spec
runSpec = describe "cleanMesh" $ do
  it "decimates, orients, closes and rescales: fewer faces, consistent winding, watertight, step order ends with rescale" $
    withClean (detectorOutput 1 views) $ \(work, logf) -> do
      let cfg = CleanConfig 100 "DICT_4X4_50" Nothing 4 30
          frames = FrameSet [Frame (work </> "frames" </> "a.jpg") 0 1.0] 0
          recon = Reconstruction fixture (work </> "sparse/0") (work </> "sparse/0" </> "images.bin")
      r <- cleanMesh frames recon cfg work
      case r of
        Left e -> expectationFailure (T.unpack e)
        Right cm -> do
          logged <- map words . lines <$> readFile logf
          map (take 1) logged `shouldBe` [["decimate"], ["orient"], ["close"], ["rescale"]]
          logged !! 0 `shouldSatisfy` (\ws -> "--targetfacenum" `elem` ws && "4" `elem` ws)
          logged !! 2 `shouldSatisfy` (\ws -> "--maxholesize" `elem` ws && "30" `elem` ws)
          logged !! 3 `shouldSatisfy` (\ws -> "rescale" `elem` ws && length ws > 1)
          input <- readFaces fixture
          mid <- readFaces (work ++ "/clean.decimated.ply")
          oriented <- readFaces (work ++ "/clean.oriented.ply")
          out <- readFaces (work ++ "/clean.ply")
          length mid `shouldSatisfy` (< length input)
          length out `shouldSatisfy` (< length input)
          consistentWinding mid `shouldBe` False
          consistentWinding oriented `shouldBe` True
          watertight oriented `shouldBe` False
          consistentWinding out `shouldBe` True
          watertight out `shouldBe` True
          readCleaned work `shouldReturn` Right cm
  it "fails naming the ArUco marker and writes no CleanedMesh when no marker is found" $
    withClean "" $ \(work, _) -> do
      let cfg = CleanConfig 100 "DICT_4X4_50" Nothing 4 30
          frames = FrameSet [Frame (work </> "frames" </> "a.jpg") 0 1.0] 0
          recon = Reconstruction fixture (work </> "sparse/0") (work </> "sparse/0" </> "images.bin")
      r <- cleanMesh frames recon cfg work
      r `shouldSatisfy` either (T.isInfixOf "ArUco marker") (const False)
      doesFileExist (work </> cleanedFile) `shouldReturn` False
  it "reports the step that fails" $
    withStub $ \work _ -> do
      setEnv "PATH" "/nonexistent"
      steps <- planOf 4 fixture (work ++ "/c.ply")
      r <- runSteps steps
      r `shouldSatisfy` either (T.isInfixOf "decimate") (const False)
