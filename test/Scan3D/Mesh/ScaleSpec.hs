-- | Tests of the metric scale: the pure rules, and 'calibrate' against a stub @colmap@, a stub
-- detector and a synthetic two-camera model whose unit is not the metre.
module Scan3D.Mesh.ScaleSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.List (uncons)
import Data.Text qualified as T
import Scan3D.Mesh.Scale
import System.Directory
  ( createDirectoryIfMissing, getPermissions, getTemporaryDirectory, removePathForcibly
  , setOwnerExecutable, setPermissions
  )
import System.Environment (getEnv, setEnv)
import System.Process (getCurrentPid)
import Test.Hspec

-- | The synthetic world: one metre is 7.3 of its units, so a 100 mm marker has a side of 0.73.
unitsPerMetre :: Double
unitsPerMetre = 1

-- | The camera of the synthetic model.
camera :: Pinhole
camera = Pinhole 800 800 320 240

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

-- | The lines the stub detector prints for the given views of the world scaled by @s@, marker id 3,
-- plus a stray marker 7 seen once.
detectorOutput :: Double -> [(String, Double, Point3)] -> String
detectorOutput s vs =
  unlines
    ( [ name ++ " 3 " ++ unwords [show c | (u, v) <- map (project s view) (corners s), c <- [u, v]]
      | view@(name, _, _) <- vs
      ]
        ++ ["a.jpg 7 1 1 2 1 2 2 1 2"]
    )

-- | The observations of a corner by the views.
observations :: Double -> Int -> [(Pinhole, Pose, Point2)]
observations s k = case parseImages (imagesTxt s) of
  Left e -> error (T.unpack e)
  Right imgs -> [(camera, pose, project s v (corners s !! k)) | v@(name, _, _) <- views, Just (_, pose) <- [lookup (T.pack name) imgs]]

-- | Relative error between two points.
relError :: Point3 -> Point3 -> Double
relError (a, b, c) (d, e, f) = sqrt ((a - d) ^ (2 :: Int) + (b - e) ^ (2 :: Int) + (c - f) ^ (2 :: Int)) / (1 + sqrt (d * d + e * e + f * f))

-- | Run an action with a stub @colmap@ that does nothing and a stub @scan3d-aruco.py@ that prints
-- the given text, the synthetic text model standing where @model_converter@ writes it. Receives the
-- work directory.
withStubs :: String -> (FilePath -> IO a) -> IO a
withStubs detected act = bracket setup teardown $ \(_, root) -> act (root ++ "/work")
  where
    setup = do
      tmp <- getTemporaryDirectory
      pid <- getCurrentPid
      let root = tmp ++ "/scan3d-scale-spec-" ++ show pid
          bin = root ++ "/bin"
          txt = root ++ "/work/undistorted/txt"
          script name body = do
            writeFile (bin ++ "/" ++ name) (unlines ("#!/bin/sh" : body))
            p <- getPermissions (bin ++ "/" ++ name)
            setPermissions (bin ++ "/" ++ name) (setOwnerExecutable True p)
      removePathForcibly root
      createDirectoryIfMissing True bin
      createDirectoryIfMissing True txt
      writeFile (root ++ "/detected") detected
      writeFile (txt ++ "/cameras.txt") (T.unpack camerasTxt)
      writeFile (txt ++ "/images.txt") (T.unpack (imagesTxt unitsPerMetre))
      script "colmap" ["echo \"$*\" >> " ++ root ++ "/log", "exit 0"]
      script "scan3d-aruco.py" ["cat " ++ root ++ "/detected"]
      oldPath <- getEnv "PATH"
      setEnv "PATH" (bin ++ ":" ++ oldPath)
      pure (oldPath, root)
    teardown (oldPath, root) = setEnv "PATH" oldPath >> removePathForcibly root

-- | The whole spec.
spec :: Spec
spec = scaleSpec >> triangulateSpec >> calibrateSpec >> parseImagesSpec >> parseMarkersSpec

-- | The matrix of 'scaleFrom'.
scaleSpec :: Spec
scaleSpec = describe "scaleFrom" $ do
  it "gives 0.1 / 0.73 for 100 mm and 0.73 units, in metres" $
    scaleFrom 100 (Just 0.73) `shouldBe` Right (Scale (0.1 / 0.73) Metres)
  it "gives 0.1 for 100 mm and 1 unit" $
    fmap scaleFactor (scaleFrom 100 (Just 1)) `shouldBe` Right 0.1
  it "gives the same factor for 50 mm and 0.365 units" $
    fmap scaleFactor (scaleFrom 50 (Just 0.365)) `shouldSatisfy` either (const False) (\f -> abs (f - 0.1 / 0.73) < 1e-12)
  it "names the missing ArUco marker" $
    scaleFrom 100 Nothing `shouldSatisfy` either (T.isInfixOf "ArUco marker") (const False)
  it "refuses a side of 0, -1, NaN units or 0 mm" $
    forM_ [scaleFrom 100 (Just 0), scaleFrom 100 (Just (-1)), scaleFrom 100 (Just (0 / 0)), scaleFrom 0 (Just 1)] $ \r ->
      r `shouldSatisfy` either (const True) (const False)

-- | The matrix of 'triangulate' and 'markerSide'.
triangulateSpec :: Spec
triangulateSpec = describe "triangulate" $ do
  it "recovers a corner from two cameras and from three" $
    forM_ [2, 3] $ \n ->
      forM_ [0 .. 3] $ \k ->
        fmap (`relError` (corners unitsPerMetre !! k)) (triangulate (take n (observations unitsPerMetre k)))
          `shouldSatisfy` either (const False) (< 1e-9)
  it "refuses one observation" $
    triangulate (take 1 (observations 1 0)) `shouldSatisfy` either (const True) (const False)
  it "refuses two observations from the same centre" $ do
    let o = case uncons (observations 1 0) of
              Just (x, _) -> x
              Nothing -> error "ScaleSpec: every view is registered"
    triangulate [o, o] `shouldSatisfy` either (const True) (const False)
  it "refuses three corners" $
    markerSide (take 3 (corners 1)) `shouldSatisfy` either (const True) (const False)
  it "gives the same rescaled side for a world scaled by 1, 7.3 and 1000" $
    forM_ [1, 7.3, 1000] $ \s -> do
      cs <- either (\e -> expectationFailure (T.unpack e) >> pure []) pure (traverse (triangulate . observations s) [0 .. 3])
      side <- either (\e -> expectationFailure (T.unpack e) >> pure 1) pure (markerSide cs)
      side `shouldSatisfy` (\x -> abs (x - 0.73 * s) < 1e-9 * s)
      fmap scaleFactor (scaleFrom 100 (Just (side / s))) `shouldSatisfy` either (const False) (\f -> abs (f * side / s - 0.1) < 1e-12)

-- | The scenario "A marker rescales the mesh".
calibrateSpec :: Spec
calibrateSpec = describe "calibrate" $ do
  it "a 100 mm marker gives a metric scale in mesh units" $
    withStubs (detectorOutput unitsPerMetre views) $ \work -> do
      r <- calibrate (Calibration "frames" "sparse/0" work "DICT_4X4_50" Nothing 100)
      case r of
        Left e -> expectationFailure (T.unpack e)
        Right m -> do
          forM_ (zip (measuredCorners m) (corners unitsPerMetre)) $ \(got, want) ->
            relError got want `shouldSatisfy` (< 1e-9)
          measuredSide m `shouldSatisfy` (\x -> abs (x - 0.73) < 1e-9)
          scaleFactor (measuredScale m) `shouldSatisfy` (\f -> abs (f - 0.1 / 0.73) < 1e-9)
          (scaleFactor (measuredScale m) * measuredSide m) `shouldSatisfy` (\x -> abs (x - 0.1) < 1e-9)
          scaleUnit (measuredScale m) `shouldBe` Metres
  it "a marker id that is not detected fails naming the ArUco marker" $
    withStubs (detectorOutput unitsPerMetre views) $ \work -> do
      r <- calibrate (Calibration "frames" "sparse/0" work "DICT_4X4_50" (Just 9) 100)
      r `shouldSatisfy` either (T.isInfixOf "ArUco marker") (const False)
  it "no detection fails naming the ArUco marker" $
    withStubs "" $ \work -> do
      r <- calibrate (Calibration "frames" "sparse/0" work "DICT_4X4_50" Nothing 100)
      r `shouldSatisfy` either (T.isInfixOf "ArUco marker") (const False)

-- | The parse of an @images.txt@ as COLMAP writes it: a pose line, then the 2D points it observes as
-- (X, Y, POINT3D_ID) triples, possibly none, behind the header comments.
parseImagesSpec :: Spec
parseImagesSpec = describe "parseImages" $ do
  let header =
        map
          T.pack
          [ "# Image list with two lines of data per image:"
          , "#   IMAGE_ID, QW, QX, QY, QZ, TX, TY, TZ, CAMERA_ID, NAME"
          , "#   POINTS2D[] as (X, Y, POINT3D_ID)"
          ]
      pose i name = T.pack (unwords [show i, "1", "0", "0", "0", "1", "2", "3", "1", name])
      names r = case r of
        Right ps -> Right (map fst ps)
        Left e -> Left e
  it "reads every pose when a points block holds keypoints" $
    names (parseImages (T.unlines (header ++ [pose (1 :: Int) "a.jpg", T.pack "10.5 20.5 -1 11.5 21.5 7 12.5 22.5 900"])))
      `shouldBe` Right [T.pack "a.jpg"]
  it "reads the image after an image with no keypoints" $
    names (parseImages (T.unlines (header ++ [pose (1 :: Int) "a.jpg", pose (2 :: Int) "b.jpg"])))
      `shouldBe` Right [T.pack "a.jpg", T.pack "b.jpg"]
  it "refuses a line that is neither a pose nor a points line" $
    names (parseImages "1 2 3 4 5") `shouldSatisfy` either (const True) (const False)

-- | The marker lines the detector prints: @\<image\> \<id\> x1 y1 … x4 y4@, ten tokens.
parseMarkersSpec :: Spec
parseMarkersSpec = describe "parseMarkers" $ do
  it "splits a well-formed line into the name, id and four corners" $
    parseMarkers "a.jpg 3 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0"
      `shouldBe` Right [Marker "a.jpg" 3 [(1, 2), (3, 4), (5, 6), (7, 8)]]
  it "accepts a single-word image name and ignores blank lines" $
    parseMarkers "a.jpg 3 1 2 3 4 5 6 7 8\n\n"
      `shouldBe` Right [Marker "a.jpg" 3 [(1, 2), (3, 4), (5, 6), (7, 8)]]
  it "reads no marker from an empty or blank input" $
    parseMarkers "" `shouldBe` Right []
  it "rejects a line with too few tokens: a name without an id, or fewer than eight corners" $
    forM_ ["a.jpg 3 1 2 3 4 5 6 7", "a.jpg 1.0 2.0 3.0 4.0 5.0 6.0 7.0"] $ \l ->
      parseMarkers l `shouldSatisfy` either (const True) (const False)
  it "rejects a corner that is not a number" $
    parseMarkers "a.jpg 3 1.0 2.0 3.0 x 5.0 6.0 7.0 8.0"
      `shouldSatisfy` either (const True) (const False)
