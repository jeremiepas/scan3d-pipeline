-- | Metric scale calibration: the factor that makes the mesh units metres, from an ArUco marker of
-- a known side detected in the frames.
--
-- The SfM mesh has an arbitrary unit, so the marker side is measured in mesh units, not in pixels
-- (the pixel size of a marker depends on the camera distance): 'calibrate' undistorts the frames
-- with @colmap image_undistorter@, converts the model to text with @colmap model_converter@, runs
-- @tools/scan3d-aruco.py@ on the undistorted images, triangulates the four corners of the marker
-- from every frame that sees it ('triangulate'), takes the mean of the four edges ('markerSide')
-- and divides the real side by it ('scaleFrom'). All of it but the tool calls is pure.
module Scan3D.Mesh.Scale
  ( Unit (..)
  , Scale (..)
  , scaleFrom
  , positive
  , number
  , Point2
  , Point3
  , Pinhole (..)
  , Pose (..)
  , poseFromQuaternion
  , triangulate
  , markerSide
  , Marker (..)
  , parseCameras
  , parseImages
  , parseMarkers
  , measureMarker
  , Calibration (..)
  , Measurement (..)
  , arucoTool
  , calibrate
  ) where

import Control.Exception (IOException, try)
import Data.Char (isSpace)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as TR
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeFileName)
import System.Process.Argv (End (..), Options (..), Result (..), defaultOptions, describeStartError, runWith)

-- | The unit of a mesh.
data Unit
  = -- | Metres.
    Metres
  deriving stock (Eq, Show)

-- | The scale of a mesh: the factor that multiplies its coordinates, and the unit that gives.
data Scale = Scale
  { scaleFactor :: Double
  -- ^ Strictly positive and finite.
  , scaleUnit :: Unit
  -- ^ The unit of the mesh once multiplied by the factor.
  }
  deriving stock (Eq, Show)

-- | The scale from the real side of the marker in millimetres and its side in mesh units. @Nothing@
-- (no marker measured) is refused with a text naming the missing ArUco marker, and so is a side
-- that is zero, negative or not finite. Otherwise the factor is @sideMm / 1000 / meshSide@, in
-- metres: the factor times the side in mesh units is the real side in metres.
scaleFrom :: Double -> Maybe Double -> Either Text Scale
scaleFrom _ Nothing = Left "no ArUco marker was measured in the frames"
scaleFrom sideMm (Just meshSide)
  | not (positive sideMm) = Left ("the marker side must be positive, got " <> T.pack (show sideMm) <> " mm")
  | not (positive meshSide) = Left ("the ArUco marker side in mesh units must be positive, got " <> T.pack (show meshSide))
  | otherwise = Right (Scale (sideMm / 1000 / meshSide) Metres)

positive :: Double -> Bool
positive x = x > 0 && not (isInfinite x) && not (isNaN x)

-- | A point of an image, in pixels.
type Point2 = (Double, Double)

-- | A point of the world, in mesh units.
type Point3 = (Double, Double, Double)

-- | A COLMAP @PINHOLE@ camera: no distortion.
data Pinhole = Pinhole
  { pinFx :: Double
  , pinFy :: Double
  , pinCx :: Double
  , pinCy :: Double
  }
  deriving stock (Eq, Show)

-- | A pose from world to camera, as @images.txt@ gives it: a point @X@ of the world is @R X + t@ in
-- the camera, and the camera centre is @-R^t t@.
data Pose = Pose
  { poseRotation :: (Point3, Point3, Point3)
  -- ^ The rows of @R@.
  , poseTranslation :: Point3
  -- ^ @t@.
  }
  deriving stock (Eq, Show)

-- | The pose of a Hamilton quaternion @(qw, qx, qy, qz)@ (normalised here) and a translation.
poseFromQuaternion :: (Double, Double, Double, Double) -> Point3 -> Pose
poseFromQuaternion (w0, x0, y0, z0) t = Pose (r1, r2, r3) t
  where
    n = sqrt (w0 * w0 + x0 * x0 + y0 * y0 + z0 * z0)
    (w, x, y, z) = (w0 / n, x0 / n, y0 / n, z0 / n)
    r1 = (1 - 2 * (y * y + z * z), 2 * (x * y - z * w), 2 * (x * z + y * w))
    r2 = (2 * (x * y + z * w), 1 - 2 * (x * x + z * z), 2 * (y * z - x * w))
    r3 = (2 * (x * z - y * w), 2 * (y * z + x * w), 1 - 2 * (x * x + y * y))

type Mat3 = (Point3, Point3, Point3)

add3, sub3 :: Point3 -> Point3 -> Point3
add3 (a, b, c) (d, e, f) = (a + d, b + e, c + f)
sub3 (a, b, c) (d, e, f) = (a - d, b - e, c - f)

scale3 :: Double -> Point3 -> Point3
scale3 k (a, b, c) = (k * a, k * b, k * c)

dot3 :: Point3 -> Point3 -> Double
dot3 (a, b, c) (d, e, f) = a * d + b * e + c * f

norm3 :: Point3 -> Double
norm3 v = sqrt (dot3 v v)

-- | @R^t v@: the rows of @R@ weighted by the components of @v@.
mulTransposed :: Mat3 -> Point3 -> Point3
mulTransposed (r1, r2, r3) (a, b, c) = scale3 a r1 `add3` scale3 b r2 `add3` scale3 c r3

det3 :: Mat3 -> Double
det3 ((a, b, c), (d, e, f), (g, h, i)) = a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g)

-- | The camera centre and the unit direction in the world of the ray through a pixel.
ray :: (Pinhole, Pose, Point2) -> (Point3, Point3)
ray (Pinhole fx fy cx cy, Pose r t, (u, v)) = (centre, scale3 (1 / norm3 d) d)
  where
    centre = scale3 (-1) (mulTransposed r t)
    d = mulTransposed r ((u - cx) / fx, (v - cy) / fy, 1)

-- | The point of the world closest to the rays of every observation (a pixel seen by a camera of a
-- given pose): the linear least squares solution, exact for exact observations. At least two
-- observations are needed, and their rays must not be parallel or coincident: the normal equations
-- are then singular and 'triangulate' refuses the input.
triangulate :: [(Pinhole, Pose, Point2)] -> Either Text Point3
triangulate obs
  | length obs < 2 = Left "triangulation needs at least two observations"
  | abs dm <= 1e-12 * fromIntegral (length obs) ^ (3 :: Int) = Left "the rays of the observations are parallel or coincident"
  | otherwise = Right (cramer (a, b, c) (rhsX, rhsY, rhsZ))
  where
    rays = map ray obs
    -- Each ray contributes I - d d^t to the matrix and (I - d d^t) c to the right-hand side.
    proj (_, (dx, dy, dz)) =
      ((1 - dx * dx, -dx * dy, -dx * dz), (-dx * dy, 1 - dy * dy, -dy * dz), (-dx * dz, -dy * dz, 1 - dz * dz))
    mulM ((a1, a2, a3), (b1, b2, b3), (c1, c2, c3)) p = (a1 * px + a2 * py + a3 * pz, b1 * px + b2 * py + b3 * pz, c1 * px + c2 * py + c3 * pz)
      where
        (px, py, pz) = p
    sumM = foldl (\(x1, x2, x3) (y1, y2, y3) -> (x1 `add3` y1, x2 `add3` y2, x3 `add3` y3)) (z, z, z) . map proj
    z = (0, 0, 0)
    m@(a, b, c) = sumM rays
    dm = det3 m
    (rhsX, rhsY, rhsZ) = foldl add3 z [mulM (proj r) ctr | r@(ctr, _) <- rays]
    cramer (r1@(m11, m12, m13), r2@(m21, m22, m23), r3@(m31, m32, m33)) (bx, by, bz) =
      ( det3 ((bx, m12, m13), (by, m22, m23), (bz, m32, m33)) / det3 (r1, r2, r3)
      , det3 ((m11, bx, m13), (m21, by, m23), (m31, bz, m33)) / det3 (r1, r2, r3)
      , det3 ((m11, m12, bx), (m21, m22, by), (m31, m32, bz)) / det3 (r1, r2, r3)
      )

-- | The side of a marker: the mean of the four edges of its four corners, in the clockwise order
-- OpenCV gives. Anything but four corners is refused.
markerSide :: [Point3] -> Either Text Double
markerSide cs@[_, _, _, _] = Right (sum [norm3 (p `sub3` q) | (p, q) <- zip cs (drop 1 cs ++ take 1 cs)] / 4)
markerSide cs = Left ("a marker has four corners, got " <> T.pack (show (length cs)))

-- | One marker detected by @tools/scan3d-aruco.py@.
data Marker = Marker
  { markerImage :: Text
  -- ^ The image name.
  , markerId :: Int
  , markerCorners :: [Point2]
  -- ^ Four corners, clockwise.
  }
  deriving stock (Eq, Show)

number :: Text -> Either Text Double
number t = case TR.signed TR.double t of
  Right (x, rest) | T.null rest -> Right x
  _ -> Left ("not a number: " <> t)

integer :: Text -> Either Text Int
integer t = case TR.signed TR.decimal t of
  Right (x, rest) | T.null rest -> Right x
  _ -> Left ("not an integer: " <> t)

-- | The cameras of a text model (@cameras.txt@). Only @PINHOLE@ cameras are accepted, as
-- @colmap image_undistorter@ writes them; another model is refused with an error naming it.
parseCameras :: Text -> Either Text [(Int, Pinhole)]
parseCameras txt = traverse camera (filter (not . isComment) (T.lines txt))
  where
    camera l = case T.words l of
      (i : model : _ : _ : ps)
        | model /= "PINHOLE" -> Left ("camera " <> i <> " has the model " <> model <> ", only PINHOLE is supported")
        | otherwise -> do
            n <- integer i
            ds <- traverse number ps
            case ds of
              [fx, fy, cx, cy] -> Right (n, Pinhole fx fy cx cy)
              _ -> Left ("camera " <> i <> ": PINHOLE has four parameters")
      _ -> Left ("bad camera line: " <> l)

-- | The registered images of a text model (@images.txt@): the camera id and the pose of each, by
-- image name. COLMAP writes two lines per image: a pose line
-- @IMAGE_ID, QW, QX, QY, QZ, TX, TY, TZ, CAMERA_ID, NAME@, then the 2D points it observes as
-- @(X, Y, POINT3D_ID)@ triples, possibly none. A pose line is recognised by its shape, not by its
-- position, so a points line is skipped whatever it holds and the parse never drifts out of step.
parseImages :: Text -> Either Text [(Text, (Int, Pose))]
parseImages txt = concat <$> traverse image (filter (not . isComment) (T.lines txt))
  where
    image l
      | T.all isSpace l = Right []
      | Just (cam, name, qs) <- poseOf l = do
          n <- integer cam
          seven <- traverse number qs
          case seven of
            [w, x, y, z, a, b, c] -> Right [(T.unwords name, (n, poseFromQuaternion (w, x, y, z) (a, b, c)))]
            _ -> Left ("bad image line: " <> l)
      | isPoints l = Right []
      | otherwise = Left ("bad image line: " <> l)
    -- A pose line starts with an integer image id and has an integer camera id in ninth position.
    poseOf l = case T.words l of
      (i : qw : qx : qy : qz : tx : ty : tz : c : rest@(_ : _))
        | isInteger i, isInteger c -> Just (c, rest, [qw, qx, qy, qz, tx, ty, tz])
      _ -> Nothing
    -- A points line: keypoints as (X, Y, POINT3D_ID) triples, so a multiple of three numbers.
    isPoints l = case T.words l of
      ws@(_ : _) -> length ws `mod` 3 == 0 && all isNumber ws
      [] -> False
    isInteger t = either (const False) (const True) (integer t)
    isNumber t = either (const False) (const True) (number t)

isComment :: Text -> Bool
isComment = T.isPrefixOf "#"

-- | The markers printed by @tools/scan3d-aruco.py@, one per line:
-- @\<image name\> \<id\> x1 y1 x2 y2 x3 y3 x4 y4@.
parseMarkers :: Text -> Either Text [Marker]
parseMarkers = traverse marker . filter (not . T.all isSpace) . T.lines
  where
    marker l = case splitAt (length ws - 8) ws of
      (nameAndId@(_ : _), cs) -> do
        i <- integer (last nameAndId)
        xs <- traverse number cs
        Right (Marker (T.unwords (init nameAndId)) i (pairUp xs))
      _ -> Left ("bad marker line: " <> l)
      where
        ws = T.words l
    pairUp (a : b : rest) = (a, b) : pairUp rest
    pairUp _ = []

-- | The corners of the marker triangulated in the world and its side in mesh units, from the
-- cameras, the registered images, the wanted marker id (or the id seen in most frames) and the
-- detected markers. The images the model did not register are ignored. The marker must be seen by
-- at least two registered frames; none at all is an error naming the missing ArUco marker.
measureMarker
  :: [(Int, Pinhole)] -> [(Text, (Int, Pose))] -> Maybe Int -> [Marker] -> Either Text ([Point3], Double)
measureMarker cameras images wanted detected = do
  let seen = [(m, cam, pose) | m <- detected, Just (camId, pose) <- [lookup (markerImage m) images], Just cam <- [lookup camId cameras]]
      keyed = map (\(m, cam, pose) -> (markerId m, (m, cam, pose))) seen
      byId = foldl addToId [] keyed
      addToId [] (i, o) = [(i, [o])]
      addToId ((j, os) : rest) (i, o)
        | i == j    = (j, o : os) : rest
        | otherwise = (j, os) : addToId rest (i, o)
  chosen <- case wanted of
    Just i -> case lookup i byId of
      Just obs0 -> Right (i, obs0)
      Nothing -> Left (missing ("with id " <> T.pack (show i)))
    Nothing -> case sortOn (\(i, os) -> (Down (length os), i)) byId of
      [] -> Left (missing "")
      best : _ -> Right best
  let (i, observations) = chosen
  if length observations < 2
    then Left ("the ArUco marker " <> T.pack (show i) <> " is seen by fewer than two registered frames")
    else do
      corners <- traverse (\k -> triangulate [(cam, pose, markerCorners m !! k) | (m, cam, pose) <- observations]) [0 .. 3]
      side <- markerSide corners
      Right (corners, side)
  where
    missing what = "no ArUco marker " <> what <> " was detected in the frames"

-- | What 'calibrate' needs.
data Calibration = Calibration
  { calFrames :: FilePath
  -- ^ The directory of the frames, under the names of @images.txt@.
  , calSparse :: FilePath
  -- ^ The sparse model (@sparse/0@), binary or text.
  , calWork :: FilePath
  -- ^ The work directory; the tools write under @\<work\>/undistorted@.
  , calDictionary :: Text
  -- ^ The ArUco dictionary, for example @DICT_4X4_50@.
  , calMarkerId :: Maybe Int
  -- ^ The marker to use; @Nothing@ takes the one seen in most frames.
  , calSideMm :: Double
  -- ^ The real side of the marker in millimetres.
  }
  deriving stock (Eq, Show)

-- | The result of 'calibrate'.
data Measurement = Measurement
  { measuredCorners :: [Point3]
  -- ^ The triangulated corners, in mesh units.
  , measuredSide :: Double
  -- ^ The marker side in mesh units.
  , measuredScale :: Scale
  }
  deriving stock (Eq, Show)

-- | The name of the detector, looked up on @PATH@ (it is @tools/scan3d-aruco.py@, installed
-- executable).
arucoTool :: Text
arucoTool = "scan3d-aruco.py"

-- | Measure the marker and compute the scale. The @Left@ names the failing tool or the missing
-- ArUco marker.
calibrate :: Calibration -> IO (Either Text Measurement)
calibrate cal = do
  let undistorted = calWork cal </> "undistorted"
      txt = undistorted </> "txt"
      t = T.pack
  createDirectoryIfMissing True undistorted
  r1 <- tool 3600 ["colmap", "image_undistorter", "--image_path", t (calFrames cal), "--input_path", t (calSparse cal), "--output_path", t undistorted]
  -- WriteText needs the directory to exist.
  createDirectoryIfMissing True txt
  r2 <- either (pure . Left) (const (tool 600 ["colmap", "model_converter", "--input_path", t (undistorted </> "sparse"), "--output_path", t txt, "--output_type", "TXT"])) r1
  r3 <- either (pure . Left) (const (tool 600 [arucoTool, calDictionary cal, t (undistorted </> "images")])) r2
  case r3 of
    Left e -> pure (Left e)
    Right out -> do
      camTxt <- readToolFile "colmap model_converter" (txt </> "cameras.txt")
      imgTxt <- readToolFile "colmap model_converter" (txt </> "images.txt")
      pure $ do
        cams <- camTxt >>= parseCameras
        imgs <- imgTxt >>= parseImages
        markers <- parseMarkers out
        (corners, side) <- measureMarker cams imgs (calMarkerId cal) markers
        sc <- scaleFrom (calSideMm cal) (Just side)
        Right (Measurement corners side sc)
  where
    tool limit argv =
      runWith defaultOptions {timeLimitSeconds = Just limit} argv >>= \case
        Left e -> pure (Left (name argv <> " could not be started: " <> describeStartError e))
        Right (Result (Exited 0) out _) -> pure (Right out)
        Right (Result (Exited n) _ err) -> pure (Left (name argv <> " exited with " <> T.pack (show n) <> tailOf err))
        Right (Result TimedOut _ _) -> pure (Left (name argv <> " timed out"))
    name argv = T.unwords (take 2 (filter (not . T.isPrefixOf "--") argv))
    -- The tool's text model is an output, not a promise: a missing file is a failure naming the
    -- tool, never an unhandled exception escaping 'calibrate'.
    readToolFile who path = do
      r <- try (readFile path) :: IO (Either IOException String)
      pure $ case r of
        Left _ -> Left (who <> " wrote no " <> T.pack (takeFileName path))
        Right t -> Right (T.pack t)
    tailOf err =
      let ls = T.lines (T.strip err)
       in if null ls then "" else ": " <> T.intercalate "\n" (drop (length ls - 5) ls)
