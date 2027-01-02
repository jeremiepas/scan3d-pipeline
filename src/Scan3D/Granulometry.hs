-- SPDX-License-Identifier: MIT
-- Copyright (c) 2026 jeremie de pas
-- See the LICENSE file at the root of the package.

-- | Grain segmentation of a cleaned mesh and its size distribution (D10, D50, D90).
--
-- The segmentation (curvature thresholding or a watershed) is delegated to a tool looked up on
-- @PATH@ ('segmentationTool') and run through @System.Process.Argv@, never a shell. Its contract:
-- the argument vector is @\<tool\> \<mesh-path\>@, and its standard output holds one grain per line,
-- the three axis lengths separated by spaces, in the unit of the mesh (metres for a 'CleanedMesh').
module Scan3D.Granulometry
  ( Axes
  , Axis (..)
  , GrainError (..)
  , sieveDiameter
  , Grain (..)
  , segmentationTool
  , parseGrains
  , granulometry
  , DistError (..)
  , quantile
  , cumulative
  , SizeDistribution (..)
  , sizeDistribution
  , writeSizeDistribution
  , readSizeDistribution
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeFileStrict, encodeFile, object, withObject, (.:), (.=))
import Data.Char (isSpace)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as T
import Scan3D.Mesh (CleanedMesh (..))
import Scan3D.Mesh.Scale (number)
import System.Process.Argv (End (..), Options (..), Result (..), defaultOptions, describeStartError, runWith)

-- | The three axis lengths of a grain.
type Axes = (Double, Double, Double)

-- | An axis of a grain.
data Axis = A | B | C
  deriving stock (Eq, Show)

-- | Why a grain has no diameter.
data GrainError
  = -- | An axis that is not strictly positive (or not finite): the first such axis, and its value.
    NonPositiveAxis Axis Double
  deriving stock (Eq, Show)

-- | The equivalent sieve diameter of a grain, @(a·b·c)^(1/3)@. An axis that is zero, negative or
-- not finite is refused, naming the first such axis in the order a, b, c.
sieveDiameter :: Axes -> Either GrainError Double
sieveDiameter (a, b, c) = case [(ax, v) | (ax, v) <- [(A, a), (B, b), (C, c)], not (v > 0 && not (isInfinite v))] of
  (ax, v) : _ -> Left (NonPositiveAxis ax v)
  -- the product of the three cube roots does not overflow or underflow for extreme finite axes
  [] -> Right (cbrt a * cbrt b * cbrt c)
  where
    cbrt x = x ** (1 / 3)

-- | A grain of the mesh.
data Grain = Grain
  { grainAxes :: Axes
  -- ^ The three axis lengths, in the unit of the mesh.
  , grainDiameter :: Double
  -- ^ The equivalent sieve diameter, see 'sieveDiameter'.
  }
  deriving stock (Eq, Show)

-- | The name of the segmentation tool, looked up on @PATH@. It is not provided by this library.
segmentationTool :: Text
segmentationTool = "scan3d-grains"

-- | The grains a segmentation tool printed: one per non-blank line, three axis lengths each. A line
-- that is not three numbers, or an axis that gives no diameter, is refused naming the line.
parseGrains :: Text -> Either Text [Grain]
parseGrains = traverse grain . filter (not . T.all isSpace) . T.lines
  where
    grain l = do
      ds <- traverse number (T.words l)
      case ds of
        [a, b, c] -> case sieveDiameter (a, b, c) of
          Right d -> Right (Grain (a, b, c) d)
          Left e -> Left ("bad grain line " <> T.pack (show l) <> ": " <> T.pack (show e))
        _ -> Left ("a grain line has three axis lengths: " <> l)

-- | Segment the grains of a cleaned mesh with the delegated tool. The @Left@ names the tool when it
-- cannot start, fails, times out, or prints a line that is not a grain. The tool is given at most one
-- hour (3600 s) to run.
granulometry :: CleanedMesh -> IO (Either Text [Grain])
granulometry cm =
  runWith defaultOptions {timeLimitSeconds = Just 3600} [segmentationTool, T.pack (cleanedMesh cm)] >>= \case
    Left e -> pure (Left (segmentationTool <> " could not be started: " <> describeStartError e))
    Right (Result (Exited 0) out _) -> pure (either (\e -> Left (segmentationTool <> ": " <> e)) Right (parseGrains out))
    Right (Result (Exited n) _ err) -> pure (Left (segmentationTool <> " exited with " <> T.pack (show n) <> tailOf err))
    Right (Result TimedOut _ _) -> pure (Left (segmentationTool <> " timed out"))
  where
    tailOf err =
      let ls = T.lines (T.strip err)
       in if null ls then "" else ": " <> T.intercalate "\n" (drop (length ls - 5) ls)

-- | Why a quantile or a distribution cannot be computed.
data DistError
  = -- | There is no grain.
    NoGrains
  | -- | A fraction outside @[0, 1]@ (or not a number).
    BadFraction Double
  deriving stock (Eq, Show)

-- | The quantile of fraction @p@ of the diameters, by linear interpolation between order statistics
-- (Hyndman–Fan type 7): with the sorted diameters @x₀ ≤ … ≤ xₙ₋₁@ and @h = (n−1)·p@, it is
-- @x⌊h⌋ + (h − ⌊h⌋)·(x⌊h⌋+1 − x⌊h⌋)@. An empty list is 'NoGrains', a @p@ outside @[0, 1]@ is
-- 'BadFraction'. The diameters must not contain NaN (the order is then undefined); 'sieveDiameter'
-- never gives one.
quantile :: Double -> [Double] -> Either DistError Double
quantile p xs
  | not (p >= 0 && p <= 1) = Left (BadFraction p)
  | null xs = Left NoGrains
  | otherwise =
      let sorted = sort xs
          h = fromIntegral (length sorted - 1) * p
          i = floor h :: Int
          lo = sorted !! i
       in Right $ case drop (i + 1) sorted of
            hi : _ -> lo + (h - fromIntegral i) * (hi - lo)
            [] -> lo

-- | The cumulative size curve: the sorted diameters, each paired with the fraction @(i+1)/n@ of the
-- grains at most that size (@i@ counted from 0). Ties are kept.
cumulative :: [Double] -> [(Double, Double)]
cumulative xs = zip (sort xs) [fromIntegral i / n | i <- [1 .. length xs]]
  where
    n = fromIntegral (length xs) :: Double

-- | The size distribution of a set of grains.
data SizeDistribution = SizeDistribution
  { sdDiameters :: [Double]
  -- ^ The equivalent sieve diameter of every grain, in the order given.
  , sdCurve :: [(Double, Double)]
  -- ^ The cumulative curve, see 'cumulative'.
  , sdD10 :: Double
  -- ^ The diameter under which 10 % of the grains fall.
  , sdD50 :: Double
  -- ^ The median diameter.
  , sdD90 :: Double
  -- ^ The diameter under which 90 % of the grains fall.
  }
  deriving stock (Eq, Show)

instance ToJSON SizeDistribution where
  toJSON (SizeDistribution ds c a b d) =
    object ["diameters" .= ds, "curve" .= c, "d10" .= a, "d50" .= b, "d90" .= d]

instance FromJSON SizeDistribution where
  parseJSON = withObject "SizeDistribution" $ \o ->
    SizeDistribution <$> o .: "diameters" <*> o .: "curve" <*> o .: "d10" <*> o .: "d50" <*> o .: "d90"

-- | The size distribution of the given diameters: the curve, D10, D50 and D90. No diameter is
-- 'NoGrains'.
sizeDistribution :: [Double] -> Either DistError SizeDistribution
sizeDistribution ds =
  SizeDistribution ds (cumulative ds) <$> quantile 0.1 ds <*> quantile 0.5 ds <*> quantile 0.9 ds

-- | Write a 'SizeDistribution' as JSON to the given file.
writeSizeDistribution :: FilePath -> SizeDistribution -> IO ()
writeSizeDistribution = encodeFile

-- | Read the 'SizeDistribution' written by 'writeSizeDistribution'. A missing or malformed file is a
-- @Left@ carrying the reason.
readSizeDistribution :: FilePath -> IO (Either String SizeDistribution)
readSizeDistribution = eitherDecodeFileStrict
