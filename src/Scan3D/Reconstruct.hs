-- | Reconstruction: turn a 'Scan3D.Frames.FrameSet' into a mesh with COLMAP (or GLOMAP, run as
-- @colmap global_mapper@), shelled through "System.Process.Argv".
module Scan3D.Reconstruct
  ( Stage (..)
  , allStages
  ) where

-- | One SfM stage of the COLMAP pipeline.
data Stage
  = FeatureExtraction
  | Matching
  | Mapping
  | Undistortion
  | Dense
  | Meshing
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Every stage, in the order they run.
allStages :: [Stage]
allStages = [minBound .. maxBound]
