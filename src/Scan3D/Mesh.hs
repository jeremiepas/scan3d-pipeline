-- TEMP STUB for local verification only; removed before finishing.
module Scan3D.Mesh
  ( CleanedMesh (..)
  ) where

import Scan3D.Mesh.Scale (Unit (..))

data CleanedMesh = CleanedMesh
  { cleanedMesh :: FilePath
  , cleanedScale :: Double
  , cleanedUnit :: Unit
  } deriving stock (Eq, Show)
