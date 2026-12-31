-- Actual implementation of Scan3D.Mesh.Scale
module Scan3D.Mesh.Scale
  ( Unit(..)
  ) where

-- | Unit used in a cleaned mesh; metrics are in metres or millimetres.

-- Note: the parser trusts only these two units, but the library can later be extended.

data Unit
  = Metres
  | Millimetres
  deriving stock (Eq, Show)

