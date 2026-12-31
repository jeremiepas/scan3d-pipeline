-- | The @scan3d-pipeline@ library turns a phone video into a 3D model and exports it as
-- parametric OpenSCAD code.
--
-- The model is rendered to a @.scad@ file with @Scan3D.OpenSCAD.exportOpenSCAD@, whose named
-- parameters expose the mesh scale and the cutting planes. See the README for an example.
--
-- See the README at <https://github.com/jeremiepas/scan3d-pipeline#readme>.
module Scan3D
  (
  ) where
