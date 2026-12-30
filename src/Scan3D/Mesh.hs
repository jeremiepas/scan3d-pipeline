-- | Mesh cleaning: turn a 'Scan3D.Reconstruct.Reconstruction' into a cleaned mesh by delegating to
-- a mesh tool run through "System.Process.Argv", never a shell.
--
-- The metric scale comes from an ArUco marker of a known size, see "Scan3D.Mesh.Scale".
module Scan3D.Mesh
  (
  ) where
