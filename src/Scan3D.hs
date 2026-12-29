-- |
-- Turn a phone video into a 3D model and parametric OpenSCAD code.
--
-- The pipeline runs in order: probe the video, extract frames, reconstruct
-- a 3D model, clean it, and emit OpenSCAD code. The @scan3d@ executable
-- exposes each step as a sub-command (@probe@, @frames@, @reconstruct@,
-- @clean@, @openscad@) and @scan@ to run the whole chain.
--
-- The command-line layer lives in @Scan3D.CLI@: it reads video metadata with
-- @ffprobe@ (called through an argument vector, never a shell), validates
-- that a video can produce a scan, and dispatches the sub-commands.
module Scan3D
  (
  ) where
