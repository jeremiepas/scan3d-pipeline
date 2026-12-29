-- |
-- Turn a phone video into a 3D model and parametric OpenSCAD code.
--
-- The pipeline runs in order: probe the video, extract frames, reconstruct
-- a 3D model, clean it, and emit OpenSCAD code. The @scan3d@ executable
-- exposes each step as a sub-command (@probe@, @frames@, @reconstruct@,
-- @clean@, @openscad@) and @scan@ to run the whole chain.
--
-- The command-line layer lives in "Scan3D.CLI", which dispatches the
-- sub-commands. "Scan3D.CLI.Probe" reads video metadata with @ffprobe@
-- (called through an argument vector, never a shell), "Scan3D.Validation"
-- checks that a video can produce a scan, and "Scan3D.VideoSource" carries
-- the probed video from one step to the next.
module Scan3D
  (
  ) where
