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
--
-- Frame extraction ("Scan3D.Frames") decodes a 'Scan3D.VideoSource.VideoSource'
-- at a target rate with @ffmpeg@, scores each frame by the variance of its
-- Laplacian, and drops the blurred frames and the near-duplicates of the last
-- kept frame. The result reports the kept frames and the count dropped.
--
-- Reconstruction (@Scan3D.Reconstruct@) turns a 'Scan3D.Frames.FrameSet' into a
-- @Reconstruction@ by shelling COLMAP, or GLOMAP for the mapping stage, through
-- an argument vector (never a shell). It runs the stages in order: feature
-- extraction, matching, incremental mapping, undistortion, dense reconstruction
-- and meshing. Each stage writes a flag file in the working directory, so a
-- retry skips a finished stage. A failed stage fails with an error that names
-- the stage and the tool. The @Reconstruction@ names a mesh, a sparse point
-- cloud and the camera poses.
module Scan3D
  (
  ) where
