# scan3d-pipeline

[![CI](https://github.com/jeremiepas/scan3d-pipeline/actions/workflows/ci.yml/badge.svg)](https://github.com/jeremiepas/scan3d-pipeline/actions/workflows/ci.yml)
[![Hackage](https://img.shields.io/hackage/v/scan3d-pipeline.svg)](https://hackage.haskell.org/package/scan3d-pipeline)
[![hackage.avionix](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fjeremiepas%2Fscan3d-pipeline%2Fbadges%2Fhackage-avionix.json)](https://hackage.avionix.space/package/scan3d-pipeline)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

Turn a phone video into a 3D model and parametric OpenSCAD code.

## Use it

Add the package to the `build-depends` of your cabal file:

```cabal
build-depends: scan3d-pipeline ^>=0.1
```

## Example

Parse the arguments of the `scan3d` command line, without running anything:

```haskell
{-# LANGUAGE OverloadedStrings #-}

import qualified Data.Text.IO as T
import Scan3D.CLI (parseCommand, renderCliError)

main :: IO ()
main =
  case parseCommand ["openscad", "work"] of
    Left err -> T.putStrLn (renderCliError err)
    Right cmd -> print cmd
```

Export a cleaned mesh as parametric OpenSCAD code, without a video:

```haskell
import Scan3D.Mesh (CleanedMesh (..))
import Scan3D.Mesh.Scale (Unit (Metres))
import Scan3D.OpenSCAD (exportOpenSCAD)

main :: IO ()
main = exportOpenSCAD (CleanedMesh "model.ply" 0.137 Metres) "model.scad"
```

The record carries the cleaned mesh, the factor that took it to a metric scale and the unit, so
`exportOpenSCAD` always knows what the coordinates mean.

## Command line

The `scan3d` executable runs the pipeline from a shell. It needs `ffprobe` (from FFmpeg) on
the `PATH`.

```bash
scan3d probe video.mp4       # print the duration, codec, size, frame rate and rotation
scan3d frames VIDEO WORKDIR  # extract frames from the video
scan3d reconstruct WORKDIR   # build a 3D model from the frames
scan3d clean WORKDIR         # clean the model
scan3d openscad WORKDIR      # emit parametric OpenSCAD code
scan3d scan VIDEO WORKDIR    # run the whole chain, in that order
```

Only `probe` is implemented. The other sub-commands exit with a non-zero status and the message
"not implemented yet" until their change lands. `scan` probes and validates the video, builds its
`VideoSource`, then stops at the first stage that is not implemented.

An unknown sub-command fails with an error that names it and lists the valid ones.

### Video probe

`probe` reads a video file with `ffprobe`, called through `System.Process.Argv` (an argument
vector, never a shell). It returns a `VideoMeta`: the duration, the codec, the width, the
height, the frame rate and the rotation. It fails with an error that names the path when the
file is missing, and with an error that names the file and the reason when `ffprobe` cannot
read it or finds no stream.

### Scan validation

Before a scan starts, `scan` validates the probed video with the default thresholds (2 seconds,
640x480, on the coded frame before the rotation). It is rejected when it is shorter than
the minimum duration, narrower or shorter than the minimum resolution, or has no usable
frame. Each rejection names the field and the value that failed, for example the duration of
a 0.5 second video checked against a minimum of 2 seconds.

The `VideoSource` record carries the video path, its `VideoMeta` and the working directory
from one step to the next.

### Frame extraction

`extractFrames` (module `Scan3D.Frames`) decodes a `VideoSource` at a target rate with
`ffmpeg`, called through `System.Process.Argv` (an argument vector, never a shell), and writes
one image per kept frame into the working directory. A 30 fps MP4 decoded at 3 fps gives
roughly one frame in ten. Each frame carries its index in the source video and a sharpness
score. It fails with an error that names the source when the video is missing or unreadable.

Each frame is scored by the variance of its Laplacian. A frame is dropped when its score is
below the sharpness threshold, and when it differs from the last kept frame by less than the
motion threshold (a near-duplicate). The result is a `FrameSet`: the kept frames, each with its
path, index and score, and the count of dropped frames (blurred and near-duplicates together).
The sharpness filter runs first, so a blurred frame never serves as the dedup reference. Both
thresholds are set through `FramesOptions` (`extractFramesWith`); the defaults are
`defaultSharpnessThreshold` and `defaultMotionThreshold`. `frames.json` stores the frame paths
relative to the working directory.

`scan3d frames VIDEO WORKDIR` runs the extraction and reports the kept and dropped counts. It
needs `ffmpeg` on the `PATH`.

### Reconstruction

`reconstruct` (module `Scan3D.Reconstruct`) turns a `FrameSet` into a `Reconstruction` by
shelling COLMAP, or GLOMAP for the mapping stage, through `System.Process.Argv` (an argument
vector, never a shell). It runs the stages in order: feature extraction, matching, incremental
mapping, undistortion, dense reconstruction and meshing. The `Reconstruction` names a mesh, a
sparse point cloud and the camera poses, for example from a `FrameSet` of overlapping sharp
frames.

Each stage writes a flag file in the working directory, so a retry skips a finished stage: if the
feature-extraction flag already exists, that stage is not run again. A failed stage fails with an
error that names the stage and the tool, for example the mapping stage and COLMAP, followed by the
last lines of its stderr. Only the frames of the `FrameSet` are read (each must be under the working
directory); if the frame set or the mapper changes, the results that depend on it are discarded and
rerun. No time limit is set, since dense reconstruction can take hours.

`scan3d reconstruct WORKDIR` runs the reconstruction, writes the `Reconstruction` and reports the
mesh path. It needs `colmap` on the `PATH`.

### Mesh cleaning

`cleanMesh` (module `Scan3D.Mesh`) turns a `Reconstruction` into a `CleanedMesh` through a
delegated mesh tool (a PyMeshLab script), run through `System.Process.Argv` (an argument vector,
never a shell). It decimates the mesh, orients its faces coherently, closes its holes and rescales
it. For example, a noisy mesh with a hole comes out decimated, oriented and watertight. The
`CleanedMesh` carries the mesh path, the scale factor and the unit.

The metric scale (module `Scan3D.Mesh.Scale`) comes from an ArUco marker of a known size, for
example 100 mm, detected in the frames with OpenCV. The camera poses place the four corners of the
marker in the mesh units, and the factor that makes the marker side equal to its real size turns
the mesh units into metres. When no ArUco marker is detected in the frames, `cleanMesh` fails with
an error that names the missing ArUco marker, and no `CleanedMesh` is written.

`scan3d clean WORKDIR` runs the cleaning, writes the `CleanedMesh` to `cleaned-mesh.txt` in the
working directory and reports the scale. It needs `colmap` and a Python 3 with `opencv` (ArUco) and
`pymeshlab` on the `PATH`.

## Exporting OpenSCAD

`exportOpenSCAD` renders a `CleanedMesh` into a `.scad` file. The file has a header that names the
unit of the mesh, a body that imports the mesh, and a parameter list that exposes the mesh as a
parametric object. The output is deterministic: the same `CleanedMesh` always produces the same file.

```openscad
// unit: metres
scale_factor = 0.137;
translate_offset = [0, 0, 0];
bbox_size = undef;
cut_z_min = undef;
cut_z_max = undef;
cut_extent = 1000;

difference()
{
  intersection()
  {
    translate(translate_offset) scale(scale_factor) import("model.ply");
    if (!is_undef(bbox_size)) cube(bbox_size, center = true);
  }
  if (!is_undef(cut_z_min)) translate([0, 0, cut_z_min - cut_extent / 2]) cube(cut_extent, center = true);
  if (!is_undef(cut_z_max)) translate([0, 0, cut_z_max + cut_extent / 2]) cube(cut_extent, center = true);
}
```

The primitives are named parameters with fixed defaults:

- `translate_offset = [0, 0, 0]` positions the object.
- `bbox_size = undef` sets the bounding box.
- `cut_z_min = undef` and `cut_z_max = undef` are the lower and upper cutting planes.
- `cut_extent = 1000` is the cutting extent.

A parameter that is `undef` is not applied; the body guards each one with `is_undef`.

The renderer is assembled from small pieces in `Scan3D.OpenSCAD`: `scadString` and `scadNumber`
format Haskell values as OpenSCAD literals, `meshRef` names the mesh, `renderScad` renders the file
to a `String`, and `exportOpenSCAD :: CleanedMesh -> FilePath -> IO ()` writes it.

`scan3d openscad WORKDIR` reads `<dir>/cleaned-mesh.txt`, writes `<dir>/model.scad` and reports the
path it wrote. A missing record fails and names the file.

## Granulometry

`granulometry` (module `Scan3D.Granulometry`) measures the grains of a `CleanedMesh`, a metric mesh
of a pile of pebbles. It is optional and off by default. It segments the mesh into grains through a
delegated tool, run through `System.Process.Argv` (an argument vector, never a shell), by curvature
thresholding or a watershed. The tool must give one grain per pebble of the mesh.

Each grain gets an equivalent sieve diameter, the cube root of the product of its three axis lengths
`(a·b·c)^(1/3)`. A grain with axes 2, 4 and 8 has a diameter of 4. A grain with a non-positive axis
fails with `NonPositiveAxis`, which names the axis (`data Axis = A | B | C`) and its value.

The `SizeDistribution` record holds the per-grain diameters, the cumulative size curve, and D10, D50
and D90, the diameters under which 10%, 50% and 90% of the grains fall. The quantiles use the type 7
rule (linear interpolation between the sorted diameters). For the diameters 1 to 10 mm, D10 is 1.9 mm,
D50 is 5.5 mm and D90 is 9.1 mm.

`scan3d granulometry WORKDIR` runs the segmentation and reports D10, D50 and D90, and writes the
size distribution to `WORKDIR/size-distribution.json`. It needs an executable named `scan3d-grains`
on the `PATH`; the tool is not provided by this library. Its contract: it is run as
`scan3d-grains <mesh-path>` (the metric `clean.ply` of the working directory, in metres), and it
prints on standard output one grain per line, the three axis lengths in metres separated by spaces.
It must exit with 0; a non-zero exit, a timeout (one hour) or a line that is not three positive
numbers fails the command.

## Build and test

The compiler and cabal are pinned with [devenv](https://devenv.sh):

```bash
devenv shell -- lib-ci      # build, tests, cabal check, docs, and a build from the source tarball
devenv shell -- lib-test    # the tests only
```

Without devenv, a GHC listed in `tested-with` and `cabal test` are enough.

## Versions and releases

Versions follow the [Package Versioning Policy](https://pvp.haskell.org). Each release is a tag
`v<version>`, a GitHub release with the source tarball, and the same tarball on
[Hackage](https://hackage.haskell.org/package/scan3d-pipeline). See [CHANGELOG.md](CHANGELOG.md).

## Contributing

Issues and pull requests are welcome: see [CONTRIBUTING.md](CONTRIBUTING.md). To report a
vulnerability, see [SECURITY.md](SECURITY.md).

## License

[MIT](LICENSE)
