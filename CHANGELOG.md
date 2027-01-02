# Changelog

All notable changes to `scan3d-pipeline` are listed here. Versions follow the
[Package Versioning Policy](https://pvp.haskell.org): `A.B.C.D`, where `A.B` changes when the API
breaks, `C` when something is added and `D` for a fix.

## Unreleased

- First version, extracted from two applications that each had their own copy of this code.
- Add the `scan3d` command-line tool (`Scan3D.CLI`) and the `ffprobe` video probe (`Scan3D.CLI.Probe`).
- Add frame extraction (`Scan3D.Frames`): decode a video with `ffmpeg`, score each frame by Laplacian variance, and drop blurred and near-duplicate frames.
- Add reconstruction (`Scan3D.Reconstruct`): turn a `FrameSet` into a `Reconstruction` (mesh, sparse point cloud and camera poses) by running the COLMAP or GLOMAP stages through `argv-process`, skipping the stages already finished.
- Add mesh cleaning (`Scan3D.Mesh`, `Scan3D.Mesh.Scale`): turn a `Reconstruction` into a `CleanedMesh` by decimating, orienting and closing the mesh with MeshLab, and rescale it to metres from an ArUco marker of known size.
- Export a cleaned mesh as parametric OpenSCAD code (`Scan3D.OpenSCAD`, `scan3d openscad`).
- Measure the grain size of a `CleanedMesh` (`Scan3D.Granulometry`, `scan3d granulometry`): segment the grains into one per pebble through a delegated tool, give each an equivalent sieve diameter, and report the cumulative size distribution with D10, D50 and D90.
