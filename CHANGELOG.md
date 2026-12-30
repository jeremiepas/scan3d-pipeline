# Changelog

All notable changes to `scan3d-pipeline` are listed here. Versions follow the
[Package Versioning Policy](https://pvp.haskell.org): `A.B.C.D`, where `A.B` changes when the API
breaks, `C` when something is added and `D` for a fix.

## Unreleased

- First version, extracted from two applications that each had their own copy of this code.
- Add the `scan3d` command-line tool (`Scan3D.CLI`) and the `ffprobe` video probe (`Scan3D.CLI.Probe`).
- Add frame extraction (`Scan3D.Frames`): decode a video with `ffmpeg`, score each frame by Laplacian variance, and drop blurred and near-duplicate frames.
