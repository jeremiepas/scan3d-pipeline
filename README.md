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

```haskell
import Scan3D.Mesh (CleanedMesh (..))
import Scan3D.Mesh.Scale (Unit (Metres))
import Scan3D.OpenSCAD (exportOpenSCAD)

main :: IO ()
main = exportOpenSCAD (CleanedMesh "model.ply" 0.137 Metres) "model.scad"
```

The record carries the cleaned mesh, the factor that took it to a metric scale and the unit, so
`exportOpenSCAD` always knows what the coordinates mean. From a phone video instead, run the chain:
`scan3d clean <dir>` writes `<dir>/cleaned-mesh.txt`, then `scan3d openscad <dir>` writes the `.scad`.

## Exporting OpenSCAD

`exportOpenSCAD` renders a `CleanedMesh` into a `.scad` file. The file has a header that names the
unit of the mesh, a body that imports the mesh, and a parameter list that exposes the mesh as a
parametric object. The output is deterministic: the same `CleanedMesh` always produces the same file.

```openscad
// unit: millimetres
scale_factor = 1.25
import("model.stl");

translate_offset = [0, 0, 0]
bbox_size = undef
cut_z_min = undef
cut_z_max = undef
cut_extent = 1000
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

The `scan3d` command has an `openscad` sub-command. It reads `<dir>/cleaned-mesh.txt` and writes
`<dir>/model.scad`, reporting the path it wrote. A missing record fails and names the file.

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
