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
-- TODO: a short example that compiles
```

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
