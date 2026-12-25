# ChangeLog / ReleaseNotes

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog][], and this project adheres to
[Haskell Package Versioning Policy (PVP)][PVP].


## [Unreleased][]

_Currently unreleased changes, do not rely on current version number._

### Fixed

* References in documentation.

### Changed

* Unconditionally providing `instance Arbirary (Equivalence a)`, previously
  provided only when building with [`QuickCheck`][QuickCheck] ≥2.17.
* Small documentation updates.

## [0.0.2.1][] - 2026-12-23

_Uploaded to Hackage_

### Fixed

* Links in Changelog

### Changed

* Small documentation updates.
* Better README


## [0.0.2.0][] - 2026-12-23

_Not uploaded to Hackage_

### Fixed

* `Data.Foldable1` missing when building with [`base`][base] < 4.18, fixed by
  depending on `foldable1-classes-compat` when building with GHC < 9.6.

### Changed

* Small documentation updates.


## 0.0.1.0 - 2026-12-22

_Initial version._



[PVP]:
  https://pvp.haskell.org/
  "Haskell Package Versioning Policy"

[Keep a Changelog]:
  https://keepachangelog.com/en/1.0.0/
  "Keep a Changelog v1.0.0"

[base]:
  https://hackage.haskell.org/package/base
  "base package on Hackage"

[QuickCheck]:
  https://hackage.haskell.org/package/QuickCheck
  "QuickCheck package on Hackage"

[Unreleased]: https://github.com/trskop/ternary/compare/0.0.2.1...HEAD
[0.0.2.0]: https://github.com/trskop/ternary/compare/0.0.1.0...0.0.2.0
[0.0.2.1]: https://github.com/trskop/ternary/compare/0.0.2.0...0.0.2.1
[0.1.0.0]: https://github.com/trskop/ternary/compare/0.0.2.1...0.1.0.0
