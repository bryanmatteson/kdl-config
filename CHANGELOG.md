# Changelog

All notable changes to this project are documented here. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and versions follow
[Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- `Identifier`, a validated string newtype that renders as a bare KDL
  identifier in canonical and round-trip output.
- Struct-level `#[kdl(sort = "...")]` control for canonical, declaration, or
  lexicographical field ordering.

## [0.4.0] - 2026-07-29

### Added

- Exact same-type cross-field validation, including explicit NaN rejection.
- Runtime support for `i8`, `i16`, `isize`, `u8`, and `u16` fields.
- Source filenames in file and imported-fragment diagnostics.
- Canonical `KdlEncode` support for every `KdlRender` type.
- CI, runnable examples, and release/contributor documentation.

### Changed

- Later loader layers now recursively overlay earlier same-name nodes as
  documented, while `+`, `-`, `!`, and `~` retain explicit merge semantics.
- Round-trip updates preserve the original implicit attribute/value placement.
- `Option<Vec<T>>` count validation skips `None`, consistently with other
  optional validation.
- `Weight` deserialization now enforces its finite `0.0..=1.0` invariant.
- `NodeLocation` carries an optional source path and is no longer `Copy`.
- The minimum supported Rust version is 1.88.

### Fixed

- Document-mode round-trip mutations and multi-node layered documents.
- Loader provenance reports disagreeing with the value selected by a layer.
- Precision loss in large-integer cross-field comparisons.
- Silent no-op validation for incompatible rule/type combinations and
  pattern validation without the `regex` feature.
- `f32` overflow converting finite KDL values to infinity.
- Name-local node-path indexes, quoted document wrappers, nested formatter
  edits, zero-duration display, and imported-fragment error locations.
- Derive attributes that previously ignored unknown keys or invalid literal
  shapes now produce compile-time errors.

[Unreleased]: https://github.com/bryanmatteson/kdl-config/compare/v0.4.0...HEAD
[0.4.0]: https://github.com/bryanmatteson/kdl-config/compare/v0.3.0...v0.4.0
