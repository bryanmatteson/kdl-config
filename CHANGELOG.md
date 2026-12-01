# Changelog

All notable changes to this project are documented here. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and versions follow
[Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [0.5.0] - 2026-12-01

### Breaking Changes

- `Value::String` now stores `KdlStr` (an inline small-string type storing up to
  23 bytes without heap allocation) instead of `String`. `From<String>`,
  `From<&str>`, `Value::as_str()`, `Deref<Target = str>`, and `PartialEq` with
  `str`/`&str`/`String` continue to work; code matching `Value::String(s)` and
  requiring an owned `String` can call `s.into_string()` or `s.to_owned()`.
- `Node` uses a compact flat representation (`name: KdlStr`, inline-4 attribute
  storage, lazily allocated metadata) to eliminate per-node map/metadata heap
  allocations. Public accessor methods (`args()`, `attrs()`, `attr()`,
  `extra_attrs()`, `flags()`, `children()`, etc.) remain intact.
- `KdlRender` adds a default method `render_node_in(&self, arena, name) -> ArenaNode<'_>`
  (automatically overridden by derives for single-slab IR construction).

### Added

- **Arena-backed zero-copy decoding & single-digit allocations**:
  - `KdlArena` bump allocator (`new`, `with_capacity`, `for_source`, `reset`,
    `bytes_allocated`, `alloc`, `alloc_str`, `alloc_cow`, `alloc_slice_copy`).
  - Borrowed arena value and IR types: `ArenaIdent<'a>`, `ArenaLenientIdent<'a>`,
    `ArenaValue<'a>`, `ArenaNode<'a>`, and `ToArenaValue`.
  - `KdlDecodeIn<'a>`, `FromKdlValueIn<'a>`, `parse_str_in`,
    `parse_str_in_with_config`, `parse_file_in`, and `parse_file_in_with_config`.
  - `#[derive(Kdl)]`, `#[derive(KdlNode)]`, and `#[derive(KdlChoice)]` support
    for borrowed structs and enums carrying a lifetime `'a` (`&'a str`,
    `Cow<'a, str>`, `ArenaIdent<'a>`, `ArenaLenientIdent<'a>`, `&'a [T]`,
    `&'a mut [T]`, `#[kdl(rest_attrs)]` as `&'a [(&'a str, ArenaValue<'a>)]`,
    and `#[kdl(rest_children)]` as `&'a [ArenaNode<'a>]`).
  - `RoundTripIn<'a, T>`, `parse_str_roundtrip_in`, and
    `parse_str_roundtrip_in_with_config` for arena-backed format-preserving
    in-place edits.
- **Zero-allocation buffer rendering helpers**:
  - `to_kdl_into`, `to_kdl_document_into`, `to_kdl_document_into_with_config`,
    `RoundTripAst::to_kdl_into`, and `RoundTripIn::to_kdl_into`.
- **Inline small string**: `KdlStr` (re-exported at crate root), implementing
  `FromKdlValue`, `Display`, `Deref<Target = str>`, and optional `serde`.
- **Allocation & hardware performance benchmarks**: added `allocs` (counting
  global allocator) and `perf` (wall time, CPU time, hardware instructions/cycles)
  benchmarks under `crates/kdl-config/benches/`.

### Changed

- Replaced fallback parsing with a full zero-fallback KDL v2 streaming parser
  covering nested `/* /* */ */` comments, `/-` slashdash, `(type)` annotations,
  multiline/raw strings, underscores and radix literals, and streaming local
  sigil (`&name` / `*name`) fragment expansion.
- Streaming canonical rendering (`KdlRender`) and streaming format-preserving
  round-trip patching (`KdlUpdate::patch_stream`) avoid intermediate `KdlDocument`
  and `Node` allocations on the common path.
- Internal derive-codegen helper re-exports are now `#[doc(hidden)]` for cleaner
  API documentation.

### Fixed

- `Node::render` now honors `bare_identifiers` consistently with `render_node`
  and `ArenaNode::render`.

## [0.4.5] - 2026-07-30

### Added

- Keyed partial child support (`#[kdl(partial_key)]`) for `#[derive(KdlPartial)]`.

## [0.4.4] - 2026-07-29

### Added

- `#[kdl(fallback)]` on a single `KdlChoice` newtype variant captures unmatched
  nodes as `KdlNode` or `Box<KdlNode>`. Explicit variants remain typed and take
  precedence.

### Fixed

- Explicitly modeled child fields now claim their canonical names and aliases
  before `children_any`, including when its choice has a wildcard fallback.

## [0.4.3] - 2026-07-29

### Added

- `#[kdl(rest_attrs)]` and `#[kdl(rest_children)]` capture unclaimed keyed
  attributes and child nodes without weakening the modeled fields around them.
  Canonical output places captured attributes after modeled attributes in key
  order and captured children after modeled children in source order.
- Struct-level `#[kdl(bare_identifiers)]` recursively prefers bare syntax for
  plain string values when they are legal KDL identifiers.
- Field-level `#[kdl(identifier)]` gives selected `String`, `Option<String>`,
  `Vec<String>`, and `Option<Vec<String>>` fields the same lenient rendering
  without changing the Rust domain model.

### Fixed

- Round-trip updates retain the exact representation and formatting of
  unchanged captured attributes and child subtrees.
- Empty defaulted value vectors no longer add an empty child node during an
  otherwise unrelated round-trip update.
- Round-trip updates keep plain strings quoted while identifier newtypes retain
  their requested bare representation.

## [0.4.2] - 2026-07-29

### Added

- `LenientIdentifier`, an unrestricted string newtype that renders as a bare
  KDL identifier when legal and as a quoted string otherwise.

### Changed

- Choice payload structs decode under the variant's node name, even when the
  payload has its own standalone `node = "..."` constraint.
- Node headers render keyed attributes before presence flags, matching the
  documented positionals → attributes → flags order.

### Fixed

- `children_any` now claims and updates only nodes accepted by its choice type,
  so it can coexist with named child and collection fields.
- Missing `Vec<T>` fields now default to empty unless marked `required`, as
  documented.

## [0.4.1] - 2026-07-29

### Added

- Struct-level `#[kdl(sort = "...")]` control for canonical, declaration, or
  lexicographical field ordering.
- Registry support for `Identifier` keys in `HashMap`, `BTreeMap`, and
  tuple-vector collections. The derive now recognizes `Identifier` fields as
  scalar-like without `#[kdl(scalar)]`.
- Exact same-type cross-field validation, including explicit NaN rejection.
- Runtime support for `i8`, `i16`, `isize`, `u8`, and `u16` fields.
- Source filenames in file and imported-fragment diagnostics.
- Canonical `KdlEncode` support for every `KdlRender` type.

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

## [0.4.0] - 2026-07-29

### Added

- `Identifier`, a validated string newtype that renders as a bare KDL
  identifier in canonical and round-trip output.

[Unreleased]: https://github.com/bryanmatteson/kdl-config/compare/v0.5.0...HEAD
[0.5.0]: https://github.com/bryanmatteson/kdl-config/compare/v0.4.5...v0.5.0
[0.4.5]: https://github.com/bryanmatteson/kdl-config/compare/v0.4.4...v0.4.5
[0.4.4]: https://github.com/bryanmatteson/kdl-config/compare/v0.4.3...v0.4.4
[0.4.3]: https://github.com/bryanmatteson/kdl-config/compare/v0.4.2...v0.4.3
[0.4.2]: https://github.com/bryanmatteson/kdl-config/compare/v0.4.1...v0.4.2
[0.4.1]: https://github.com/bryanmatteson/kdl-config/compare/v0.4.0...v0.4.1
[0.4.0]: https://github.com/bryanmatteson/kdl-config/compare/v0.3.0...v0.4.0
