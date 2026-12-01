# kdl-config

Strongly-typed configuration from KDL documents.

`kdl-config` maps KDL documents to Rust structs and enums through derive
macros. It supports attributes, arguments, child nodes, validation, rendering,
round-trip updates, and layered configuration. It requires Rust 1.88 or newer
and uses [KDL 6.5.0](https://kdl.dev/).

## Installation

Add the following to your `Cargo.toml`:

```toml
[dependencies]
kdl-config = "0.5"
```

Optional features:

- `regex` (default) — enables runtime `pattern` validation via the `regex` crate.
- `serde` — enables `Serialize` and `Deserialize` support on built-in newtypes (`Duration`, `Weight`, `PositiveCount`, `Identifier`, `LenientIdentifier`, `KdlStr`, `Scalar`) and `Serialize` on arena identifier types (`ArenaIdent`, `ArenaLenientIdent`).

## Quick Start

```rust
use kdl_config::{KdlNode, parse_str};

#[derive(Debug, KdlNode)]
#[kdl(node = "config")]
struct MyConfig {
    #[kdl(attr)]
    name: String,
    #[kdl(attr)]
    count: i32,
}

fn main() {
    let config: MyConfig = parse_str(r#"config name="demo" count=10"#).unwrap();
    println!("{:?}", config);
}
```

## Parse Config and Root Wrapping

`parse_str_with_config` accepts a `ParseConfig` with root and preprocessing controls:

- `RootMode::Strict` (default): input must contain exactly one top-level node.
- `RootMode::WrapExpectedNode { name }`: if parsing fails due to multiple top-level nodes or root name mismatch, input is retried as `name { ... }`.
- `RootMode::Document { name }`: always treat the document body as the children of an implicit `name { ... }` wrapper.
- `expand_fragments` (default `true`): run fragment preprocessing before typed decoding. `false` is an absolute bypass: no directives are inspected and no imports are read.
- `fragment_syntax` (default `FragmentSyntax::Sigil`): use `&name` declarations, `*name` header splats, and `@import`. Set `FragmentSyntax::LegacyKeywords` to accept the pre-0.3 `fragment`/`with`/`from` language.

```rust
use kdl_config::{ParseConfig, RootMode, parse_str_with_config};

#[derive(kdl_config::KdlNode)]
#[kdl(node = "config")]
struct EmbeddedConfig {
    name: String,
    count: i32,
}

let cfg: EmbeddedConfig = parse_str_with_config(
    r#"
name "demo"
count 10
"#,
    &ParseConfig {
        root_mode: RootMode::WrapExpectedNode {
            name: "config".to_string(),
        },
        ..ParseConfig::default()
    },
)
.unwrap();
```

For a whole typed dialect, put the policy on its root derive instead:

```rust
#[derive(kdl_config::KdlNode)]
#[kdl(node = "machina", fragments = false)]
struct MachinaDocument {
    #[kdl(children, name = "artifact.binary")]
    artifacts: Vec<ArtifactBinary>,
}
```

The derive policy is honored by typed string parsing, round-trip parsing, and typed `KdlLoader` loads. Untyped helpers have no root type to inspect, so use `parse_config_with_config`, `parse_node_with_config`, or `loader::load_kdl_file_with_config` with `expand_fragments: false` there. A field-level fragment switch is not supported because preprocessing occurs before field routing; quote an individual sigil or directive to keep it literal.

## Crate Architecture

The workspace contains two crates:

| Crate | Purpose |
| --- | --- |
| `kdl-config` | Runtime library with traits, parsing, rendering, round-trip, schema, fragments, and layered config loading. Re-exports derive macros. |
| `kdl-config-derive` | Proc-macro crate providing `#[derive(KdlNode)]`, `#[derive(KdlValue)]`, `#[derive(KdlChoice)]`, `#[derive(KdlSchema)]`, `#[derive(KdlMerge)]`, `#[derive(KdlPartial)]`, and the unified `#[derive(Kdl)]`. |

Users only need to depend on `kdl-config`; derive macros are re-exported automatically.

## Derive Macros

| Macro | Use Case |
| --- | --- |
| `KdlNode` | Structs and tagged enums: maps KDL nodes to Rust types. |
| `KdlValue` | Unit enums and newtype structs: maps KDL scalar values to Rust types via `FromKdlValue`. |
| `KdlChoice` | Choice enums: selects variant by node name. |
| `KdlSchema` | Schema generation: registers schema definitions for types. |
| `KdlMerge` | Generates `DeepMerge` impls for structs **and enums** (enums replace by default), with per-field merge policy and `#[kdl(skip)]`-aware (skip fields keep `self`). |
| `KdlPartial` | On a base struct (no `partial_for`), **generates** the recursive `*Partial` mirror + `PartialConfig` impl. The explicit `#[kdl(partial_for = "...")]` mirror form is still supported. |
| `Kdl` | Unified macro: dispatches to the above based on `#[kdl(choice)]`, `#[kdl(value)]`, or `#[kdl(schema)]` attributes. |

## Core Traits

| Trait | Description |
| --- | --- |
| `KdlDecode` | Parse a typed owned config from KDL (`parse_str`, `parse_file`). |
| `KdlDecodeIn<'a>` | Parse a typed borrowed config directly into a `KdlArena` (`parse_str_in`, `parse_file_in`) with single-digit total allocations. |
| `KdlRender` | Render a value into canonical KDL text (`to_kdl`, `to_kdl_into`) or IR (`render_node`, `render_node_in`). |
| `KdlUpdate` | Update an existing KDL document in-place while preserving comments and formatting (`RoundTripAst`, `RoundTripIn`). |
| `KdlEncode` | Encode a value into a new `KdlNode`. |
| `KdlSchema` | Describe the KDL schema for a type. |
| `FromKdlValue` | Convert a KDL scalar value to an owned Rust type. |
| `FromKdlValueIn<'a>` | Convert a KDL scalar value to a borrowed (`&'a str`, `ArenaIdent<'a>`, `ArenaValue<'a>`) or owned Rust type inside a `KdlArena`. |
| `DeepMerge` | Merge one typed value onto another (`self.deep_merge(other)`). |
| `PartialConfig<T>` | Apply an optional overlay shape to a complete base config (`apply_to`). |

## Arena-Backed Zero-Copy Decoding

For performance-sensitive workloads (large configs, hot reloads, compilers/PLNs, or server request loops), derive `KdlNode`, `KdlChoice`, or `Kdl` on structs and enums carrying a lifetime `'a` and decode into a `KdlArena`:

```rust
use kdl_config::{ArenaIdent, KdlArena, KdlNode, parse_str_in, to_kdl_into};

#[derive(Debug, KdlNode)]
#[kdl(node = "server")]
struct ServerRef<'a> {
    #[kdl(positional = 0)]
    name: ArenaIdent<'a>,            // borrowed bare identifier (0 allocs)
    #[kdl(attr)]
    host: &'a str,                   // borrows directly from input `&str`
    #[kdl(attr)]
    port: u16,
    #[kdl(children, name = "route")]
    routes: &'a mut [RouteRef<'a>],  // slice stored inside `KdlArena`
}

#[derive(Debug, KdlNode)]
#[kdl(node = "route")]
struct RouteRef<'a> {
    #[kdl(positional = 0)]
    path: &'a str,
}

let src = r#"server api host="localhost" port=8080 { route "/health" }"#;

// 1 heap allocation for the entire decoded tree:
let mut arena = KdlArena::for_source(src);
let server: ServerRef<'_> = parse_str_in(&arena, src).unwrap();
assert_eq!(server.host, "localhost");
assert_eq!(server.routes[0].path, "/health");

// Render into a reusable buffer (0 allocs once sized):
let mut buf = String::with_capacity(256);
to_kdl_into(&server, "server", &mut buf);

// Reset and reuse the arena on subsequent parses (0 heap allocations):
drop(server);
arena.reset();
let server2: ServerRef<'_> = parse_str_in(&arena, src).unwrap();
assert_eq!(server2.port, 8080);
```

Arena-backed structs also support:
- **File loading**: `parse_file_in(&arena, path)` / `parse_file_in_with_config` stores the file source in `arena` so you do not need to manage a separate `String`.
- **Residual capture**: `#[kdl(rest_attrs)]` as `&'a [(&'a str, ArenaValue<'a>)]` and `#[kdl(rest_children)]` as `&'a [ArenaNode<'a>]`.
- **Single-slab IR**: `value.render_node_in(&arena, "root")` builds an `ArenaNode<'_>` tree directly inside `arena` (works on both owned and arena structs).
- **Format-preserving in-place edits**: `parse_str_roundtrip_in(&arena, src)` lets you mutate `&'a mut [T]` children and fields in place and patch directly back into a `String` (`to_kdl`) or reusable buffer (`to_kdl_into`).

Choose **owned structs** (`String`, `Vec<T>`) when you want `'static` values stored across threads or need schema generation, validation rules, `flatten`, `registry`, `children_map`, `from`/`try_from`, or `KdlPartial`/`KdlMerge`. Choose **arena structs** (`&'a str`, `&'a mut [T]`) when you want minimal heap allocations and maximum throughput.

### Performance

Benchmarked on a 2,500-node KDL catalog (154 KiB, `cargo bench -p kdl-config --bench allocs` and `--bench perf` on Apple Silicon):

| Operation | Allocs | Temp bytes | Throughput |
| --- | ---: | ---: | ---: |
| Stock `kdl` crate (`KdlDocument::parse`) | 1,059,520 | 22.24 MiB | ~4 MiB/s |
| Owned `parse_str_with_config::<Catalog>` | 2,251 | 0 B | ~210 MiB/s |
| Arena `parse_str_in_with_config::<CatalogRef>` (fresh) | **1** | **0 B** | **~238 MiB/s** |
| Arena `parse_str_in_with_config::<CatalogRef>` (reused) | **0** | **0 B** | **~240 MiB/s** |
| `render_node_in` (2,501-node `ArenaNode` IR) | **1** | **0 B** | **~1,050 MiB/s** |
| `to_kdl_into` (reusable buffer) | **0** | **0 B** | **~957 MiB/s** |
| `parse_str_roundtrip_in` + edit + `to_kdl` (70 KiB tree) | **2** | — | **~144 MiB/s** |

### Open Choice Enums

Use one `#[kdl(fallback)]` variant when a choice enum has known cases but must
also retain nodes introduced by other producers:

```rust
use kdl_config::{KdlChoice, KdlNode};

#[derive(KdlChoice)]
enum Provider {
    #[kdl(name = "aws")]
    Aws(AwsProvider),

    #[kdl(fallback)]
    Other(Box<KdlNode>),
}
```

The fallback must be a single-field tuple variant containing `KdlNode` or
`Box<KdlNode>`. The boxed form keeps the enum compact and is usually the better
default. Explicit variants are tried first. A fallback therefore accepts every
other node name without weakening the typed cases.

An unchanged fallback node retains its original syntax, comments, and
formatting in round-trip mode. Semantic changes are applied from the caller's
`KdlNode` AST, so formatting the mutation leaves untouched is retained.
Canonical rendering formats the captured subtree normally. Its schema branch
is an unnamed, open node.

On a parent, explicitly named child fields claim their nodes before
`children_any`, regardless of declaration order. Use one fallback
`children_any` field at a given structural level; two wildcard fields would
describe the same input.

## Features

- **Declarative Mapping**: Use derive macros to map KDL nodes to Rust structs and enums.
- **Attributes & Arguments**: Map KDL keyed attributes, positional arguments, and flags to struct fields.
- **Naming & Aliasing**: Rename fields with `rename_all`, override names with `name = "..."` or `name = any("a", "b")`, and add aliases with `alias`.
- **Children**: Collect child nodes into `Vec`, `HashMap`, or nested structs — including `registry` and `children_map` patterns.
- **Flattening**: Inline nested struct fields into the parent node with `flatten`.
- **Defaults**: Supply defaults with `default`, `default = value`, or `default_fn = "path"`.
- **Type Conversion**: Decode through intermediate types with `from = "Type"` or `try_from = "Type"` for newtypes, validated wrappers, and domain types.
- **Validation**: Declare constraints on fields and structs — numeric ranges, string rules (byte length and character count), collection sizes, cross-field comparisons, regex patterns, and custom functions — all enforced at decode time with per-field source locations in error messages.
- **Post-Decode Hooks**: Normalize or reject fully-decoded structs with `#[kdl(post_decode = "path")]`.
- **Conflict Resolution**: Control duplicate handling with `conflict = "error" | "first" | "last" | "append"`.
- **Selectors**: Advanced key/discriminator extraction with `select(...)` (supports `arg(N)`, `attr("name")`, `name`, `func("path")`, and `any(...)`).
- **Tagged Child Fields**: Parent-selected child enum variants with explicit attr hoisting for terse simple cases.
- **Fragments**: Reusable configuration templates with insert nodes and `~` merge patches, expanded before parsing.
- **Layered Configs**: Load and merge multiple KDL files with `KdlLoader`, using modifier signals (`+`, `-`, `!`) for merge control.
- **Typed Overlay Merging**: Derive `KdlMerge` and `KdlPartial` to remove manual merge boilerplate.
- **Round-trip Rendering**: Parse, modify, and re-serialize KDL while preserving original formatting via `RoundTripAst`.
- **Schema Generation**: Generate KDL schema metadata for your types with `KdlSchema`.
- **Deny Unknown**: Reject unrecognized attributes and children with `deny_unknown`.
- **Path Re-rooting**: Decode fields from nested paths with `path = "a.b"` or `path = "/a.b"`.
- **Built-in Newtypes**: `Duration`, `Weight`, `PositiveCount`, `Identifier`, `LenientIdentifier`, `KdlStr`, `ArenaIdent<'a>`, `ArenaLenientIdent<'a>`, and `Scalar<T>` for common config value patterns.
- **Arena-Backed Zero-Copy Decoding**: `KdlArena`, `parse_str_in`, `parse_file_in`, `RoundTripIn`, `ArenaNode`, and `render_node_in` for single-digit (or zero when reused) heap allocations.
- **Zero-Alloc Buffer Rendering**: `to_kdl_into`, `to_kdl_document_into`, `RoundTripAst::to_kdl_into`, and `RoundTripIn::to_kdl_into`.
- **Identifier Rendering**: Prefer bare syntax recursively with `#[kdl(bare_identifiers)]` or on selected string fields with `#[kdl(identifier)]`.
- **Configurable Field Ordering**: `#[kdl(sort = "canonical" | "declaration" | "lexicographical")]` controls canonical KDL field order.
- **Serde Integration**: Optional `serde` feature for serialization/deserialization of built-in newtypes.

## Naming and Aliasing

Rename all fields on a struct with `rename_all`, override individual field names, and add aliases:

```rust
use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "config", rename_all = "kebab-case")]
struct Config {
    // KDL key: "log-level" (from rename_all)
    log_level: String,

    // KDL key: "output" (explicit override)
    #[kdl(name = "output")]
    output_path: String,

    // accepts "mode", "run-mode", or "m" in KDL
    #[kdl(name = any("mode", "run-mode"), alias = "m")]
    mode: String,
}
```

```kdl
config log-level="info" output="/var/log" mode="fast"
```

## Booleans

Boolean fields support three modes:

1. `presence+value` (default): accepts flags (e.g., `enabled`, `no-enabled`) and explicit values (`enabled=#true`).
2. `value-only`: accepts only explicit values (`enabled=#true` or `enabled=#false`), no flags.
3. `presence-only`: accepts only the **positive** flag token (e.g., `enabled`); negative flags are rejected.

Example:

```rust
use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "config")]
struct Config {
    #[kdl(attr)]
    enabled: bool,
    #[kdl(attr, bool = "value-only")]
    strict: bool,
    #[kdl(attr, bool = "presence-only")]
    fast: bool,
}
```

KDL example for the struct above:

```kdl
config enabled strict=#true fast
```

## Positional Lists

Collect all positional arguments into a `Vec<T>` with `positional = "rest"`:

```rust
use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "config")]
struct Config {
    #[kdl(attr, positional = "rest")]
    sources: Vec<String>,
}
```

```kdl
config "main" "docs" "api"
```

Add `identifier` when bare-legal strings should remain bare and other strings
should remain quoted. A positional rest field can serve as the positional
capture surface for open KDL, but it claims every positional argument and
cannot be combined with indexed positional fields.

## Children Maps

Collect map-like child nodes into `HashMap` or `Vec<(K, V)>` with `children_map`.

Key from child name:

```rust
use std::collections::HashMap;
use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "indexing")]
struct IndexingConfig {
    #[kdl(attr)]
    chunk_size: i64,
}

#[derive(KdlNode)]
struct CategoryOverrides {
    #[kdl(child)]
    indexing: IndexingConfig,
}

#[derive(KdlNode)]
#[kdl(node = "config")]
struct Config {
    #[kdl(children_map)]
    categories: HashMap<String, CategoryOverrides>,
}
```

```kdl
config {
    docs { indexing chunk_size=3000 }
    code { indexing chunk_size=2000 }
}
```

Key from first arg (or `key_attr`/`key_fn`) with `map_node`:

```rust
#[derive(KdlNode)]
#[kdl(node = "config")]
struct Config {
    #[kdl(children_map, map_node = "category")]
    categories: Vec<(String, CategoryOverrides)>,
}
```

```kdl
config {
    category "docs" { indexing chunk_size=3000 }
    category "code" { indexing chunk_size=2000 }
}
```

Notes:
- `key_arg`/`key_attr`/`key_fn` are only valid when `map_node` is set.
- `HashMap` renders deterministically (sorted by key); `Vec<(K, V)>` preserves insertion order.

## Selectors

Advanced key/discriminator selection uses `select(...)` with a selector and optional options.
Selectors are supported on `registry`, `children_map`, and choice enums.

Selector forms:
- `arg(N)` uses positional arg `N`
- `attr("name")` uses an attribute value
- `name` uses the child node name
- `func("path::to::fn")` calls a helper function
- `any(...)` tries multiple selectors in order

Options:
- `consume` removes the selected token before parsing the child
- `preserve` keeps the selected token (default)
- `inject`/`inject="field"` injects the selected value into a field (where supported)

Example (children map key from attribute, consuming it before parsing the child):

```rust
#[derive(KdlNode)]
#[kdl(node = "config")]
struct Config {
    #[kdl(children_map, map_node = "category", select(attr("name"), consume))]
    categories: HashMap<String, CategoryOverrides>,
}
```

Example (enum discriminator from attr or arg):

```rust
#[derive(Kdl)]
#[kdl(node = "choice", select = any(attr("type"), arg(0)))]
enum Choice {
    #[kdl(tag = "alpha")]
    Alpha,
    #[kdl(tag = "beta")]
    Beta,
}
```

## Tagged Child Fields

Tagged child fields let a parent node select a child enum variant with a keyed
attribute while keeping advanced configuration grouped under the child node.

Derive shape:

```rust
use kdl_config::KdlNode;

#[derive(Debug, KdlNode)]
#[kdl(node = "semantic")]
struct SemanticConfig {
    #[kdl(child, tag_attr = "provider", hoist_attrs = any("model"))]
    provider: SemanticProvider,

    #[kdl(child, tag_attr = "backend")]
    backend: VectorBackend,
}
```

Canonical KDL:

```kdl
semantic provider=ollama backend=qdrant model="nomic-embed-code-safe" {
    provider endpoint="http://localhost:11434"
    backend endpoint="http://localhost:6333"
}
```

Behavior:

- `provider=ollama` selects the `provider` enum variant.
- `model="..."` on `semantic` is hoisted into the selected provider payload.
- `provider { ... }` holds non-hoisted advanced provider configuration.
- `hoist_attrs` requires `tag_attr`.
- Child-local discriminator attrs are rejected for tagged child fields; the discriminator must live on the parent node.
- If a hoisted attr is authored both on the parent and inside the child node, parsing fails with a conflict error.

Canonical rendering keeps variant selection and hoisted simple attrs on the parent node, and uses the child block only for advanced nested settings.

## Fragments

Fragments are type-scoped KDL AST templates expanded before typed decoding. Sigil syntax is canonical and enabled by default:

```kdl
&linux artifact.binary provider="provider.artifact.local-cas" target="linux-amd64-gnu" {
    lifecycle prevent-destroy=#true
}

artifact.binary "machina-hostd" *linux {
    from value="rust.binary.machina-hostd/binary"
}
```

`&linux artifact.binary ...` registers the remaining header entries and children under `(artifact.binary, linux)`. An unquoted positional `*linux` true-splices those header entries at the marker and merges fragment children before local children. Multiple splats apply left to right; later fragments win fragment-property conflicts, and local properties after all splats win. A splat after a local property is rejected. Local duplicate properties are left intact for the typed conflict policy.

Shared libraries use top-level relative imports:

```kdl
@import "fragments/artifacts.kdl"

artifact.binary "machina-hostd" *linux
```

Imported files may contain only comments, `@import` directives, and `&name` declarations. Imports are transitive, canonical-path diamond imports are deduplicated, and missing imports, cycles, absolute paths, or duplicate `(type, name)` definitions are errors. Use the file-aware `parse_file`, `parse_file_with_config`, `parse_file_roundtrip`, `parse_file_roundtrip_with_config`, `load_kdl_file_with_config`, or file-backed `KdlLoader` APIs. String, direct-AST, text-layer, and node-layer inputs reject `@import` because they have no source origin.

Imports use normal `std::fs` path resolution. Relative `..` traversal and symlinks are followed, with no sandbox or custom resolver; file-aware import APIs are therefore for trusted local configuration. Absolute import paths remain rejected.

Local directives remove or replace inherited header entries after splatting:

```kdl
source app *defaults {
    @unset "provider"
    @arg 1 local
    @arg 2
}
```

`@arg` indices address the final expanded positional list before any `@arg` changes. A value replaces the indexed argument; omitting it removes the argument. Duplicate or out-of-range indices are errors.

Quoted `"&name"`, `"*name"`, `"@import"`, `"@unset"`, and `"@arg"` are ordinary data. In sigil mode, bare `fragment`, `with`, and `from` are also ordinary domain vocabulary. Set `fragment_syntax: FragmentSyntax::LegacyKeywords` for the pre-0.3 keyword language. Set `expand_fragments: false`, or put `#[kdl(fragments = false)]` on the root derived type, to bypass all fragment inspection and import I/O.

Default canonical and untyped rendering emits those domain names bare. When rendering for `LegacyKeywords`, use `to_kdl_with_config`, `to_kdl_document_with_config`, or `render_node_with_config`; these quote literal `fragment`, `with`, and `from` nodes so the legacy preprocessor cannot consume them.

Fragment-aware round-trip parsing snapshots imported definitions at parse time. Clean renders reproduce the original source; dirty renders keep `@import`, `&`, and `*`, write imported changes as local properties, `@unset`, `@arg`, and child merge overrides, and never rewrite imported files.

## Schema Generation

Derive `KdlSchema` (or use `#[derive(Kdl)]` with `#[kdl(schema)]`) to register schema definitions.

```rust
use kdl_config::{KdlNode, KdlSchema};
use kdl_config::schema::SchemaRegistry;

#[derive(KdlNode)]
#[kdl(node = "config")]
struct Config {
    #[kdl(attr)]
    name: String,
}

let mut registry = SchemaRegistry::default();
Config::register_definitions(&mut registry);
```

### Schema Overrides

Override schema metadata per struct or field with `#[kdl(schema(...))]`:

```rust
use kdl_config::Kdl;

#[derive(Kdl)]
#[kdl(node = "config", schema(name = "config_schema", description = "Config schema", deny_unknown))]
struct Config {
    #[kdl(attr)]
    #[kdl(schema(name = "title", description = "Title", optional))]
    name: String,

    #[kdl(positional = 0)]
    #[kdl(schema(kind = "integer", description = "Primary count"))]
    count: i64,

    #[kdl(attr)]
    #[kdl(schema(skip))]
    ignored: String,
}
```

## Validation

Add `#[kdl(validate(...))]` to fields or structs to enforce constraints at decode time. All field-level errors are collected and reported together with per-field source locations.

```rust
use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "server", validate(func = "check_server"))]
struct ServerConfig {
    #[kdl(validate(non_empty, max_len = 255))]
    host: String,

    #[kdl(validate(min = 1, max = 65535))]
    port: i64,

    #[kdl(validate(positive))]
    workers: i64,

    #[kdl(validate(less_than = "max_conns"))]
    min_conns: i64,
    max_conns: i64,
}

fn check_server(s: &ServerConfig) -> Result<(), String> {
    if s.host == "localhost" && s.workers > 4 {
        return Err("localhost limited to 4 workers".into());
    }
    Ok(())
}
```

**Supported rules:**

| Category | Rules |
| --- | --- |
| Numeric | `min`, `max`, `range(a,b)`, `multiple_of`, `positive`, `negative`, `non_negative`, `non_positive` |
| String (byte length) | `non_empty`, `min_len`, `max_len`, `len(a,b)`, `ascii`, `alphanumeric`, `pattern` |
| String (char count) | `min_chars`, `max_chars`, `chars(a,b)` |
| Collection | `min_items`, `max_items` |
| Cross-field (numeric) | `less_than`/`lt`, `lte`, `greater_than`/`gt`, `gte`, `equal_to`/`eq`, `not_equal_to`/`neq` |
| Cross-field (membership) | `exists_in`, `subset_of` |
| Custom | `func = "path::to::fn"` (field-level: `fn(&T) -> Result<(), String>`, struct-level: `fn(&Self) -> Result<(), String>`) |

`Option<T>` fields skip validation when `None`. `pattern` requires the `regex` feature (enabled by default).

### Post-Decode Hooks

Use `#[kdl(post_decode = "path")]` (or `#[kdl(post_decode(func = "path"))]`) to run a hook right after struct construction and before struct-level `validate(func = ...)` checks.

Hook signature:
- `fn(&mut Self) -> Result<(), String>`

```rust
fn normalize(cfg: &mut AppConfig) -> Result<(), String> {
    cfg.name = cfg.name.trim().to_string();
    if cfg.name.is_empty() {
        return Err("name must not be empty".to_string());
    }
    Ok(())
}

#[derive(KdlNode)]
#[kdl(node = "app", post_decode(func = "normalize"))]
struct AppConfig {
    #[kdl(attr)]
    name: String,
}
```

### Type Conversion

Decode through an intermediate type with `from` or `try_from` for newtypes and validated wrappers:

```rust
use kdl_config::KdlNode;

struct Port(u16);

impl TryFrom<i64> for Port {
    type Error = String;
    fn try_from(v: i64) -> Result<Self, String> {
        u16::try_from(v).map(Port).map_err(|_| format!("{v} is not a valid port"))
    }
}
impl From<Port> for i64 {
    fn from(p: Port) -> i64 { p.0 as i64 }
}

#[derive(KdlNode)]
#[kdl(node = "server")]
struct Server {
    #[kdl(try_from = "i64")]
    port: Port,
}
```

### Typed Overlay Merging

`KdlMerge` generates a `DeepMerge` implementation for structs and supports per-field policy:
- `#[kdl(merge = "deep")]` (default)
- `#[kdl(merge = "keep")]`
- `#[kdl(merge = "replace")]`
- `#[kdl(merge = "append")]`
- `#[kdl(merge(func = "path"))]`

It also works on **enums**. By default, the incoming variant replaces the
current variant; `#[kdl(merge(func = "..."))]` can provide different behavior.
Fields marked `#[kdl(skip)]` use `keep`, so derived or runtime state does not
need to implement `DeepMerge`.

`KdlPartial` has two forms:

1. **Generated:** derive it on the base struct without `partial_for`. The derive
   generates a sibling `*Partial` type and its recursive `PartialConfig`
   implementation. Value, attribute, and flag leaves become `Option<T>` and
   replace a value when set. Child structs recurse into their own `*Partial`
   types. A value `Vec` honors `merge = "append"`, maps merge by key, and
   `#[kdl(skip)]` fields are omitted and filled from the base. Omission always
   means "unchanged", never removal: that is what lets each layer express only
   its own correction while remaining composable with every lower layer.

   Repeated `children` can merge in place when their item type marks one
   required scalar identity with `#[kdl(partial_key)]`. The generated partial
   preserves the base order, applies only the fields present in the layer, and
   rejects an unknown key or a duplicate key in one partial document through
   `PartialConfig::try_apply_to`. A keyed partial does not append new children:
   a sparse partial cannot honestly construct a complete item. Use a complete
   lower layer, a keyed map, or an explicit application policy when additions
   are needed. Mark a child-placed enum, `children_any` collection, or another
   non-recursive leaf with `#[kdl(partial = "whole")]` for a wholesale
   replacement.

```rust
use kdl_config::merge::PartialConfig;
use kdl_config::{Kdl, KdlMerge, KdlPartial};

#[derive(Clone, Default, Kdl, KdlMerge, KdlPartial)]
struct Answer {
    #[kdl(attr)] provider: String,
    #[kdl(attr)] model: String,
    #[kdl(child)] agentic: Agentic,           // recurses -> AgenticPartial
}
// AnswerPartial / AgenticPartial are generated. A layer that sets only
// `provider` leaves `model` and `agentic` untouched.
```

```rust
use kdl_config::merge::PartialConfig;
use kdl_config::{Identifier, Kdl, KdlMerge, KdlPartial};

#[derive(Clone, Debug, Kdl, KdlMerge, KdlPartial)]
struct Port {
    #[kdl(attr, partial_key)] name: Identifier,
    #[kdl(attr)] ty: String,
}

#[derive(Clone, Debug, Kdl, KdlMerge, KdlPartial)]
struct Ports {
    #[kdl(children, name = "port", default)] ports: Vec<Port>,
}

// A layer can change only the named port. It cannot accidentally remove or
// add a sibling; an unknown name is reported by `try_apply_to`.
```

2. **Explicit:** provide a hand-written mirror with `partial_for`:

```rust
use kdl_config::merge::PartialConfig;
use kdl_config::{KdlMerge, KdlPartial};

#[derive(Clone, KdlMerge)]
struct AppConfig {
    name: String,
    retries: u32,
}

#[derive(KdlPartial)]
#[kdl(partial_for = "AppConfig")]
struct AppConfigPartial {
    name: Option<String>,
    retries: Option<u32>,
}

let merged = AppConfigPartial { name: None, retries: Some(5) }.apply_to(AppConfig {
    name: "stag".to_string(),
    retries: 1,
});
assert_eq!(merged.retries, 5);
```

### Custom Scalar Types

If you derive `KdlValue` (or implement `FromKdlValue`) for a custom scalar type and want to use it
in `attr`/`positional`/`value` placements, mark the field as scalar:

```rust
use kdl_config::{KdlNode, KdlValue};

#[derive(Clone, Debug, KdlValue)]
enum Mode {
    Fast,
    Safe,
}

#[derive(KdlNode)]
#[kdl(node = "config")]
struct Config {
    #[kdl(attr, scalar)]
    mode: Mode,
}
```

## Built-in Newtypes

| Type | Description |
| --- | --- |
| `Scalar<T>` | Generic wrapper for map value nodes and scalar shapes. Implements `KdlDecode`, `KdlRender`, `KdlUpdate`, and `FromKdlValue`. |
| `Duration` | Parses duration strings (e.g., `"500ms"`, `"30s"`, `"5m"`, `"2h"`, `"1d"`) or raw millisecond integers. |
| `Weight` | A float in the range `0.0..=1.0`. |
| `PositiveCount` | A non-zero `u32` (`NonZeroU32`). |
| `Identifier` | A validated string that always renders as a bare KDL identifier. |
| `LenientIdentifier` | An unrestricted string that renders bare when legal and quoted when needed. |

All newtypes implement `KdlDecode`, `KdlRender`, `FromKdlValue`, and
`KdlSchema`. When the `serde` feature is enabled, they also support `Serialize`
and `Deserialize`, preserving invariants where the type has them.

The derive recognizes `Identifier` and `LenientIdentifier` as scalar field
types. Registry collections may also use either type for their keys:

```rust
use kdl_config::{Identifier, KdlNode};

#[derive(KdlNode)]
#[kdl(node = "node")]
struct Node {
    #[kdl(attr)]
    description: String,
}

#[derive(KdlNode)]
#[kdl(node = "config")]
struct Config {
    #[kdl(attr)]
    mode: Identifier,
    #[kdl(registry, container = "node")]
    nodes: std::collections::BTreeMap<Identifier, Node>,
}

let mut nodes = std::collections::BTreeMap::new();
nodes.insert(
    Identifier::new("n_23a6d70e")?,
    Node { description: "kept".into() },
);
let config = Config {
    mode: Identifier::new("fast-mode")?,
    nodes,
};
assert!(kdl_config::to_kdl(&config, "config")
    .contains("node n_23a6d70e description=\"kept\""));
# Ok::<(), kdl_config::newtypes::IdentifierError>(())
```

String registry keys continue to render as quoted strings. `Identifier` keys
accept quoted or bare input, validate that the text is legal bare KDL syntax,
and render canonically as `node identifier`. `LenientIdentifier` keeps any
string, rendering `node local` when the text is bare-legal and
`node "./external"` when it is not:

```rust
use kdl_config::{KdlNode, LenientIdentifier};

#[derive(KdlNode)]
#[kdl(node = "input")]
struct Input {
    #[kdl(attr, name = "type")]
    ty: LenientIdentifier,
    #[kdl(value)]
    source: LenientIdentifier,
}

let input = Input {
    ty: LenientIdentifier::new("string"),
    source: LenientIdentifier::new("./modules/networking"),
};
assert_eq!(
    kdl_config::to_kdl(&input, "input"),
    "input type=string {\n    source \"./modules/networking\"\n}"
);
```

For a surface where every legal plain string should prefer bare syntax, set
`bare_identifiers` once on the root type:

```rust
use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "config", bare_identifiers)]
struct Config {
    #[kdl(attr)]
    kind: String,
    #[kdl(child)]
    input: Input,
}
```

The policy is recursive during canonical rendering and round-trip updates.
`string` renders bare, while `list(string)`, `./modules/networking`, and text
containing spaces remain quoted. The policy applies to every plain `String`,
including one-word prose. Keep using `Identifier` or `LenientIdentifier` on
individual fields when identifier syntax is semantic and ordinary strings
must remain quoted.

For a selected field that should remain a plain string in the domain model,
use the field-level `identifier` tag:

```rust
use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "input")]
struct Input {
    #[kdl(attr, name = "type", identifier)]
    ty: String,
    #[kdl(attr)]
    description: String,
}

let input = Input {
    ty: "string".into(),
    description: "kept".into(),
};
assert_eq!(
    kdl_config::to_kdl(&input, "input"),
    "input description=\"kept\" type=string"
);
```

`#[kdl(identifier)]` accepts quoted or bare input and prefers bare output when
the value is legal; values such as `list(string)` remain quoted. It supports
`String`, `Option<String>`, `Vec<String>`, and `Option<Vec<String>>` in scalar
placements. Use the strict `Identifier` newtype when invalid bare syntax
should be rejected rather than quoted.

## Field Ordering

Use the struct-level `sort` attribute to control canonical rendering:

```rust
use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "config", sort = "declaration")]
struct Config {
    #[kdl(attr)]
    zebra: String,
    #[kdl(attr)]
    alpha: String,
}
```

Supported policies:

| Policy | Behavior |
| --- | --- |
| `canonical` | Compatibility default: properties are sorted; scalar value children precede structured children, with each group sorted by name. |
| `declaration` | Preserves Rust field declaration order within each KDL structural level. |
| `lexicographical` | Sorts properties and all child fields together by their rendered KDL names. |

Node headers always render positionals first, keyed attributes second, and
presence flags last. Positionals retain their explicit indexes. Map entries
retain their collection-specific contract: `HashMap` is deterministically
key-sorted, while ordered collections preserve their iteration order.
Round-trip updates continue to preserve authored source order; `sort` controls
canonical rendering through `KdlRender`, `KdlEncode`, `to_kdl`, and
`to_kdl_with_config`.

## Capturing Unmodeled KDL

Typed models can retain KDL added by newer producers without giving up typed
access to the fields they already understand:

```rust
use std::collections::BTreeMap;
use kdl_config::{KdlNode, Value};

#[derive(KdlNode)]
#[kdl(node = "lifecycle", sort = "declaration", deny_unknown)]
struct Lifecycle {
    /// Positional arguments not modeled individually.
    #[kdl(attr, positional = "rest", identifier)]
    extra_args: Vec<String>,

    #[kdl(attr)]
    prevent_destroy: bool,

    /// Keyed attributes not claimed by another field.
    #[kdl(rest_attrs)]
    extra: BTreeMap<String, Value>,

    /// Child nodes not claimed by another field.
    #[kdl(rest_children)]
    extra_blocks: Vec<kdl_config::KdlNode>,
}
```

`rest_attrs` requires `BTreeMap<String, Value>` on owned structs (or `&'a [(&'a str, ArenaValue<'a>)]` / `&'a mut [...]` on arena structs). Repeated attributes are
represented as `Value::Array` (`ArenaValue::Array`). `rest_children` requires `Vec<KdlNode>` on owned structs (or `&'a [ArenaNode<'a>]` / `&'a mut [...]` on arena structs) and
keeps child order. Each capture attribute may appear at most once on a named
struct.

When open positionals are strings, positional rest, `rest_attrs`, and
`rest_children` cover all three KDL input surfaces. Positional rest is an
ordinary modeled field: it claims all positional arguments and may apply
conversions such as `identifier`. The residual fields receive only keyed
attributes and child nodes left unclaimed by modeled fields.

Without positional rest, `deny_unknown` continues to reject unknown
positional arguments. Canonical rendering writes captured attributes after
modeled attributes in key order and captured children after modeled children
in source order. Round-trip updates leave unchanged residual entries in the
original AST, preserving their authored representation, comments, and subtree
formatting.

Generated schemas set `deny_unknown` to `false` when either residual field is
present. The schema model has one node-wide switch; runtime decoding remains
surface-specific and rejects anything the available residual fields do not
cover.

## Layered Configs

Load and merge multiple KDL layers (later layers override earlier ones) with `KdlLoader`.
Modifiers on node names control merge behavior: `+name` appends, `-name` removes, `!name` replaces, and `~name` explicitly merges by name. Without a modifier, a later same-name node overlays the earlier node recursively: later arguments and attributes replace earlier values, while child nodes merge by name.

```rust
use kdl_config::loader::KdlLoader;

let loader = KdlLoader::new()
    .add_layer("config/base.kdl")
    .add_layer("config/override.kdl");

// Merge into a single root node.
let merged = loader.load_merged().unwrap();

// Or parse directly into a typed config.
let config: Config = loader.load().unwrap();
```

## Round-trip Rendering

Use `RoundTripAst` to parse, modify, and re-serialize KDL while preserving the original formatting:

```rust
use kdl_config::round_trip::parse_str_roundtrip;

#[derive(kdl_config::KdlNode)]
#[kdl(node = "config")]
struct Config {
    #[kdl(attr)]
    name: String,
}

let src = r#"config name="demo""#;
let mut parsed = parse_str_roundtrip::<Config>(src).unwrap();

// If no changes are made, to_kdl() returns the original string unchanged.
assert_eq!(parsed.to_kdl().unwrap(), src);

// Mutate and re-render (or use `to_kdl_into(&mut buf)` to reuse a buffer):
parsed.value_mut().name = "updated".to_string();
let updated = parsed.to_kdl().unwrap();
```

For arena-backed structs, [`parse_str_roundtrip_in`] / `RoundTripIn` performs streaming in-place patching without cloning the source string or allocating a `KdlDocument`.

Fragment-aware round-trip updates are also supported via `to_kdl_fragment_aware()`, which pushes changes back into fragment definitions when safe.

## Contributing

See [CONTRIBUTING.md](https://github.com/bryanmatteson/kdl-config/blob/main/CONTRIBUTING.md)
for development checks,
[RELEASING.md](https://github.com/bryanmatteson/kdl-config/blob/main/RELEASING.md)
for the two-crate publish order, and
[SECURITY.md](https://github.com/bryanmatteson/kdl-config/blob/main/SECURITY.md)
for private vulnerability reporting.

## License

This project is licensed under the MIT License - see the [LICENSE](LICENSE) file for details.
