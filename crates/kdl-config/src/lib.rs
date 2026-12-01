//! Strongly typed KDL configuration with derive-based decoding, canonical
//! rendering, validation, fragments, layered loading, round-trip updates, and
//! zero-copy arena decoding.
//!
//! # Owned Quick Start
//!
//! Most consumers derive [`derive@KdlNode`] (or [`derive@Kdl`]) and call [`parse_str`]:
//!
//! ```
//! use kdl_config::{KdlNode, parse_str, to_kdl};
//!
//! #[derive(Debug, KdlNode)]
//! #[kdl(node = "server")]
//! struct Server {
//!     #[kdl(attr)]
//!     host: String,
//!     #[kdl(attr)]
//!     port: u16,
//! }
//!
//! let server: Server = parse_str(r#"server host="localhost" port=8080"#)?;
//! assert_eq!(server.port, 8080);
//! assert_eq!(to_kdl(&server, "server"), r#"server host="localhost" port=8080"#);
//! # Ok::<(), kdl_config::KdlConfigError>(())
//! ```
//!
//! # Arena-Backed Zero-Copy Decoding
//!
//! Add a lifetime `'a` to borrow unescaped strings directly from the source `&'a str`
//! and allocate child slices inside a single [`KdlArena`] slab (1 heap allocation for
//! the entire decoded tree, or 0 when reusing the arena via [`KdlArena::reset`]):
//!
//! ```
//! use kdl_config::{ArenaIdent, KdlArena, KdlNode, parse_str_in, parse_str_roundtrip_in};
//!
//! #[derive(Debug, KdlNode)]
//! #[kdl(node = "server")]
//! struct ServerRef<'a> {
//!     #[kdl(positional = 0)]
//!     name: ArenaIdent<'a>,
//!     #[kdl(attr)]
//!     host: &'a str,
//!     #[kdl(children, name = "route")]
//!     routes: &'a mut [RouteRef<'a>],
//! }
//!
//! #[derive(Debug, KdlNode)]
//! #[kdl(node = "route")]
//! struct RouteRef<'a> {
//!     #[kdl(positional = 0)]
//!     path: &'a str,
//! }
//!
//! let src = r#"server api host="localhost" { route "/health" }"#;
//! let arena = KdlArena::for_source(src);
//! let server: ServerRef<'_> = parse_str_in(&arena, src)?;
//! assert_eq!(server.name, "api");
//! assert_eq!(server.routes[0].path, "/health");
//!
//! // Format-preserving in-place edit without allocating a KdlDocument:
//! let mut rt = parse_str_roundtrip_in::<ServerRef<'_>>(&arena, src)?;
//! rt.value_mut().routes[0].path = "/ready";
//! assert_eq!(rt.to_kdl()?, r#"server api host="localhost" { route "/ready" }"#);
//! # Ok::<(), kdl_config::KdlConfigError>(())
//! ```
#![allow(clippy::result_large_err)]
extern crate self as kdl_config;

pub mod arena;
pub mod config;
pub mod context;
pub mod convert;
pub mod error;
#[doc(hidden)]
pub mod fast_dom;
pub mod formatter;
pub mod fragments;
pub mod helpers;
mod kdl_parser;
pub mod layer;
pub mod loader;
pub mod merge;
pub mod newtypes;
pub mod node_ext;
pub mod node_path;
pub mod parse;
mod primitive_decode;
pub mod render;
mod residual;
pub mod resolve;
pub mod round_trip;
pub mod schema;
pub mod selector;
mod sigil_fragments;
pub mod types;
pub mod validation;
pub use kdl;

pub use arena::{ArenaIdent, ArenaLenientIdent, ArenaNode, ArenaValue, KdlArena, ToArenaValue};
#[doc(hidden)]
pub use arena::ArenaCollector;
pub use newtypes::{Duration, Identifier, KdlStr, LenientIdentifier, PositiveCount, Scalar, Weight};
pub use validation::{
    AsF64, KdlContains, KdlSubsetOf, KdlValidate, KdlValidateCount, run_count_validations,
    run_cross_field_validation, run_exists_in_validation, run_field_validations,
    run_func_validation, run_subset_of_validation, run_typed_cross_field_validation,
};

pub use config::{
    BoolMode, ConflictPolicy, DefaultPlacement, EffectiveConfig, FieldOverrides, FlagStyle,
    FragmentSyntax, ParseConfig, RootMode, StructOverrides, resolve_field, resolve_struct,
};
pub use context::{DecodeContext, Source, UpdateContext};
pub use convert::{
    ConvertContext, FromKdlValue, FromKdlValueIn, ValueConvertExt, convert_value,
    convert_value_checked, convert_value_checked_ctx, convert_value_ctx,
};
#[doc(hidden)]
pub use convert::{convert_fast_value_checked, convert_fast_value_in_checked};
pub use error::{ErrorKind, KdlConfigError, NodeLocation, Placement};
pub use formatter::KdlFormatter;
pub use fragments::FragmentExpansion;
pub use kdl::{KdlDocument, KdlEntry, KdlNode, KdlValue};
pub use node_ext::{
    KdlNodeExt, arg_entry_index, attr_entry_indices, remove_attr_entries, remove_entry_indices,
    remove_positional_entry, update_bool_flag_entry, update_entry_from_value, update_entry_value,
    update_or_insert_attr, update_or_insert_attr_value, update_or_insert_positional,
    update_or_insert_positional_value,
};
#[doc(hidden)]
pub use node_ext::{
    snapshot_rest_attrs_known, snapshot_rest_children_known, update_or_insert_attr_str,
    update_or_insert_positional_str,
};
pub use node_path::NodePath;
pub use parse::{
    node_from_kdl_node, parse_config, parse_config_with_config, parse_node, parse_node_with_config,
};
pub use render::{
    NodeRenderer, escape_string, insert_arg, insert_attr, is_valid_identifier, new_kdl_node,
    new_kdl_node_with_config, render_child_node, render_document_children,
    render_document_children_with_config, render_flatten, render_key, render_key_with_repr,
    render_node, render_node_name, render_node_name_with_config, render_node_name_with_repr,
    render_node_name_with_repr_and_config, render_node_with_config, render_value,
    render_value_node, render_value_node_scalar, render_value_with_repr, replace_node_name,
    set_kdl_node_name, set_kdl_node_name_with_config, value_node, value_to_kdl, value_to_kdl_entry,
    value_to_kdl_values, with_bare_identifiers,
};
#[doc(hidden)]
pub use render::{
    uses_legacy_fragment_keywords, write_captured_node_indented,
    write_document_children_with_config, write_indent, write_kdl_flag, write_kdl_keyed_atom,
    write_kdl_keyed_lenient_str, write_kdl_keyed_raw, write_kdl_keyed_string,
    write_kdl_keyed_value, write_kdl_lenient_str, write_kdl_positional_value, write_kdl_string,
    write_kdl_value_atom, write_kdl_value_child_header, write_node_header,
};
pub use residual::{
    capture_rest_attrs, capture_rest_children, render_captured_node, update_captured_node,
    update_rest_attrs, update_rest_children,
};
pub use resolve::{decode_at, decode_at_with_config, node_at};
pub use round_trip::{
    RoundTripAst, RoundTripIn, parse_file_roundtrip, parse_file_roundtrip_with_config,
    parse_str_roundtrip, parse_str_roundtrip_in, parse_str_roundtrip_in_with_config,
    parse_str_roundtrip_with_config,
};
pub use selector::{CollectMode, CollectionSpec, InjectOpt, SelectOpts, SelectSpec, SelectorAst};
pub use types::{
    FieldOrder, MergeModifierPolicy, Modifier, Node, NodeLocation as NodeLocationLegacy, Value,
};

/// Trait for decoding a typed configuration from a KDL Node.
pub trait KdlDecode: Sized {
    /// Whether typed parse entry points should run fragment expansion before
    /// decoding this type.
    ///
    /// Derives set this to `false` for `#[kdl(fragments = false)]`. Manual
    /// implementations retain the default fragment-aware behavior.
    const EXPAND_FRAGMENTS: bool = true;

    /// Return whether this type can decode a node with `name`.
    ///
    /// Derived node and choice types provide an exact answer. Manual
    /// implementations accept any name unless they override this method.
    fn accepts_node_name(_name: &str) -> bool {
        true
    }

    fn decode(node: &KdlNode, ctx: &DecodeContext) -> Result<Self, KdlConfigError>;

    /// Fast-path decoder operating directly on the zero-copy arena [`fast_dom::FastNodeRef`].
    ///
    /// Derived types override this to bypass `KdlDocument`/`KdlNode` construction and per-node
    /// `NodePath` allocations. Manual implementations inherit a lossless fallback to [`Self::decode`].
    #[doc(hidden)]
    #[allow(clippy::result_large_err)]
    fn decode_fast(
        node: fast_dom::FastNodeRef<'_, '_>,
        ctx: &fast_dom::FastDecodeContext<'_>,
    ) -> Result<Self, KdlConfigError> {
        ctx.decode_via_kdl_node(node)
    }

    /// Zero-path-allocation `&KdlNode` decoder using stack-linked [`fast_dom::KdlLazyContext`].
    #[doc(hidden)]
    #[allow(clippy::result_large_err)]
    fn decode_kdl_lazy(
        node: &KdlNode,
        ctx: &fast_dom::KdlLazyContext<'_>,
    ) -> Result<Self, KdlConfigError> {
        ctx.decode_via_materialized(node)
    }

    /// True when this type implements single-pass streaming decode via [`Self::decode_stream_body`].
    #[doc(hidden)]
    const SUPPORTS_STREAM_DECODE: bool = false;

    /// Single-pass streaming decoder reading directly from [`fast_dom::StreamCursor`] without
    /// allocating an intermediate document AST.
    #[doc(hidden)]
    #[allow(clippy::result_large_err)]
    fn decode_stream_body<'src>(
        cursor: &mut fast_dom::StreamCursor<'src>,
        header: &fast_dom::StreamNodeHeader<'src>,
        ctx: &fast_dom::FastDecodeContext<'_>,
    ) -> Result<Self, KdlConfigError> {
        let kdl_node = cursor.materialize_kdl_node(header)?;
        ctx.decode_via_kdl_node_owned(&kdl_node)
    }
}

/// Arena-backed single-pass streaming decoder that borrows unescaped strings directly from the
/// input `&'a str` and allocates child slices, escaped strings, and residual attributes inside
/// [`KdlArena`].
pub trait KdlDecodeIn<'a>: Sized {
    const EXPAND_FRAGMENTS: bool = true;

    fn accepts_node_name(_name: &str) -> bool {
        true
    }

    #[doc(hidden)]
    #[allow(clippy::result_large_err)]
    fn decode_stream_in(
        cursor: &mut fast_dom::StreamCursor<'a>,
        header: &fast_dom::StreamNodeHeader<'a>,
        ctx: &fast_dom::FastDecodeContext<'_>,
        arena: &'a KdlArena,
    ) -> Result<Self, KdlConfigError>;
}

/// Trait for updating an existing KDL Node in-place (AST-preserving).
pub trait KdlUpdate {
    fn update(&self, node: &mut KdlNode, ctx: &UpdateContext) -> Result<(), KdlConfigError>;

    /// True when this type supports zero-copy streaming round-trip patching via
    /// [`Self::patch_stream`].
    #[doc(hidden)]
    const SUPPORTS_STREAM_PATCH: bool = false;

    /// Stream format-preserving updates directly from `cursor` into `out` without
    /// materializing a [`KdlDocument`]. Returns `Ok(false)` to request transparent
    /// fallback to [`Self::update`].
    #[doc(hidden)]
    #[allow(clippy::result_large_err)]
    fn patch_stream<'src>(
        &self,
        _cursor: &mut fast_dom::PatchCursor<'src>,
        _header: &fast_dom::PatchNodeHeader<'src>,
        _ctx: &UpdateContext,
        _out: &mut String,
    ) -> Result<bool, KdlConfigError> {
        Ok(false)
    }
}

/// Trait for rendering a value into KDL.
pub trait KdlRender {
    fn render<W: std::fmt::Write>(&self, w: &mut W, name: &str, indent: usize) -> std::fmt::Result;
    fn render_node(&self, name: &str) -> Node {
        let rendered = crate::to_kdl(self, name);
        crate::parse_node(&rendered).expect("rendered node is invalid KDL")
    }

    /// Render this value into an arena-backed [`ArenaNode`] inside `arena`.
    ///
    /// Derived types override this to build the entire node tree directly in `arena`
    /// with zero per-node heap allocations. Manual implementations inherit a lossless
    /// fallback via [`Self::render_node`].
    fn render_node_in<'a>(&self, arena: &'a KdlArena, name: &'a str) -> ArenaNode<'a> {
        let owned = self.render_node(name);
        ArenaNode::from_owned_in(&owned, arena)
    }

    #[doc(hidden)]
    #[inline]
    fn render_size_hint(&self) -> usize {
        128
    }

    #[doc(hidden)]
    fn render_document_body<W: std::fmt::Write>(
        &self,
        w: &mut W,
        name: &str,
        config: &ParseConfig,
    ) -> std::fmt::Result {
        let root = self.render_node(name);
        if root.name == name
            && root.args().is_empty()
            && root.attrs().is_empty()
            && root.extra_attrs().is_empty()
            && root.flags().is_empty()
        {
            crate::render::write_document_children_with_config(w, &root, config)
        } else {
            let rendered = render_node_with_config(&root, config);
            let trimmed = rendered.trim();
            if !trimmed.is_empty() {
                w.write_str(trimmed)?;
                w.write_str("\n")?;
            }
            Ok(())
        }
    }
}

/// Trait for encoding a value into a new KDL Node (canonical rendering).
pub trait KdlEncode {
    fn encode(&self, name: &str) -> KdlNode;
}

impl<T: KdlRender + ?Sized> KdlEncode for T {
    fn encode(&self, name: &str) -> KdlNode {
        let rendered = to_kdl(self, name);
        let document =
            parse_kdl_document(&rendered, "KdlEncode").expect("KdlRender produced invalid KDL");
        document
            .nodes()
            .first()
            .cloned()
            .expect("KdlRender produced an empty document")
    }
}

impl<T: KdlDecode> KdlDecode for Box<T> {
    const EXPAND_FRAGMENTS: bool = T::EXPAND_FRAGMENTS;

    fn accepts_node_name(name: &str) -> bool {
        T::accepts_node_name(name)
    }

    fn decode(node: &KdlNode, ctx: &DecodeContext) -> Result<Self, KdlConfigError> {
        T::decode(node, ctx).map(Box::new)
    }

    fn decode_fast(
        node: fast_dom::FastNodeRef<'_, '_>,
        ctx: &fast_dom::FastDecodeContext<'_>,
    ) -> Result<Self, KdlConfigError> {
        T::decode_fast(node, ctx).map(Box::new)
    }

    fn decode_kdl_lazy(
        node: &KdlNode,
        ctx: &fast_dom::KdlLazyContext<'_>,
    ) -> Result<Self, KdlConfigError> {
        T::decode_kdl_lazy(node, ctx).map(Box::new)
    }

    const SUPPORTS_STREAM_DECODE: bool = T::SUPPORTS_STREAM_DECODE;

    fn decode_stream_body<'src>(
        cursor: &mut fast_dom::StreamCursor<'src>,
        header: &fast_dom::StreamNodeHeader<'src>,
        ctx: &fast_dom::FastDecodeContext<'_>,
    ) -> Result<Self, KdlConfigError> {
        T::decode_stream_body(cursor, header, ctx).map(Box::new)
    }
}

/// Render a KDL value into a newly allocated string.
pub fn to_kdl<T: KdlRender + ?Sized>(value: &T, name: &str) -> String {
    let mut rendered = String::with_capacity(value.render_size_hint());
    value
        .render(&mut rendered, name, 0)
        .expect("render to string");
    rendered
}

/// Render a KDL value into an existing `String` buffer (`out` is cleared first).
///
/// Reusing `out` across renders avoids heap allocations once `out` has sufficient capacity.
pub fn to_kdl_into<T: KdlRender + ?Sized>(value: &T, name: &str, out: &mut String) {
    out.clear();
    value.render(out, name, 0).expect("render to string");
}

/// Render a KDL value using the selected fragment language.
pub fn to_kdl_with_config<T: KdlRender>(value: &T, name: &str, config: &ParseConfig) -> String {
    let node = value.render_node(name);
    render_node_with_config(&node, config)
}

/// Render a KDL value into a flat document, i.e. as the children of the
/// implicit wrapper node `name` rather than as a `name { ... }` block.
///
/// This is the render counterpart to [`RootMode::Document`]: it emits the
/// children of the rendered root directly so the produced text round-trips
/// through [`parse_str_with_config`] when `root_mode` is
/// [`RootMode::Document`]. If the value renders to a non-empty node the
/// returned string ends with a single trailing newline; an empty document
/// returns an empty string.
pub fn to_kdl_document<T: KdlRender + ?Sized>(value: &T, name: &str) -> String {
    to_kdl_document_with_config(value, name, &ParseConfig::default())
}

/// Render a flat KDL document into an existing `String` buffer (`out` is cleared first).
pub fn to_kdl_document_into<T: KdlRender + ?Sized>(value: &T, name: &str, out: &mut String) {
    to_kdl_document_into_with_config(value, name, &ParseConfig::default(), out);
}

/// Render a flat KDL document using the selected fragment language.
pub fn to_kdl_document_with_config<T: KdlRender + ?Sized>(
    value: &T,
    name: &str,
    config: &ParseConfig,
) -> String {
    let mut out = String::with_capacity(value.render_size_hint());
    to_kdl_document_into_with_config(value, name, config, &mut out);
    out
}

/// Render a flat KDL document into `out` (`out` is cleared first) using the selected fragment
/// language.
pub fn to_kdl_document_into_with_config<T: KdlRender + ?Sized>(
    value: &T,
    name: &str,
    config: &ParseConfig,
    out: &mut String,
) {
    out.clear();
    value
        .render_document_body(out, name, config)
        .expect("render document to string");
}

/// Parse a KDL string into an arena-backed typed configuration using default config.
///
/// Unescaped strings are borrowed zero-copy from `contents`; child slices, escaped strings,
/// and residual attributes are bump-allocated inside `arena` (single-digit total allocations,
/// or zero allocations when reusing an arena via [`KdlArena::reset`]).
pub fn parse_str_in<'a, T: KdlDecodeIn<'a>>(
    arena: &'a KdlArena,
    contents: &'a str,
) -> Result<T, KdlConfigError> {
    parse_str_in_with_config(arena, contents, &ParseConfig::default())
}

/// Parse a KDL string into an arena-backed typed configuration using the provided config.
pub fn parse_str_in_with_config<'a, T: KdlDecodeIn<'a>>(
    arena: &'a KdlArena,
    contents: &'a str,
    config: &ParseConfig,
) -> Result<T, KdlConfigError> {
    if T::EXPAND_FRAGMENTS || !config.expand_fragments {
        return parse_str_in_with_effective_config(arena, contents, config);
    }
    let mut effective_config = config.clone();
    effective_config.expand_fragments = false;
    parse_str_in_with_effective_config(arena, contents, &effective_config)
}

fn parse_str_in_with_effective_config<'a, T: KdlDecodeIn<'a>>(
    arena: &'a KdlArena,
    contents: &'a str,
    config: &ParseConfig,
) -> Result<T, KdlConfigError> {
    if !config.expand_fragments || config.fragment_syntax == FragmentSyntax::Sigil {
        if !config.expand_fragments || !source_may_have_sigil_fragments(contents) {
            return decode_stream_root_in::<T>(arena, contents, config, None, None);
        }
        if let Some(sigils) = kdl_parser::StreamSigilTable::try_scan(contents)? {
            return decode_stream_root_in::<T>(arena, contents, config, None, Some(sigils));
        }
    }
    // Complex fragments (@import, modifiers, legacy fragment/use keywords): expand once,
    // place the expanded KDL text in `arena`, and decode via the arena stream decoder.
    let mut kdl_doc = parse_kdl_document(contents, "KDL Document")?;
    let source = Source::new(contents.to_string());
    preprocess_document(&mut kdl_doc, config, Some(&source), None)?;
    let expanded_str = arena.alloc_str(&kdl_doc.to_string());
    let mut no_frag = config.clone();
    no_frag.expand_fragments = false;
    decode_stream_root_in::<T>(arena, expanded_str, &no_frag, None, None)
}

pub(crate) fn decode_stream_root_in<'a, T: KdlDecodeIn<'a>>(
    arena: &'a KdlArena,
    contents: &'a str,
    config: &ParseConfig,
    source_path: Option<&std::path::Path>,
    sigils: Option<kdl_parser::StreamSigilTable<'a>>,
) -> Result<T, KdlConfigError> {
    let ctx = fast_dom::FastDecodeContext::new(config, contents, source_path);
    let mut cursor = match sigils {
        Some(table) => fast_dom::StreamCursor::with_sigils(contents, table),
        None => fast_dom::StreamCursor::new(contents),
    };
    if let RootMode::Document { name } = &config.root_mode {
        let header = fast_dom::StreamNodeHeader::document_root(arena.alloc_str(name));
        let frame = fast_dom::FastPathFrame {
            parent: None,
            name: header.name_str(),
            index: 0,
        };
        return T::decode_stream_in(&mut cursor, &header, &ctx.with_frame(&frame), arena);
    }

    let decoded = match cursor.next_node_header(false)? {
        None => Err(KdlConfigError::custom(
            "KDL Document",
            "expected a single top-level node, found none",
        )),
        Some(header) => {
            let frame = fast_dom::FastPathFrame {
                parent: None,
                name: header.name_str(),
                index: 0,
            };
            match T::decode_stream_in(&mut cursor, &header, &ctx.with_frame(&frame), arena) {
                Ok(value) => {
                    if let Some(extra) = cursor.next_node_header(false)? {
                        cursor.skip_node_body(&extra)?;
                        let mut count = 2usize;
                        while let Some(more) = cursor.next_node_header(false)? {
                            cursor.skip_node_body(&more)?;
                            count += 1;
                        }
                        Err(KdlConfigError::custom(
                            "KDL Document",
                            format!("expected a single top-level node, found {count}"),
                        ))
                    } else {
                        Ok(value)
                    }
                }
                Err(err) => {
                    cursor.reset();
                    if let Ok(Some(first)) = cursor.next_node_header(false)
                        && cursor.skip_node_body(&first).is_ok()
                        && let Ok(Some(second)) = cursor.next_node_header(false)
                    {
                        let _ = cursor.skip_node_body(&second);
                        let mut count = 2usize;
                        while let Ok(Some(more)) = cursor.next_node_header(false) {
                            let _ = cursor.skip_node_body(&more);
                            count += 1;
                        }
                        Err(KdlConfigError::custom(
                            "KDL Document",
                            format!("expected a single top-level node, found {count}"),
                        ))
                    } else {
                        Err(err)
                    }
                }
            }
        }
    };

    match decoded {
        Ok(value) => Ok(value),
        Err(err) => {
            let should_wrap = matches!(
                &err.kind,
                ErrorKind::Custom(message)
                    if message.starts_with("expected a single top-level node")
            ) || matches!(&err.kind, ErrorKind::NodeNameMismatch { .. });

            if should_wrap && let RootMode::WrapExpectedNode { name } = &config.root_mode {
                cursor.reset();
                let header = fast_dom::StreamNodeHeader::document_root(arena.alloc_str(name));
                let frame = fast_dom::FastPathFrame {
                    parent: None,
                    name: header.name_str(),
                    index: 0,
                };
                T::decode_stream_in(&mut cursor, &header, &ctx.with_frame(&frame), arena)
            } else {
                Err(err)
            }
        }
    }
}

/// Parse a KDL string into a typed configuration using default config.
pub fn parse_str<T: KdlDecode>(contents: &str) -> Result<T, KdlConfigError> {
    parse_str_with_config(contents, &ParseConfig::default())
}

/// Parse a KDL string into a typed configuration using the provided config.
pub fn parse_str_with_config<T: KdlDecode>(
    contents: &str,
    config: &ParseConfig,
) -> Result<T, KdlConfigError> {
    if T::EXPAND_FRAGMENTS || !config.expand_fragments {
        return parse_str_with_effective_config(contents, config);
    }
    let mut effective_config = config.clone();
    effective_config.expand_fragments = false;
    parse_str_with_effective_config(contents, &effective_config)
}

pub(crate) fn parse_kdl_document(
    contents: &str,
    struct_name: &str,
) -> Result<KdlDocument, KdlConfigError> {
    kdl_parser::parse_document(contents, struct_name)
}

#[inline]
pub(crate) fn source_may_have_sigil_fragments(contents: &str) -> bool {
    let bytes = contents.as_bytes();
    let mut offset = 0usize;
    let chunks = bytes.chunks_exact(16);
    let rem = chunks.remainder();
    for chunk in chunks {
        let mut hit = false;
        for &b in chunk {
            hit |= (b == b'@') | (b == b'&') | (b == b'*');
        }
        if hit {
            for (j, &b) in chunk.iter().enumerate() {
                let i = offset + j;
                match b {
                    b'@' | b'&' => return true,
                    b'*' => {
                        let prev = if i > 0 { bytes[i - 1] } else { 0 };
                        let next = bytes.get(i + 1).copied().unwrap_or(0);
                        if prev != b'/' && next != b'/' {
                            return true;
                        }
                    }
                    _ => {}
                }
            }
        }
        offset += 16;
    }
    for (j, &b) in rem.iter().enumerate() {
        let i = offset + j;
        match b {
            b'@' | b'&' => return true,
            b'*' => {
                let prev = if i > 0 { bytes[i - 1] } else { 0 };
                let next = bytes.get(i + 1).copied().unwrap_or(0);
                if prev != b'/' && next != b'/' {
                    return true;
                }
            }
            _ => {}
        }
    }
    false
}

fn parse_str_with_effective_config<T: KdlDecode>(
    contents: &str,
    config: &ParseConfig,
) -> Result<T, KdlConfigError> {
    if !config.expand_fragments || config.fragment_syntax == FragmentSyntax::Sigil {
        if T::SUPPORTS_STREAM_DECODE {
            if !config.expand_fragments || !source_may_have_sigil_fragments(contents) {
                return decode_stream_root::<T>(contents, config, None, None);
            }
            if let Some(sigils) = kdl_parser::StreamSigilTable::try_scan(contents)? {
                return decode_stream_root::<T>(contents, config, None, Some(sigils));
            }
        }
        let mut doc = kdl_parser::parse_fast_document(contents, "KDL Document")?;
        if !config.expand_fragments || !doc.has_sigils || doc.try_expand_local_sigils() {
            return decode_fast_document::<T>(doc, config, None);
        }
        // Complex sigil case (@import, modifiers, nested defs, or fragment diagnostics):
        let mut kdl_doc = parse_kdl_document(contents, "KDL Document")?;
        let source = Source::new(contents.to_string());
        preprocess_document(&mut kdl_doc, config, Some(&source), None)?;
        return decode_preprocessed_document::<T>(kdl_doc, config, &source);
    }

    let mut doc = parse_kdl_document(contents, "KDL Document")?;
    let source = Source::new(contents.to_string());
    preprocess_document(&mut doc, config, Some(&source), None)?;
    decode_preprocessed_document::<T>(doc, config, &source)
}

pub(crate) fn decode_stream_root<T: KdlDecode>(
    contents: &str,
    config: &ParseConfig,
    source_path: Option<&std::path::Path>,
    sigils: Option<kdl_parser::StreamSigilTable<'_>>,
) -> Result<T, KdlConfigError> {
    let ctx = fast_dom::FastDecodeContext::new(config, contents, source_path);
    let mut cursor = match sigils {
        Some(table) => fast_dom::StreamCursor::with_sigils(contents, table),
        None => fast_dom::StreamCursor::new(contents),
    };
    if let RootMode::Document { name } = &config.root_mode {
        let header = fast_dom::StreamNodeHeader::document_root(name);
        let frame = fast_dom::FastPathFrame {
            parent: None,
            name: header.name_str(),
            index: 0,
        };
        return T::decode_stream_body(&mut cursor, &header, &ctx.with_frame(&frame));
    }

    let decoded = match cursor.next_node_header(false)? {
        None => Err(KdlConfigError::custom(
            "KDL Document",
            "expected a single top-level node, found none",
        )),
        Some(header) => {
            let frame = fast_dom::FastPathFrame {
                parent: None,
                name: header.name_str(),
                index: 0,
            };
            match T::decode_stream_body(&mut cursor, &header, &ctx.with_frame(&frame)) {
                Ok(value) => {
                    if let Some(extra) = cursor.next_node_header(false)? {
                        cursor.skip_node_body(&extra)?;
                        let mut count = 2usize;
                        while let Some(more) = cursor.next_node_header(false)? {
                            cursor.skip_node_body(&more)?;
                            count += 1;
                        }
                        Err(KdlConfigError::custom(
                            "KDL Document",
                            format!("expected a single top-level node, found {count}"),
                        ))
                    } else {
                        Ok(value)
                    }
                }
                Err(err) => {
                    cursor.reset();
                    if let Ok(Some(first)) = cursor.next_node_header(false)
                        && cursor.skip_node_body(&first).is_ok()
                        && let Ok(Some(second)) = cursor.next_node_header(false)
                    {
                        let _ = cursor.skip_node_body(&second);
                        let mut count = 2usize;
                        while let Ok(Some(more)) = cursor.next_node_header(false) {
                            let _ = cursor.skip_node_body(&more);
                            count += 1;
                        }
                        Err(KdlConfigError::custom(
                            "KDL Document",
                            format!("expected a single top-level node, found {count}"),
                        ))
                    } else {
                        Err(err)
                    }
                }
            }
        }
    };

    match decoded {
        Ok(value) => Ok(value),
        Err(err) => {
            let should_wrap = matches!(
                &err.kind,
                ErrorKind::Custom(message)
                    if message.starts_with("expected a single top-level node")
            ) || matches!(&err.kind, ErrorKind::NodeNameMismatch { .. });

            if should_wrap && let RootMode::WrapExpectedNode { name } = &config.root_mode {
                cursor.reset();
                let header = fast_dom::StreamNodeHeader::document_root(name);
                let frame = fast_dom::FastPathFrame {
                    parent: None,
                    name: header.name_str(),
                    index: 0,
                };
                T::decode_stream_body(&mut cursor, &header, &ctx.with_frame(&frame))
            } else {
                Err(err)
            }
        }
    }
}

fn decode_fast_document<T: KdlDecode>(
    mut doc: fast_dom::FastDoc<'_>,
    config: &ParseConfig,
    source_path: Option<&std::path::Path>,
) -> Result<T, KdlConfigError> {
    if let RootMode::Document { name } = &config.root_mode {
        doc.wrap_root(name);
    }
    let ctx = fast_dom::FastDecodeContext::new(config, doc.source, source_path);
    let decoded = match doc.root_len() {
        0 => Err(KdlConfigError::custom(
            "KDL Document",
            "expected a single top-level node, found none",
        )),
        1 => {
            let root_idx = doc.root_indices()[0];
            let root = doc.node(root_idx);
            let frame = fast_dom::FastPathFrame {
                parent: None,
                name: root.name_str(),
                index: 0,
            };
            T::decode_fast(root, &ctx.with_frame(&frame))
        }
        count => Err(KdlConfigError::custom(
            "KDL Document",
            format!("expected a single top-level node, found {count}"),
        )),
    };

    match decoded {
        Ok(value) => Ok(value),
        Err(err) => {
            let should_wrap = matches!(
                &err.kind,
                ErrorKind::Custom(message)
                    if message.starts_with("expected a single top-level node")
            ) || matches!(&err.kind, ErrorKind::NodeNameMismatch { .. });

            if should_wrap && let RootMode::WrapExpectedNode { name } = &config.root_mode {
                doc.wrap_root(name);
                let mut strict = config.clone();
                strict.root_mode = RootMode::Strict;
                decode_fast_document::<T>(doc, &strict, source_path)
            } else {
                Err(err)
            }
        }
    }
}

fn decode_preprocessed_document<T: KdlDecode>(
    mut doc: KdlDocument,
    config: &ParseConfig,
    source: &Source,
) -> Result<T, KdlConfigError> {
    if let RootMode::Document { name } = &config.root_mode {
        doc = wrap_document(doc, name);
    }
    let ctx = DecodeContext::new(config, Some(source));
    let nodes = doc.nodes();
    let decoded = match nodes.len() {
        0 => Err(KdlConfigError::custom(
            "KDL Document",
            "expected a single top-level node, found none",
        )),
        1 => T::decode(&nodes[0], &ctx.with_root_node(&nodes[0], 0)),
        count => Err(KdlConfigError::custom(
            "KDL Document",
            format!("expected a single top-level node, found {count}"),
        )),
    };

    match decoded {
        Ok(value) => Ok(value),
        Err(err) => {
            let should_wrap = matches!(
                &err.kind,
                ErrorKind::Custom(message)
                    if message.starts_with("expected a single top-level node")
            ) || matches!(&err.kind, ErrorKind::NodeNameMismatch { .. });

            if should_wrap && let RootMode::WrapExpectedNode { name } = &config.root_mode {
                let wrapped = wrap_document(doc, name);
                let mut strict = config.clone();
                strict.root_mode = RootMode::Strict;
                decode_preprocessed_document::<T>(wrapped, &strict, source)
            } else {
                Err(err)
            }
        }
    }
}

fn wrap_document(doc: KdlDocument, name: &str) -> KdlDocument {
    let mut wrapper = KdlNode::new(name);
    wrapper.set_children(doc);
    let mut wrapped = KdlDocument::new();
    wrapped.nodes_mut().push(wrapper);
    wrapped
}

pub(crate) fn preprocess_document(
    doc: &mut KdlDocument,
    config: &ParseConfig,
    location: Option<&dyn crate::fragments::LocationProvider>,
    origin: Option<&std::path::Path>,
) -> Result<FragmentExpansion, KdlConfigError> {
    if !config.expand_fragments {
        return Ok(FragmentExpansion::default());
    }
    match config.fragment_syntax {
        FragmentSyntax::Sigil => {
            crate::sigil_fragments::expand_sigil_fragments(doc, location, origin)
        }
        FragmentSyntax::LegacyKeywords => crate::fragments::expand_fragments(doc, location),
    }
}

/// Expand fragments in a parsed KDL document using the default sigil syntax.
///
/// Because this direct-AST entry point has no source path, an `@import`
/// directive produces an import-needs-source error.
pub fn expand_fragments(
    doc: &mut KdlDocument,
    location: Option<&dyn crate::fragments::LocationProvider>,
) -> Result<FragmentExpansion, KdlConfigError> {
    expand_fragments_with_config(doc, location, &ParseConfig::default())
}

/// Expand fragments in a parsed KDL document using `config`.
pub fn expand_fragments_with_config(
    doc: &mut KdlDocument,
    location: Option<&dyn crate::fragments::LocationProvider>,
    config: &ParseConfig,
) -> Result<FragmentExpansion, KdlConfigError> {
    preprocess_document(doc, config, location, None)
}

/// Parse a typed KDL file into an arena-backed configuration using [`ParseConfig::default`].
///
/// The file contents are stored in `arena` so decoded `&'a str` fields borrow directly from
/// `arena` without the caller needing to manage a separate source `String`.
pub fn parse_file_in<'a, T: KdlDecodeIn<'a>>(
    arena: &'a KdlArena,
    path: impl AsRef<std::path::Path>,
) -> Result<T, KdlConfigError> {
    parse_file_in_with_config(arena, path, &ParseConfig::default())
}

/// Parse a typed KDL file into an arena-backed configuration, resolving `@import` relative to
/// that file.
pub fn parse_file_in_with_config<'a, T: KdlDecodeIn<'a>>(
    arena: &'a KdlArena,
    path: impl AsRef<std::path::Path>,
    config: &ParseConfig,
) -> Result<T, KdlConfigError> {
    let path = path.as_ref();
    let contents = std::fs::read_to_string(path).map_err(|err| {
        KdlConfigError::custom(
            "KDL file",
            format!("failed to read {}: {err}", path.display()),
        )
    })?;
    let mut effective_config = config.clone();
    effective_config.expand_fragments &= T::EXPAND_FRAGMENTS;

    let src = arena.alloc_str(&contents);
    if !effective_config.expand_fragments
        || effective_config.fragment_syntax == FragmentSyntax::Sigil
    {
        if !effective_config.expand_fragments || !source_may_have_sigil_fragments(src) {
            return decode_stream_root_in::<T>(arena, src, &effective_config, Some(path), None)
                .map_err(|err| err.with_source_path(path));
        }
        if let Some(sigils) = kdl_parser::StreamSigilTable::try_scan(src)
            .map_err(|err| err.with_source_path(path))?
        {
            return decode_stream_root_in::<T>(
                arena,
                src,
                &effective_config,
                Some(path),
                Some(sigils),
            )
            .map_err(|err| err.with_source_path(path));
        }
    }

    let mut kdl_doc = parse_kdl_document(&contents, "KDL Document")
        .map_err(|err| err.with_source_path(path))?;
    let source = Source::with_path(contents, path);
    preprocess_document(&mut kdl_doc, &effective_config, Some(&source), Some(path))?;
    let expanded_str = arena.alloc_str(&kdl_doc.to_string());
    effective_config.expand_fragments = false;
    decode_stream_root_in::<T>(arena, expanded_str, &effective_config, Some(path), None)
        .map_err(|err| err.with_source_path(path))
}

/// Parse a typed KDL file using [`ParseConfig::default`].
pub fn parse_file<T: KdlDecode>(path: impl AsRef<std::path::Path>) -> Result<T, KdlConfigError> {
    parse_file_with_config(path, &ParseConfig::default())
}

/// Parse a typed KDL file, resolving `@import` relative to that file.
pub fn parse_file_with_config<T: KdlDecode>(
    path: impl AsRef<std::path::Path>,
    config: &ParseConfig,
) -> Result<T, KdlConfigError> {
    let path = path.as_ref();
    let contents = std::fs::read_to_string(path).map_err(|err| {
        KdlConfigError::custom(
            "KDL file",
            format!("failed to read {}: {err}", path.display()),
        )
    })?;
    let mut effective_config = config.clone();
    effective_config.expand_fragments &= T::EXPAND_FRAGMENTS;
    if !effective_config.expand_fragments
        || effective_config.fragment_syntax == FragmentSyntax::Sigil
    {
        if T::SUPPORTS_STREAM_DECODE {
            if !effective_config.expand_fragments || !source_may_have_sigil_fragments(&contents) {
                return decode_stream_root::<T>(&contents, &effective_config, Some(path), None)
                    .map_err(|err| err.with_source_path(path));
            }
            if let Some(sigils) = kdl_parser::StreamSigilTable::try_scan(&contents)
                .map_err(|err| err.with_source_path(path))?
            {
                return decode_stream_root::<T>(
                    &contents,
                    &effective_config,
                    Some(path),
                    Some(sigils),
                )
                .map_err(|err| err.with_source_path(path));
            }
        }
        let mut doc = kdl_parser::parse_fast_document(&contents, "KDL Document")
            .map_err(|err| err.with_source_path(path))?;
        if !effective_config.expand_fragments
            || !doc.has_sigils
            || doc.try_expand_local_sigils()
        {
            return decode_fast_document::<T>(doc, &effective_config, Some(path));
        }
        let mut kdl_doc = parse_kdl_document(&contents, "KDL Document")
            .map_err(|err| err.with_source_path(path))?;
        let source = Source::with_path(contents, path);
        preprocess_document(&mut kdl_doc, &effective_config, Some(&source), Some(path))?;
        return decode_preprocessed_document::<T>(kdl_doc, &effective_config, &source);
    }

    let mut doc = parse_kdl_document(&contents, "KDL Document")
        .map_err(|err| err.with_source_path(path))?;
    let source = Source::with_path(contents, path);
    preprocess_document(&mut doc, &effective_config, Some(&source), Some(path))?;
    decode_preprocessed_document::<T>(doc, &effective_config, &source)
}

// Re-export derive macros so users only need to depend on `kdl-config`
pub use kdl_config_derive::{Kdl, KdlChoice, KdlMerge, KdlNode, KdlPartial, KdlSchema, KdlValue};
