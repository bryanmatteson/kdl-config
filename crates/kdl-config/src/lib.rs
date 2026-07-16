#![allow(clippy::result_large_err)]
extern crate self as kdl_config;

pub mod config;
pub mod context;
pub mod convert;
pub mod error;
pub mod formatter;
pub mod fragments;
pub mod helpers;
pub mod layer;
pub mod loader;
pub mod merge;
pub mod newtypes;
pub mod node_ext;
pub mod node_path;
pub mod parse;
mod primitive_decode;
pub mod render;
pub mod resolve;
pub mod round_trip;
pub mod schema;
pub mod selector;
pub mod types;
pub mod validation;
pub use kdl;

pub use newtypes::{Duration, PositiveCount, Scalar, Weight};
pub use validation::{
    AsF64, KdlContains, KdlSubsetOf, KdlValidate, KdlValidateCount, run_count_validations,
    run_cross_field_validation, run_exists_in_validation, run_field_validations,
    run_func_validation, run_subset_of_validation,
};

pub use config::{
    BoolMode, ConflictPolicy, DefaultPlacement, EffectiveConfig, FieldOverrides, FlagStyle,
    ParseConfig, RootMode, StructOverrides, resolve_field, resolve_struct,
};
pub use context::{DecodeContext, Source, UpdateContext};
pub use convert::{
    ConvertContext, FromKdlValue, ValueConvertExt, convert_value, convert_value_checked,
    convert_value_checked_ctx, convert_value_ctx,
};
pub use error::{ErrorKind, KdlConfigError, NodeLocation, Placement};
pub use formatter::KdlFormatter;
pub use fragments::{FragmentExpansion, expand_fragments};
pub use kdl::{KdlDocument, KdlEntry, KdlNode, KdlValue};
pub use node_ext::{
    KdlNodeExt, arg_entry_index, attr_entry_indices, remove_attr_entries, remove_entry_indices,
    remove_positional_entry, update_entry_value, update_or_insert_attr,
    update_or_insert_positional,
};
pub use node_path::NodePath;
pub use parse::{parse_config, parse_config_with_config, parse_node, parse_node_with_config};
pub use render::{
    NodeRenderer, escape_string, insert_arg, insert_attr, is_valid_identifier, new_kdl_node,
    render_child_node, render_flatten, render_key, render_key_with_repr, render_node,
    render_node_name, render_node_name_with_repr, render_value, render_value_node,
    render_value_node_scalar, render_value_with_repr, replace_node_name, set_kdl_node_name,
    value_node, value_to_kdl, value_to_kdl_values, write_indent,
};
pub use resolve::{decode_at, decode_at_with_config, node_at};
pub use round_trip::{RoundTripAst, parse_str_roundtrip, parse_str_roundtrip_with_config};
pub use selector::{CollectMode, CollectionSpec, InjectOpt, SelectOpts, SelectSpec, SelectorAst};
pub use types::{MergeModifierPolicy, Modifier, Node, NodeLocation as NodeLocationLegacy, Value};

/// Trait for decoding a typed configuration from a KDL Node.
pub trait KdlDecode: Sized {
    /// Whether typed parse entry points should run fragment expansion before
    /// decoding this type.
    ///
    /// Derives set this to `false` for `#[kdl(fragments = false)]`. Manual
    /// implementations retain the default fragment-aware behavior.
    const EXPAND_FRAGMENTS: bool = true;

    fn decode(node: &KdlNode, ctx: &DecodeContext) -> Result<Self, KdlConfigError>;
}

/// Trait for updating an existing KDL Node in-place (AST-preserving).
pub trait KdlUpdate {
    fn update(&self, node: &mut KdlNode, ctx: &UpdateContext) -> Result<(), KdlConfigError>;
}

/// Trait for rendering a value into KDL.
pub trait KdlRender {
    fn render<W: std::fmt::Write>(&self, w: &mut W, name: &str, indent: usize) -> std::fmt::Result;
    fn render_node(&self, name: &str) -> Node {
        let rendered = crate::to_kdl(self, name);
        crate::parse_node(&rendered).expect("rendered node is invalid KDL")
    }
}

/// Trait for encoding a value into a new KDL Node (canonical rendering).
pub trait KdlEncode {
    fn encode(&self, name: &str) -> KdlNode;
}

impl<T: KdlDecode> KdlDecode for Box<T> {
    const EXPAND_FRAGMENTS: bool = T::EXPAND_FRAGMENTS;

    fn decode(node: &KdlNode, ctx: &DecodeContext) -> Result<Self, KdlConfigError> {
        T::decode(node, ctx).map(Box::new)
    }
}

/// Render a KDL value into a string.
pub fn to_kdl<T: KdlRender + ?Sized>(value: &T, name: &str) -> String {
    let mut rendered = String::new();
    value
        .render(&mut rendered, name, 0)
        .expect("render to string");
    rendered
}

/// Render a KDL value into a flat document, i.e. as the children of the
/// implicit wrapper node `name` rather than as a `name { ... }` block.
///
/// This is the render counterpart to [`RootMode::Document`]: it strips the
/// outer wrapper that [`to_kdl`] would emit so the produced text round-trips
/// through [`parse_str_with_config`] when `root_mode` is
/// [`RootMode::Document`]. If the value renders to a non-empty node the
/// returned string ends with a single trailing newline; an empty document
/// returns an empty string.
pub fn to_kdl_document<T: KdlRender + ?Sized>(value: &T, name: &str) -> String {
    let wrapped = to_kdl(value, name);
    strip_root_wrapper(&wrapped, name)
}

/// Strip the `name { ... }` wrapper around a rendered KDL document so that
/// the children become flat top-level nodes. Returns the body with one-level
/// dedent applied; never panics on unexpected shapes — if the wrapper is not
/// found the input is returned trimmed with a trailing newline.
fn strip_root_wrapper(wrapped: &str, name: &str) -> String {
    let trimmed = wrapped.trim();
    let prefix = format!("{name} {{");
    let body = trimmed
        .strip_prefix(&prefix)
        .and_then(|s| s.strip_suffix('}'))
        .unwrap_or(trimmed);

    let mut out = String::with_capacity(body.len());
    for line in body.lines() {
        let dedented = line.strip_prefix("    ").unwrap_or(line);
        if !dedented.is_empty() || !out.is_empty() {
            out.push_str(dedented);
            out.push('\n');
        }
    }

    let result = out.trim().to_string();
    if result.is_empty() {
        result
    } else {
        result + "\n"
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
    let mut effective_config = config.clone();
    effective_config.expand_fragments &= T::EXPAND_FRAGMENTS;
    parse_str_with_effective_config(contents, &effective_config)
}

fn parse_str_with_effective_config<T: KdlDecode>(
    contents: &str,
    config: &ParseConfig,
) -> Result<T, KdlConfigError> {
    // `RootMode::Document` always wraps the document body before parsing.
    // The wrapper name is internal-only and is stripped back out on render
    // by callers that want flat output.
    if let RootMode::Document { name } = &config.root_mode {
        let wrapped = format!("{name} {{\n{contents}\n}}\n");
        let mut strict = config.clone();
        strict.root_mode = RootMode::Strict;
        return parse_str_with_effective_config(&wrapped, &strict);
    }

    let mut doc: KdlDocument = contents
        .parse()
        .map_err(|e: kdl::KdlError| KdlConfigError::from_kdl_parse_error("KDL Document", e))?;
    let source = Source::new(contents.to_string());
    if config.expand_fragments {
        crate::fragments::expand_fragments(&mut doc, Some(&source))?;
    }
    let ctx = DecodeContext::new(config, Some(&source));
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
                let wrapped = format!("{name} {{\n{contents}\n}}\n");
                let mut strict = config.clone();
                strict.root_mode = RootMode::Strict;
                parse_str_with_effective_config(&wrapped, &strict)
            } else {
                Err(err)
            }
        }
    }
}

// Re-export derive macros so users only need to depend on `kdl-config`
pub use kdl_config_derive::{Kdl, KdlChoice, KdlMerge, KdlNode, KdlPartial, KdlSchema, KdlValue};
