use crate::ParseConfig;
use crate::context::LineIndex;
use crate::error::KdlConfigError;
use crate::node_ext::KdlNodeExt;
use crate::render::is_valid_identifier;
use crate::types::{Node, Value};
use kdl::{KdlDocument, KdlNode, KdlValue};

pub fn parse_config(contents: &str) -> Result<Node, KdlConfigError> {
    parse_config_with_config(contents, &ParseConfig::default())
}

/// Parse a KDL document into the untyped [`Node`] tree using `config`.
///
/// Set [`ParseConfig::expand_fragments`] to `false` to bypass preprocessing.
/// Sigil mode already preserves `fragment`, `with`, and `from` as ordinary nodes.
pub fn parse_config_with_config(
    contents: &str,
    config: &ParseConfig,
) -> Result<Node, KdlConfigError> {
    parse_config_with_config_and_origin(contents, config, None)
}

pub(crate) fn parse_config_with_config_and_origin(
    contents: &str,
    config: &ParseConfig,
    origin: Option<&std::path::Path>,
) -> Result<Node, KdlConfigError> {
    let mut document: KdlDocument = contents
        .parse()
        .map_err(|e: kdl::KdlError| KdlConfigError::from_kdl_parse_error("KDL Document", e))?;

    let mut root = Node::new();
    let index = LineIndex::new(contents);

    crate::preprocess_document(&mut document, config, Some(&index), origin)?;

    let mut sibling_counts = std::collections::HashMap::<String, usize>::new();
    for node in document.nodes() {
        let name = node.base_name().to_string();
        let same_name_index = sibling_counts.entry(name).or_default();
        let child = parse_kdl_node(node, &index, None, *same_name_index)?;
        *same_name_index += 1;
        root.add_child(child);
    }

    Ok(root)
}

pub fn parse_node(contents: &str) -> Result<Node, KdlConfigError> {
    parse_node_with_config(contents, &ParseConfig::default())
}

/// Parse exactly one KDL node into the untyped [`Node`] form using `config`.
///
/// Set [`ParseConfig::expand_fragments`] to `false` to bypass preprocessing.
pub fn parse_node_with_config(
    contents: &str,
    config: &ParseConfig,
) -> Result<Node, KdlConfigError> {
    let mut document: KdlDocument = contents
        .parse()
        .map_err(|e: kdl::KdlError| KdlConfigError::from_kdl_parse_error("KDL Node", e))?;

    crate::preprocess_document(&mut document, config, Some(&LineIndex::new(contents)), None)?;
    let nodes = document.nodes();
    match nodes.len() {
        0 => Err(KdlConfigError::custom(
            "KDL Node",
            "expected a single node, found none",
        )),
        1 => {
            let index = LineIndex::new(contents);
            parse_kdl_node(&nodes[0], &index, None, 0)
        }
        count => Err(KdlConfigError::custom(
            "KDL Node",
            format!("expected a single node, found {count}"),
        )),
    }
}

pub(crate) fn parse_kdl_node(
    node: &KdlNode,
    index: &LineIndex,
    parent_path: Option<&str>,
    child_index: usize,
) -> Result<Node, KdlConfigError> {
    let name = node.base_name().to_string();
    let modifier = node.modifier();
    let repr = node.name().repr();
    let path = match parent_path {
        Some(parent) => format!("{parent}/{name}[{child_index}]"),
        None => format!("/{name}[{child_index}]"),
    };
    let location = node.span().offset();
    let mut result = Node::named(name)
        .with_modifier(modifier)
        .with_location(index.location(location))
        .with_path(path);
    if let Some(repr) = repr
        && (repr.starts_with('"') || repr.starts_with('#') || repr.starts_with('r'))
    {
        result = result.with_name_repr(repr.to_string());
    }

    for entry in node.entries() {
        if let Some(name) = entry.name() {
            let key = name.value().to_string();
            if let Some(repr) = name.repr()
                && (repr.starts_with('"') || repr.starts_with('#') || repr.starts_with('r'))
            {
                result.set_attr_repr(key.clone(), repr.to_string());
            }
            let value = kdl_value_to_value(entry.value())?;
            result.set_attr(key, value);
        } else {
            let value = kdl_value_to_value(entry.value())?;
            let repr = match &value {
                Value::String(s) if is_valid_identifier(s) => Some(s.clone()),
                _ => None,
            };
            result.add_arg_with_repr(value, repr);
        }
    }

    if let Some(children) = node.children() {
        let mut sibling_counts = std::collections::HashMap::<String, usize>::new();
        for child in children.nodes() {
            let child_name = child.base_name().to_string();
            let same_name_index = sibling_counts.entry(child_name).or_default();
            let child_node = parse_kdl_node(child, index, result.path(), *same_name_index)?;
            *same_name_index += 1;
            result.add_child(child_node);
        }
    }

    Ok(result)
}

fn kdl_value_to_value(val: &KdlValue) -> Result<Value, KdlConfigError> {
    match val {
        KdlValue::String(s) => Ok(Value::String(s.to_string())),
        KdlValue::Integer(i) => Ok(Value::Int(*i)),
        KdlValue::Float(f) => Ok(Value::Float(*f)),
        KdlValue::Bool(b) => Ok(Value::Bool(*b)),
        KdlValue::Null => Ok(Value::Null),
    }
}
