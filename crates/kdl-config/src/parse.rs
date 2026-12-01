use crate::ParseConfig;
use crate::context::LineIndex;
use crate::error::KdlConfigError;
use crate::node_ext::KdlNodeExt;
use crate::render::is_valid_identifier;
use crate::types::{Node, Value};
use kdl::{KdlNode, KdlValue};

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
    let mut document = crate::parse_kdl_document(contents, "KDL Document")?;

    let mut root = Node::new();
    let index = LineIndex::new(contents);

    if !config.expand_fragments
        || config.fragment_syntax != crate::FragmentSyntax::Sigil
        || crate::source_may_have_sigil_fragments(contents)
    {
        crate::preprocess_document(&mut document, config, Some(&index), origin)?;
    }

    let mut sibling_counts = crate::helpers::SiblingIndexTracker::new();
    for node in document.nodes() {
        let same_name_index = sibling_counts.next_index(node.base_name());
        let child = parse_kdl_node(node, &index, None, same_name_index)?;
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
    let mut document = crate::parse_kdl_document(contents, "KDL Node")?;

    let index = LineIndex::new(contents);
    if !config.expand_fragments
        || config.fragment_syntax != crate::FragmentSyntax::Sigil
        || crate::source_may_have_sigil_fragments(contents)
    {
        crate::preprocess_document(&mut document, config, Some(&index), None)?;
    }
    let nodes = document.nodes();
    match nodes.len() {
        0 => Err(KdlConfigError::custom(
            "KDL Node",
            "expected a single node, found none",
        )),
        1 => parse_kdl_node(&nodes[0], &index, None, 0),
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
                Value::String(s) if is_valid_identifier(s) => Some(s.to_string()),
                _ => None,
            };
            result.add_arg_with_repr(value, repr);
        }
    }

    if let Some(children) = node.children() {
        let mut sibling_counts = crate::helpers::SiblingIndexTracker::new();
        for child in children.nodes() {
            let same_name_index = sibling_counts.next_index(child.base_name());
            let child_node = parse_kdl_node(child, index, result.path(), same_name_index)?;
            result.add_child(child_node);
        }
    }

    Ok(result)
}

pub fn node_from_kdl_node(node: &KdlNode) -> Node {
    let name = node.base_name().to_string();
    let modifier = node.modifier();
    let repr = node.name().repr();
    let mut result = Node::named(name)
        .with_modifier(modifier)
        .with_field_order(crate::types::FieldOrder::Declaration);
    if let Some(repr) = repr
        && is_quoted_or_raw_repr(repr)
    {
        result = result.with_name_repr(repr.to_string());
    }

    let mut saw_keyed = false;
    for entry in node.entries() {
        let value = Value::from(entry.value());
        let value_repr = entry
            .format()
            .map(|fmt| fmt.value_repr.as_str())
            .filter(|repr| !repr.is_empty())
            .map(str::to_string);
        if let Some(name) = entry.name() {
            saw_keyed = true;
            let key = name.value().to_string();
            if let Some(repr) = name.repr()
                && is_quoted_or_raw_repr(repr)
            {
                result.set_attr_repr(key.clone(), repr.to_string());
            }
            result.set_attr_with_repr(key, value, value_repr);
        } else if saw_keyed
            && matches!(&value, Value::String(_))
            && value_repr.as_deref().is_some_and(is_valid_identifier)
        {
            let Value::String(flag) = value else {
                unreachable!()
            };
            result.add_flag(flag);
        } else {
            let repr = value_repr.or_else(|| match &value {
                Value::String(s) if is_valid_identifier(s) => Some(s.to_string()),
                _ => None,
            });
            result.add_arg_with_repr(value, repr);
        }
    }

    if let Some(children) = node.children() {
        for child in children.nodes() {
            result.add_child(node_from_kdl_node(child));
        }
    }

    result
}

fn is_quoted_or_raw_repr(repr: &str) -> bool {
    repr.starts_with('"')
        || repr.starts_with('#')
        || repr.starts_with("r#")
        || repr.starts_with("r\"")
}

fn kdl_value_to_value(val: &KdlValue) -> Result<Value, KdlConfigError> {
    match val {
        KdlValue::String(s) => Ok(Value::String(crate::KdlStr::from(s.as_str()))),
        KdlValue::Integer(i) => Ok(Value::Int(*i)),
        KdlValue::Float(f) => Ok(Value::Float(*f)),
        KdlValue::Bool(b) => Ok(Value::Bool(*b)),
        KdlValue::Null => Ok(Value::Null),
    }
}
