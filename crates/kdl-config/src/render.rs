use std::fmt::Write;
use std::{cell::Cell, thread_local};

use crate::types::{FieldOrder, Modifier, Node, Value};
use kdl::{KdlEntry, KdlIdentifier, KdlNode, KdlValue};

thread_local! {
    static BARE_IDENTIFIER_DEPTH: Cell<usize> = const { Cell::new(0) };
}

struct BareIdentifierGuard;

impl Drop for BareIdentifierGuard {
    fn drop(&mut self) {
        BARE_IDENTIFIER_DEPTH.with(|depth| depth.set(depth.get() - 1));
    }
}

/// Run a render or update with recursive bare-identifier syntax enabled.
#[doc(hidden)]
pub fn with_bare_identifiers<T>(operation: impl FnOnce() -> T) -> T {
    BARE_IDENTIFIER_DEPTH.with(|depth| depth.set(depth.get() + 1));
    let _guard = BareIdentifierGuard;
    operation()
}

pub(crate) fn bare_identifiers_enabled() -> bool {
    BARE_IDENTIFIER_DEPTH.with(|depth| depth.get() > 0)
}

pub fn escape_string(s: &str) -> String {
    let mut result = String::with_capacity(s.len() + 2);
    result.push('"');

    for c in s.chars() {
        match c {
            '"' => result.push_str("\\\""),
            '\\' => result.push_str("\\\\"),
            '\n' => result.push_str("\\n"),
            '\r' => result.push_str("\\r"),
            '\t' => result.push_str("\\t"),
            c if c.is_control() => {
                write!(result, "\\u{{{:x}}}", c as u32).unwrap();
            }
            c => result.push(c),
        }
    }

    result.push('"');
    result
}

pub fn is_valid_identifier(s: &str) -> bool {
    if s.is_empty() {
        return false;
    }

    let mut chars = s.chars();

    match chars.next() {
        Some(c) if c.is_ascii_alphabetic() || c == '_' => {}
        _ => return false,
    }

    for c in chars {
        if !c.is_ascii_alphanumeric() && c != '_' && c != '-' {
            return false;
        }
    }

    true
}

pub fn render_key(key: &str) -> String {
    if is_valid_identifier(key) {
        key.to_string()
    } else {
        escape_string(key)
    }
}

/// Render a node name using the default sigil fragment language.
pub fn render_node_name(name: &str) -> String {
    render_key(name)
}

/// Render a node name using the selected fragment language.
pub fn render_node_name_with_config(name: &str, config: &crate::ParseConfig) -> String {
    if legacy_fragment_keywords_active(config) && crate::fragments::is_fragment_directive_name(name)
    {
        escape_string(name)
    } else {
        render_key(name)
    }
}

pub fn render_node_name_with_repr(name: &str, repr: Option<&str>) -> String {
    if let Some(repr) = repr {
        repr.to_string()
    } else {
        render_node_name(name)
    }
}

pub fn render_node_name_with_repr_and_config(
    name: &str,
    repr: Option<&str>,
    config: &crate::ParseConfig,
) -> String {
    if let Some(repr) = repr {
        repr.to_string()
    } else {
        render_node_name_with_config(name, config)
    }
}

/// Construct an AST node whose reserved fragment-directive name is explicitly literal.
pub fn new_kdl_node(name: impl Into<String>) -> KdlNode {
    KdlNode::new(KdlIdentifier::from(name.into()))
}

pub fn new_kdl_node_with_config(name: impl Into<String>, config: &crate::ParseConfig) -> KdlNode {
    let name = name.into();
    let mut ident = KdlIdentifier::from(name.clone());
    if legacy_fragment_keywords_active(config)
        && crate::fragments::is_fragment_directive_name(&name)
    {
        ident.set_repr(escape_string(&name));
    }
    KdlNode::new(ident)
}

/// Set an AST node name while preserving the literal/directive distinction.
pub fn set_kdl_node_name(node: &mut KdlNode, name: impl Into<String>) {
    node.set_name(KdlIdentifier::from(name.into()));
}

pub fn set_kdl_node_name_with_config(
    node: &mut KdlNode,
    name: impl Into<String>,
    config: &crate::ParseConfig,
) {
    let name = name.into();
    let mut ident = KdlIdentifier::from(name.clone());
    if legacy_fragment_keywords_active(config)
        && crate::fragments::is_fragment_directive_name(&name)
    {
        ident.set_repr(escape_string(&name));
    }
    node.set_name(ident);
}

pub fn render_key_with_repr(key: &str, repr: Option<&str>) -> String {
    if let Some(repr) = repr {
        repr.to_string()
    } else {
        render_key(key)
    }
}

fn render_value_atom(value: &Value) -> String {
    match value {
        Value::Null => "#null".to_string(),
        Value::Bool(true) => "#true".to_string(),
        Value::Bool(false) => "#false".to_string(),
        Value::Int(n) => n.to_string(),
        Value::Float(f) => render_float(*f),
        Value::String(s) => render_string_atom(s),
        Value::Identifier(s) => s.as_str().to_string(),
        Value::LenientIdentifier(s) => {
            if s.is_bare() {
                s.as_str().to_string()
            } else {
                render_string_atom(s.as_str())
            }
        }
        Value::Path(p) => escape_string(&p.to_string_lossy()),
        Value::Array(arr) => arr
            .iter()
            .map(render_value_atom)
            .collect::<Vec<_>>()
            .join(" "),
    }
}

fn render_float(f: f64) -> String {
    let rendered = if ((f as f32) as f64) == f {
        (f as f32).to_string()
    } else {
        f.to_string()
    };

    if f.is_finite()
        && !rendered.contains('.')
        && !rendered.contains('e')
        && !rendered.contains('E')
    {
        format!("{rendered}.0")
    } else {
        rendered
    }
}

fn render_string_atom(value: &str) -> String {
    if bare_identifiers_enabled() && is_valid_identifier(value) {
        value.to_string()
    } else {
        escape_string(value)
    }
}

pub fn render_value(value: &Value) -> String {
    render_value_atom(value)
}

fn render_value_tokens(value: &Value) -> Vec<String> {
    match value {
        Value::Array(values) => values.iter().flat_map(render_value_tokens).collect(),
        _ => vec![render_value_atom(value)],
    }
}

fn value_to_kdl_atom(value: &Value) -> KdlValue {
    match value {
        Value::Null => KdlValue::Null,
        Value::Bool(b) => KdlValue::Bool(*b),
        Value::Int(n) => KdlValue::Integer(*n),
        Value::Float(f) => KdlValue::Float(*f),
        Value::String(s) => KdlValue::String(s.clone()),
        Value::Identifier(s) => KdlValue::String(s.as_str().to_string()),
        Value::LenientIdentifier(s) => KdlValue::String(s.as_str().to_string()),
        Value::Path(p) => KdlValue::String(p.to_string_lossy().to_string()),
        Value::Array(_) => KdlValue::String(render_value_atom(value)),
    }
}

pub fn value_to_kdl(value: &Value) -> KdlValue {
    match value {
        Value::Array(values) if values.len() == 1 => value_to_kdl_atom(&values[0]),
        Value::Array(_) => value_to_kdl_atom(value),
        _ => value_to_kdl_atom(value),
    }
}

pub fn value_to_kdl_values(value: &Value) -> Vec<KdlValue> {
    match value {
        Value::Array(values) => values.iter().flat_map(value_to_kdl_values).collect(),
        _ => vec![value_to_kdl_atom(value)],
    }
}

/// Convert a value to a KDL entry while retaining representation-specific
/// intent such as the preferred bare syntax of identifier newtypes.
pub fn value_to_kdl_entry(value: &Value) -> KdlEntry {
    let mut entry = KdlEntry::new(value_to_kdl(value));
    apply_value_repr(&mut entry, value);
    entry
}

pub(crate) fn apply_value_repr(entry: &mut KdlEntry, value: &Value) {
    let preferred = match value {
        Value::String(value) if bare_identifiers_enabled() && is_valid_identifier(value) => {
            Some(value.clone())
        }
        Value::String(value) => Some(escape_string(value)),
        Value::Path(value) => Some(escape_string(&value.to_string_lossy())),
        Value::Identifier(identifier) => Some(identifier.as_str().to_string()),
        Value::LenientIdentifier(identifier) if identifier.is_bare() => {
            Some(identifier.as_str().to_string())
        }
        Value::LenientIdentifier(identifier) => Some(escape_string(identifier.as_str())),
        _ => None,
    };

    if let Some(preferred) = preferred {
        if let Some(format) = entry.format_mut() {
            format.value_repr = preferred;
        } else {
            entry.set_format(kdl::KdlEntryFormat {
                value_repr: preferred,
                leading: " ".to_string(),
                ..Default::default()
            });
        }
    }
}

pub fn render_value_with_repr(value: &Value, repr: Option<&str>) -> String {
    if let Some(repr) = repr {
        repr.to_string()
    } else {
        render_value(value)
    }
}

fn render_modifier(modifier: Modifier) -> &'static str {
    match modifier {
        Modifier::Inherit => "",
        Modifier::Append => "+",
        Modifier::Remove => "-",
        Modifier::Replace => "!",
        Modifier::Flatten => "~",
    }
}

#[derive(Debug, Default)]
pub struct NodeRenderer {
    name: String,
    modifier: Modifier,
    field_order: FieldOrder,
    name_repr: Option<String>,
    positional: Vec<(usize, String)>,
    flags: Vec<String>,
    keyed_tokens: Vec<(String, String)>,
    extra_keyed_tokens: Vec<(String, String)>,
    children: Vec<String>,
}

impl NodeRenderer {
    pub fn new(name: impl Into<String>, modifier: Modifier) -> Self {
        Self {
            name: name.into(),
            modifier,
            name_repr: None,
            ..Default::default()
        }
    }

    pub fn with_name_repr(&mut self, repr: Option<String>) -> &mut Self {
        self.name_repr = repr;
        self
    }

    pub fn with_field_order(&mut self, field_order: FieldOrder) -> &mut Self {
        self.field_order = field_order;
        self
    }

    pub fn positional(&mut self, index: usize, value: &Value) -> &mut Self {
        for (offset, rendered) in render_value_tokens(value).into_iter().enumerate() {
            self.positional.push((index + offset, rendered));
        }
        self
    }

    pub fn positional_raw(&mut self, index: usize, rendered: String) -> &mut Self {
        self.positional.push((index, rendered));
        self
    }

    pub fn next_positional_index(&self) -> usize {
        self.positional
            .iter()
            .map(|(idx, _)| *idx)
            .max()
            .map(|idx| idx + 1)
            .unwrap_or(0)
    }

    pub fn flag(&mut self, token: impl Into<String>) -> &mut Self {
        self.flags.push(render_key(&token.into()));
        self
    }

    pub fn keyed(&mut self, key: impl Into<String>, value: &Value) -> &mut Self {
        let key = key.into();
        let rendered_key = render_key(&key);
        for rendered_value in render_value_tokens(value) {
            self.keyed_tokens
                .push((key.clone(), format!("{rendered_key}={rendered_value}")));
        }
        self
    }

    pub fn keyed_raw(
        &mut self,
        key: impl Into<String>,
        rendered_value: impl Into<String>,
    ) -> &mut Self {
        let key = key.into();
        let rendered_key = render_key(&key);
        self.keyed_tokens
            .push((key, format!("{rendered_key}={}", rendered_value.into())));
        self
    }

    pub fn keyed_raw_with_repr(
        &mut self,
        key: impl Into<String>,
        key_repr: Option<&str>,
        rendered_value: impl Into<String>,
    ) -> &mut Self {
        let key = key.into();
        let rendered_key = render_key_with_repr(&key, key_repr);
        self.keyed_tokens
            .push((key, format!("{rendered_key}={}", rendered_value.into())));
        self
    }

    /// Add a residual keyed attribute after all modeled attributes.
    #[doc(hidden)]
    pub fn extra_keyed(&mut self, key: impl Into<String>, value: &Value) -> &mut Self {
        let key = key.into();
        let rendered_key = render_key(&key);
        for rendered_value in render_value_tokens(value) {
            self.extra_keyed_tokens
                .push((key.clone(), format!("{rendered_key}={rendered_value}")));
        }
        self
    }

    pub fn child(&mut self, rendered: impl Into<String>) -> &mut Self {
        self.children.push(rendered.into());
        self
    }

    pub fn render(&self) -> String {
        let mut result = String::new();

        let modifier = if self.modifier != Modifier::Inherit
            && (self.name_repr.is_some() || !is_valid_identifier(&self.name))
        {
            ""
        } else {
            render_modifier(self.modifier)
        };
        let name_repr = self.name_repr.as_deref();
        let name = format!(
            "{}{}",
            modifier,
            render_node_name_with_repr(&self.name, name_repr)
        );
        result.push_str(&name);

        let mut positional = self.positional.clone();
        positional.sort_by_key(|(idx, _)| *idx);
        for (_, value) in positional {
            result.push(' ');
            result.push_str(&value);
        }

        let mut keyed_tokens = self.keyed_tokens.clone();
        if self.field_order != FieldOrder::Declaration {
            keyed_tokens.sort_by(|(a, _), (b, _)| a.cmp(b));
        }
        for (_, token) in &keyed_tokens {
            result.push(' ');
            result.push_str(token);
        }

        let mut extra_keyed_tokens = self.extra_keyed_tokens.clone();
        extra_keyed_tokens.sort_by(|(a, _), (b, _)| a.cmp(b));
        for (_, token) in &extra_keyed_tokens {
            result.push(' ');
            result.push_str(token);
        }

        let mut flags = self.flags.clone();
        if self.field_order == FieldOrder::Lexicographical {
            flags.sort();
        }
        for token in &flags {
            result.push(' ');
            result.push_str(token);
        }

        if !self.children.is_empty() {
            result.push_str(" {\n");
            for child in &self.children {
                for line in child.lines() {
                    result.push_str("    ");
                    result.push_str(line);
                    result.push('\n');
                }
            }
            result.push('}');
        }

        result
    }
}

impl crate::KdlRender for Node {
    fn render<W: std::fmt::Write>(&self, w: &mut W, name: &str, indent: usize) -> std::fmt::Result {
        write_indent(w, indent)?;

        let use_self_name = name == self.name;
        let (name_for_modifier, repr_for_modifier) = if use_self_name {
            (self.name.as_str(), self.name_repr.as_deref())
        } else {
            (name, None)
        };
        let render_name = if use_self_name {
            render_node_name_with_repr(&self.name, self.name_repr.as_deref())
        } else {
            render_node_name(name)
        };
        let modifier = if self.modifier != Modifier::Inherit
            && (repr_for_modifier.is_some() || !is_valid_identifier(name_for_modifier))
        {
            ""
        } else {
            render_modifier(self.modifier)
        };
        write!(w, "{}{}", modifier, render_name)?;

        for arg in self.args() {
            for rendered in render_value_tokens(arg) {
                write!(w, " {}", rendered)?;
            }
        }

        for (key, values) in self.ordered_attrs() {
            let rendered_key = render_key_with_repr(key, self.attr_repr(key));
            for value in values {
                for rendered in render_value_tokens(value) {
                    write!(w, " {}={}", rendered_key, rendered)?;
                }
            }
        }

        if !self.children().is_empty() {
            writeln!(w, " {{")?;
            for child in self.children() {
                child.render(w, &child.name, indent + 1)?;
                writeln!(w)?;
            }
            write_indent(w, indent)?;
            write!(w, "}}")?;
        }

        Ok(())
    }

    fn render_node(&self, name: &str) -> Node {
        if name == self.name {
            self.clone()
        } else {
            let mut node = self.clone();
            node.name = name.to_string();
            node.name_repr = None;
            node
        }
    }
}

pub fn render_value_node(name: &str, values: &[Value]) -> String {
    let mut result = render_node_name(name);
    for value in values {
        result.push(' ');
        result.push_str(&render_value(value));
    }
    result
}

pub fn render_value_node_scalar(name: &str, value: &Value) -> String {
    render_value_node(name, std::slice::from_ref(value))
}

pub fn value_node(name: &str, values: &[Value]) -> Node {
    let mut node = Node::named(name);
    for value in values {
        node.add_arg(value.clone());
    }
    node
}

pub fn render_node(node: &Node) -> String {
    render_node_with_config(node, &crate::ParseConfig::default())
}

pub fn render_node_with_config(node: &Node, config: &crate::ParseConfig) -> String {
    if node.bare_identifiers() && !bare_identifiers_enabled() {
        return with_bare_identifiers(|| render_node_with_config(node, config));
    }

    let mut renderer = NodeRenderer::new(node.name.clone(), node.modifier);
    renderer.with_field_order(node.field_order());
    let legacy_reserved = legacy_fragment_keywords_active(config)
        && crate::fragments::is_fragment_directive_name(&node.name);
    let name_repr = if legacy_reserved {
        node.name_repr()
            .filter(|repr| {
                let repr = repr.trim();
                repr.starts_with('"') || repr.starts_with('#') || repr.starts_with('r')
            })
            .map(str::to_string)
            .or_else(|| Some(escape_string(&node.name)))
    } else {
        node.name_repr().map(str::to_string)
    };
    renderer.with_name_repr(name_repr);

    let mut pos = 0usize;
    for (idx, value) in node.args().iter().enumerate() {
        let repr = node.arg_repr(idx);
        if let Some(repr) = repr {
            renderer.positional_raw(pos, repr.to_string());
            pos += 1;
        } else {
            for rendered in render_value_tokens(value) {
                renderer.positional_raw(pos, rendered);
                pos += 1;
            }
        }
    }

    for (key, values) in node.ordered_attrs() {
        let key_repr = node.attr_repr(key);
        for value in values {
            for rendered in render_value_tokens(value) {
                renderer.keyed_raw_with_repr(key, key_repr, rendered);
            }
        }
    }

    for child in node.children() {
        renderer.child(render_node_with_config(child, config));
    }

    renderer.render()
}

fn legacy_fragment_keywords_active(config: &crate::ParseConfig) -> bool {
    config.expand_fragments && config.fragment_syntax == crate::FragmentSyntax::LegacyKeywords
}

pub fn render_flatten<T: crate::KdlRender>(value: &T, name: &str) -> Node {
    value.render_node(name)
}

pub fn render_child_node<T: crate::KdlRender>(value: &T, name: &str) -> Node {
    let rendered = crate::to_kdl(value, name);
    crate::parse_node(&rendered).expect("rendered node is invalid KDL")
}

pub fn insert_arg(rendered: &str, arg: &str) -> String {
    if let Some(pos) = rendered.find(' ') {
        let mut s = String::with_capacity(rendered.len() + arg.len() + 1);
        s.push_str(&rendered[..pos]);
        s.push(' ');
        s.push_str(arg);
        s.push_str(&rendered[pos..]);
        s
    } else if let Some(pos) = rendered.find('{') {
        let mut s = String::with_capacity(rendered.len() + arg.len() + 1);
        s.push_str(&rendered[..pos]);
        s.push(' ');
        s.push_str(arg);
        s.push_str(&rendered[pos..]);
        s
    } else {
        format!("{} {}", rendered, arg)
    }
}

pub fn insert_attr(rendered: &str, key: &str, value: &str) -> String {
    let attr = format!("{}={}", render_key(key), value);
    if let Some(pos) = rendered.find(' ') {
        let mut s = String::with_capacity(rendered.len() + attr.len() + 1);
        s.push_str(&rendered[..pos]);
        s.push(' ');
        s.push_str(&attr);
        s.push_str(&rendered[pos..]);
        s
    } else if let Some(pos) = rendered.find('{') {
        let mut s = String::with_capacity(rendered.len() + attr.len() + 1);
        s.push_str(&rendered[..pos]);
        s.push(' ');
        s.push_str(&attr);
        s.push_str(&rendered[pos..]);
        s
    } else {
        format!("{} {}", rendered, attr)
    }
}

pub fn replace_node_name(rendered: &str, name: &str) -> String {
    let replacement = render_node_name(name);
    if let Some(pos) = rendered.find(' ') {
        format!("{}{}", replacement, &rendered[pos..])
    } else if let Some(pos) = rendered.find('{') {
        format!("{}{}", replacement, &rendered[pos..])
    } else {
        replacement
    }
}
pub fn write_indent<W: std::fmt::Write>(w: &mut W, indent: usize) -> std::fmt::Result {
    for _ in 0..indent {
        w.write_str("    ")?;
    }
    Ok(())
}
