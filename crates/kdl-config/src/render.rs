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

struct StackBuf {
    buf: [u8; 48],
    len: usize,
}

impl StackBuf {
    #[inline]
    fn new() -> Self {
        Self {
            buf: [0u8; 48],
            len: 0,
        }
    }

    #[inline]
    fn as_str(&self) -> &str {
        // SAFETY: only valid UTF-8 written via fmt::Write.
        std::str::from_utf8(&self.buf[..self.len]).expect("ASCII float")
    }
}

impl Write for StackBuf {
    fn write_str(&mut self, s: &str) -> std::fmt::Result {
        let bytes = s.as_bytes();
        if self.len + bytes.len() > self.buf.len() {
            return Err(std::fmt::Error);
        }
        self.buf[self.len..self.len + bytes.len()].copy_from_slice(bytes);
        self.len += bytes.len();
        Ok(())
    }
}

pub(crate) fn write_float<W: Write>(w: &mut W, f: f64) -> std::fmt::Result {
    let mut stack = StackBuf::new();
    let res = if ((f as f32) as f64) == f {
        write!(stack, "{}", f as f32)
    } else {
        write!(stack, "{f}")
    };
    if res.is_ok() {
        let rendered = stack.as_str();
        w.write_str(rendered)?;
        if f.is_finite()
            && !rendered.contains('.')
            && !rendered.contains('e')
            && !rendered.contains('E')
        {
            w.write_str(".0")?;
        }
        return Ok(());
    }
    let rendered = render_float(f);
    w.write_str(&rendered)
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
        Value::String(s) => KdlValue::String(s.to_string()),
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
            Some(value.to_string())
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
        let mut result = String::with_capacity(64);

        let modifier = if self.modifier != Modifier::Inherit
            && (self.name_repr.is_some() || !is_valid_identifier(&self.name))
        {
            ""
        } else {
            render_modifier(self.modifier)
        };
        result.push_str(modifier);
        write_node_name_with_repr(&mut result, &self.name, self.name_repr.as_deref())
            .expect("write to String");

        if !self.positional.is_empty() {
            if self.positional.len() == 1
                || self.positional.windows(2).all(|w| w[0].0 <= w[1].0)
            {
                for (_, value) in &self.positional {
                    result.push(' ');
                    result.push_str(value);
                }
            } else {
                let mut order: Vec<usize> = (0..self.positional.len()).collect();
                order.sort_by_key(|&i| self.positional[i].0);
                for i in order {
                    result.push(' ');
                    result.push_str(&self.positional[i].1);
                }
            }
        }

        if !self.keyed_tokens.is_empty() {
            if self.field_order == FieldOrder::Declaration
                || self.keyed_tokens.len() == 1
                || self
                    .keyed_tokens
                    .windows(2)
                    .all(|w| w[0].0.as_str() <= w[1].0.as_str())
            {
                for (_, token) in &self.keyed_tokens {
                    result.push(' ');
                    result.push_str(token);
                }
            } else {
                let mut order: Vec<usize> = (0..self.keyed_tokens.len()).collect();
                order.sort_by(|&a, &b| self.keyed_tokens[a].0.cmp(&self.keyed_tokens[b].0));
                for i in order {
                    result.push(' ');
                    result.push_str(&self.keyed_tokens[i].1);
                }
            }
        }

        if !self.extra_keyed_tokens.is_empty() {
            if self.extra_keyed_tokens.len() == 1
                || self
                    .extra_keyed_tokens
                    .windows(2)
                    .all(|w| w[0].0.as_str() <= w[1].0.as_str())
            {
                for (_, token) in &self.extra_keyed_tokens {
                    result.push(' ');
                    result.push_str(token);
                }
            } else {
                let mut order: Vec<usize> = (0..self.extra_keyed_tokens.len()).collect();
                order.sort_by(|&a, &b| {
                    self.extra_keyed_tokens[a].0.cmp(&self.extra_keyed_tokens[b].0)
                });
                for i in order {
                    result.push(' ');
                    result.push_str(&self.extra_keyed_tokens[i].1);
                }
            }
        }

        if !self.flags.is_empty() {
            if self.field_order != FieldOrder::Lexicographical
                || self.flags.len() == 1
                || self.flags.windows(2).all(|w| w[0] <= w[1])
            {
                for token in &self.flags {
                    result.push(' ');
                    result.push_str(token);
                }
            } else {
                let mut flags: Vec<&str> = self.flags.iter().map(String::as_str).collect();
                flags.sort_unstable();
                for token in flags {
                    result.push(' ');
                    result.push_str(token);
                }
            }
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
        if self.bare_identifiers() && !bare_identifiers_enabled() {
            return with_bare_identifiers(|| self.render(w, name, indent));
        }
        write_indent(w, indent)?;

        let use_self_name = name == self.name;
        let (name_for_modifier, repr_for_modifier) = if use_self_name {
            (self.name.as_str(), self.name_repr())
        } else {
            (name, None)
        };
        let render_name = if use_self_name {
            render_node_name_with_repr(&self.name, self.name_repr())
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

        let mut prev_key: Option<&str> = None;
        let mut key_index: usize = 0;
        for (key, value) in self.ordered_attrs() {
            if prev_key == Some(key) {
                key_index += 1;
            } else {
                prev_key = Some(key);
                key_index = 0;
            }
            let rendered_key = render_key_with_repr(key, self.attr_repr(key));
            if let Some(repr) = self.attr_value_repr(key, key_index) {
                write!(w, " {}={}", rendered_key, repr)?;
            } else {
                write_keyed_value_tokens(w, &rendered_key, value)?;
            }
        }

        if !self.extra_attrs().is_empty() {
            let mut extras: Vec<(&str, &Value)> = self
                .extra_attrs()
                .iter()
                .map(|(k, v)| (k.as_str(), v))
                .collect();
            extras.sort_by_key(|(a, _)| *a);
            for (key, value) in extras {
                write_extra_attr_tokens(w, key, value)?;
            }
        }

        if !self.flags().is_empty() {
            if self.field_order() == FieldOrder::Lexicographical {
                let mut flags: Vec<&str> = self.flags().iter().map(|s| s.as_str()).collect();
                flags.sort_unstable();
                for flag in flags {
                    w.write_char(' ')?;
                    write_key(w, flag)?;
                }
            } else {
                for flag in self.flags() {
                    w.write_char(' ')?;
                    write_key(w, flag)?;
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
            node.name = crate::KdlStr::from(name);
            node.clear_name_repr();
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

/// Emit the children of a root [`Node`] as a flat document (no wrapper).
///
/// Counterpart to [`crate::to_kdl_document`]: callers build the root via
/// [`crate::KdlRender::render_node`] and this writes each child as a top-level
/// node directly into one output buffer without re-parsing.
pub fn render_document_children(root: &Node) -> String {
    render_document_children_with_config(root, &crate::ParseConfig::default())
}

/// Flat document emit using the provided rendering configuration.
pub fn render_document_children_with_config(root: &Node, config: &crate::ParseConfig) -> String {
    let children = root.children();
    if children.is_empty() {
        return String::new();
    }
    let mut out = String::with_capacity(children.len() * 64);
    write_document_children_with_config(&mut out, root, config).expect("write to String");
    out
}

#[doc(hidden)]
pub fn write_document_children_with_config<W: Write>(
    w: &mut W,
    root: &Node,
    config: &crate::ParseConfig,
) -> std::fmt::Result {
    if root.bare_identifiers() && !bare_identifiers_enabled() {
        return with_bare_identifiers(|| write_document_children_with_config(w, root, config));
    }

    for child in root.children() {
        write_node_with_config(w, child, config, 0)?;
        w.write_char('\n')?;
    }
    Ok(())
}

/// Direct-write helper for streaming derived struct headers.
#[doc(hidden)]
#[inline]
pub fn write_node_header<W: Write>(w: &mut W, name: &str, modifier: Modifier) -> std::fmt::Result {
    if modifier != Modifier::Inherit && is_valid_identifier(name) {
        w.write_str(render_modifier(modifier))?;
    }
    write_key(w, name)
}

/// Direct-write helper for streaming a plain string value (respecting `bare_identifiers`).
#[doc(hidden)]
#[inline]
pub fn write_kdl_string<W: Write>(w: &mut W, s: &str) -> std::fmt::Result {
    if bare_identifiers_enabled() && is_valid_identifier(s) {
        w.write_str(s)
    } else {
        write_escaped_string(w, s)
    }
}

/// Direct-write helper for streaming a lenient identifier string (`#[kdl(identifier)]`).
#[doc(hidden)]
#[inline]
pub fn write_kdl_lenient_str<W: Write>(w: &mut W, s: &str) -> std::fmt::Result {
    if crate::newtypes::LenientIdentifier::is_bare_str(s) {
        w.write_str(s)
    } else {
        write_kdl_string(w, s)
    }
}

/// Direct-write helper for streaming a single positional [`Value`] (or array of atoms).
#[doc(hidden)]
#[inline]
pub fn write_kdl_positional_value<W: Write>(w: &mut W, value: &Value) -> std::fmt::Result {
    w.write_char(' ')?;
    write_value_atom(w, value)
}

/// Direct-write helper for streaming a single value atom preceded by a space.
#[doc(hidden)]
#[inline]
pub fn write_kdl_value_atom<W: Write>(w: &mut W, value: &Value) -> std::fmt::Result {
    w.write_char(' ')?;
    write_value_atom(w, value)
}

/// Direct-write helper for streaming a modeled keyed [`Value`] attribute.
#[doc(hidden)]
#[inline]
pub fn write_kdl_keyed_atom<W: Write>(w: &mut W, key: &str, value: &Value) -> std::fmt::Result {
    w.write_char(' ')?;
    write_key(w, key)?;
    w.write_char('=')?;
    write_value_atom(w, value)
}

/// Direct-write helper for streaming a residual keyed [`Value`] attribute (expanding arrays).
#[doc(hidden)]
#[inline]
pub fn write_kdl_keyed_value<W: Write>(w: &mut W, key: &str, value: &Value) -> std::fmt::Result {
    write_extra_attr_tokens(w, key, value)
}

/// Direct-write helper for streaming a keyed string attribute without cloning.
#[doc(hidden)]
#[inline]
pub fn write_kdl_keyed_string<W: Write>(w: &mut W, key: &str, s: &str) -> std::fmt::Result {
    w.write_char(' ')?;
    write_key(w, key)?;
    w.write_char('=')?;
    write_kdl_string(w, s)
}

/// Direct-write helper for streaming a keyed lenient-identifier attribute without cloning.
#[doc(hidden)]
#[inline]
pub fn write_kdl_keyed_lenient_str<W: Write>(w: &mut W, key: &str, s: &str) -> std::fmt::Result {
    w.write_char(' ')?;
    write_key(w, key)?;
    w.write_char('=')?;
    write_kdl_lenient_str(w, s)
}

/// Direct-write helper for streaming a keyed pre-validated bare identifier attribute without cloning.
#[doc(hidden)]
#[inline]
pub fn write_kdl_keyed_raw<W: Write>(w: &mut W, key: &str, raw: &str) -> std::fmt::Result {
    w.write_char(' ')?;
    write_key(w, key)?;
    w.write_char('=')?;
    w.write_str(raw)
}

/// Direct-write helper for streaming a presence flag token.
#[doc(hidden)]
#[inline]
pub fn write_kdl_flag<W: Write>(w: &mut W, flag: &str) -> std::fmt::Result {
    w.write_char(' ')?;
    write_key(w, flag)
}

/// Direct-write helper for streaming a captured `KdlNode` with indentation.
#[doc(hidden)]
pub fn write_captured_node_indented<W: Write>(
    w: &mut W,
    node: &KdlNode,
    indent: usize,
) -> std::fmt::Result {
    let rendered = crate::render_captured_node(node);
    for (idx, line) in rendered.lines().enumerate() {
        if idx > 0 {
            w.write_char('\n')?;
        }
        write_indent(w, indent)?;
        w.write_str(line)?;
    }
    Ok(())
}

/// Direct-write helper for streaming a scalar/vec value child node.
#[doc(hidden)]
pub fn write_kdl_value_child_header<W: Write>(
    w: &mut W,
    name: &str,
    indent: usize,
) -> std::fmt::Result {
    write_indent(w, indent)?;
    write_key(w, name)
}

/// Check whether `config` uses legacy fragment keywords (which require quoting reserved node names).
#[doc(hidden)]
#[inline]
pub fn uses_legacy_fragment_keywords(config: &crate::ParseConfig) -> bool {
    legacy_fragment_keywords_active(config)
}

pub fn render_node_with_config(node: &Node, config: &crate::ParseConfig) -> String {
    let mut out = String::with_capacity(64);
    write_node_with_config(&mut out, node, config, 0).expect("write to String");
    out
}

pub(crate) fn write_escaped_string<W: Write>(w: &mut W, s: &str) -> std::fmt::Result {
    w.write_char('"')?;
    if s.bytes()
        .all(|b| (0x20..0x7f).contains(&b) && b != b'"' && b != b'\\')
    {
        w.write_str(s)?;
        return w.write_char('"');
    }

    let mut start = 0usize;
    for (idx, c) in s.char_indices() {
        let esc = match c {
            '"' => Some("\\\""),
            '\\' => Some("\\\\"),
            '\n' => Some("\\n"),
            '\r' => Some("\\r"),
            '\t' => Some("\\t"),
            c if c.is_control() => None,
            _ => continue,
        };
        if start < idx {
            w.write_str(&s[start..idx])?;
        }
        if let Some(esc) = esc {
            w.write_str(esc)?;
        } else {
            write!(w, "\\u{{{:x}}}", c as u32)?;
        }
        start = idx + c.len_utf8();
    }
    if start < s.len() {
        w.write_str(&s[start..])?;
    }
    w.write_char('"')
}

fn write_key<W: Write>(w: &mut W, key: &str) -> std::fmt::Result {
    if is_valid_identifier(key) {
        w.write_str(key)
    } else {
        write_escaped_string(w, key)
    }
}

fn write_node_name_with_repr<W: Write>(
    w: &mut W,
    name: &str,
    repr: Option<&str>,
) -> std::fmt::Result {
    if let Some(repr) = repr {
        w.write_str(repr)
    } else {
        write_key(w, name)
    }
}

fn write_value_atom<W: Write>(w: &mut W, value: &Value) -> std::fmt::Result {
    match value {
        Value::Null => w.write_str("#null"),
        Value::Bool(true) => w.write_str("#true"),
        Value::Bool(false) => w.write_str("#false"),
        Value::Int(n) => write!(w, "{n}"),
        Value::Float(f) => write_float(w, *f),
        Value::String(s) => {
            if bare_identifiers_enabled() && is_valid_identifier(s) {
                w.write_str(s)
            } else {
                write_escaped_string(w, s)
            }
        }
        Value::Identifier(s) => w.write_str(s.as_str()),
        Value::LenientIdentifier(s) => {
            if s.is_bare() || (bare_identifiers_enabled() && is_valid_identifier(s.as_str())) {
                w.write_str(s.as_str())
            } else {
                write_escaped_string(w, s.as_str())
            }
        }
        Value::Path(p) => write_escaped_string(w, &p.to_string_lossy()),
        Value::Array(arr) => {
            for (idx, item) in arr.iter().enumerate() {
                if idx > 0 {
                    w.write_char(' ')?;
                }
                write_value_atom(w, item)?;
            }
            Ok(())
        }
    }
}

fn write_arg_value_tokens<W: Write>(w: &mut W, value: &Value) -> std::fmt::Result {
    match value {
        Value::Array(values) => {
            for item in values {
                write_arg_value_tokens(w, item)?;
            }
            Ok(())
        }
        _ => {
            w.write_char(' ')?;
            write_value_atom(w, value)
        }
    }
}

fn write_keyed_value_tokens<W: Write>(
    w: &mut W,
    rendered_key: &str,
    value: &Value,
) -> std::fmt::Result {
    match value {
        Value::Array(values) => {
            for item in values {
                write_keyed_value_tokens(w, rendered_key, item)?;
            }
            Ok(())
        }
        _ => {
            w.write_char(' ')?;
            w.write_str(rendered_key)?;
            w.write_char('=')?;
            write_value_atom(w, value)
        }
    }
}

fn write_extra_attr_tokens<W: Write>(w: &mut W, key: &str, value: &Value) -> std::fmt::Result {
    match value {
        Value::Array(values) => {
            for item in values {
                write_extra_attr_tokens(w, key, item)?;
            }
            Ok(())
        }
        _ => {
            w.write_char(' ')?;
            write_key(w, key)?;
            w.write_char('=')?;
            write_value_atom(w, value)
        }
    }
}

fn write_attr_entry_tokens<W: Write>(
    w: &mut W,
    key: &str,
    key_repr: Option<&str>,
    value: &Value,
) -> std::fmt::Result {
    match value {
        Value::Array(values) => {
            for item in values {
                write_attr_entry_tokens(w, key, key_repr, item)?;
            }
            Ok(())
        }
        _ => {
            w.write_char(' ')?;
            if let Some(repr) = key_repr {
                w.write_str(repr)?;
            } else {
                write_key(w, key)?;
            }
            w.write_char('=')?;
            write_value_atom(w, value)
        }
    }
}

pub(crate) fn write_node_with_config<W: Write>(
    w: &mut W,
    node: &Node,
    config: &crate::ParseConfig,
    indent: usize,
) -> std::fmt::Result {
    if node.bare_identifiers() && !bare_identifiers_enabled() {
        return with_bare_identifiers(|| write_node_with_config(w, node, config, indent));
    }

    write_indent(w, indent)?;

    let legacy_reserved = legacy_fragment_keywords_active(config)
        && crate::fragments::is_fragment_directive_name(&node.name);
    let owned_escaped_name;
    let name_repr: Option<&str> = if legacy_reserved {
        match node.name_repr().filter(|repr| {
            let repr = repr.trim();
            repr.starts_with('"') || repr.starts_with('#') || repr.starts_with('r')
        }) {
            Some(repr) => Some(repr),
            None => {
                owned_escaped_name = escape_string(&node.name);
                Some(owned_escaped_name.as_str())
            }
        }
    } else {
        node.name_repr()
    };

    let modifier = if node.modifier != Modifier::Inherit
        && (name_repr.is_some() || !is_valid_identifier(&node.name))
    {
        ""
    } else {
        render_modifier(node.modifier)
    };
    w.write_str(modifier)?;
    write_node_name_with_repr(w, &node.name, name_repr)?;

    for (idx, value) in node.args().iter().enumerate() {
        if let Some(repr) = node.arg_repr(idx) {
            w.write_char(' ')?;
            w.write_str(repr)?;
        } else {
            write_arg_value_tokens(w, value)?;
        }
    }

    if !node.attrs().is_empty() {
        let mut prev_key: Option<&str> = None;
        let mut key_index: usize = 0;
        for (key, value) in node.ordered_attrs() {
            if prev_key == Some(key) {
                key_index += 1;
            } else {
                prev_key = Some(key);
                key_index = 0;
            }
            let key_repr = node.attr_repr(key);
            if let Some(value_repr) = node.attr_value_repr(key, key_index) {
                w.write_char(' ')?;
                if let Some(repr) = key_repr {
                    w.write_str(repr)?;
                } else {
                    write_key(w, key)?;
                }
                w.write_char('=')?;
                w.write_str(value_repr)?;
            } else {
                write_attr_entry_tokens(w, key, key_repr, value)?;
            }
        }
    }

    if !node.extra_attrs().is_empty() {
        let mut extras: Vec<(&str, &Value)> = node
            .extra_attrs()
            .iter()
            .map(|(k, v)| (k.as_str(), v))
            .collect();
        extras.sort_by_key(|(a, _)| *a);
        for (key, value) in extras {
            write_extra_attr_tokens(w, key, value)?;
        }
    }

    if !node.flags().is_empty() {
        if node.field_order() == FieldOrder::Lexicographical {
            let mut flags: Vec<&str> = node.flags().iter().map(|s| s.as_str()).collect();
            flags.sort_unstable();
            for flag in flags {
                w.write_char(' ')?;
                write_key(w, flag)?;
            }
        } else {
            for flag in node.flags() {
                w.write_char(' ')?;
                write_key(w, flag)?;
            }
        }
    }

    if !node.children().is_empty() {
        w.write_str(" {\n")?;
        for child in node.children() {
            write_node_with_config(w, child, config, indent + 1)?;
            w.write_char('\n')?;
        }
        write_indent(w, indent)?;
        w.write_char('}')?;
    }

    Ok(())
}

fn legacy_fragment_keywords_active(config: &crate::ParseConfig) -> bool {
    config.expand_fragments && config.fragment_syntax == crate::FragmentSyntax::LegacyKeywords
}

pub fn render_flatten<T: crate::KdlRender>(value: &T, name: &str) -> Node {
    value.render_node(name)
}

pub fn render_child_node<T: crate::KdlRender>(value: &T, name: &str) -> Node {
    value.render_node(name)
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
