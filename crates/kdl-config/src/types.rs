use std::collections::HashMap;
use std::path::PathBuf;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NodeLocation {
    pub source: Option<PathBuf>,
    pub line: usize,
    pub column: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Modifier {
    #[default]
    Inherit,
    Replace,
    Append,
    Remove,
    Flatten,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MergeModifierPolicy {
    Consume,
    Preserve,
}

/// Ordering policy used when derived values are rendered canonically.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum FieldOrder {
    /// Preserve the crate's compatibility-oriented canonical layout: sorted
    /// properties, then sorted scalar value children, then sorted node children.
    #[default]
    Canonical,
    /// Preserve Rust field declaration order within each KDL structural level.
    Declaration,
    /// Sort properties and all children lexicographically by their rendered KDL name.
    Lexicographical,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Value {
    Null,
    Bool(bool),
    Int(i128),
    Float(f64),
    String(String),
    /// A validated string that must render using KDL's bare identifier syntax.
    Identifier(crate::newtypes::Identifier),
    /// A string that prefers bare identifier syntax and uses quotes when needed.
    LenientIdentifier(crate::newtypes::LenientIdentifier),
    Path(PathBuf),
    Array(Vec<Value>),
}

impl From<&kdl::KdlValue> for Value {
    fn from(value: &kdl::KdlValue) -> Self {
        match value {
            kdl::KdlValue::String(value) => Value::String(value.clone()),
            kdl::KdlValue::Integer(value) => Value::Int(*value),
            kdl::KdlValue::Float(value) => Value::Float(*value),
            kdl::KdlValue::Bool(value) => Value::Bool(*value),
            kdl::KdlValue::Null => Value::Null,
        }
    }
}

impl From<String> for Value {
    fn from(value: String) -> Self {
        Value::String(value)
    }
}

impl From<&str> for Value {
    fn from(value: &str) -> Self {
        Value::String(value.to_string())
    }
}

impl From<PathBuf> for Value {
    fn from(value: PathBuf) -> Self {
        Value::Path(value)
    }
}

impl From<&std::path::Path> for Value {
    fn from(value: &std::path::Path) -> Self {
        Value::Path(value.to_path_buf())
    }
}

impl From<bool> for Value {
    fn from(value: bool) -> Self {
        Value::Bool(value)
    }
}

macro_rules! impl_value_from_integer {
    ($($ty:ty),+ $(,)?) => {
        $(
            impl From<$ty> for Value {
                fn from(value: $ty) -> Self {
                    Value::Int(value as i128)
                }
            }
        )+
    };
}

impl_value_from_integer!(i8, i16, isize, u8, u16);

impl From<i64> for Value {
    fn from(value: i64) -> Self {
        Value::Int(value as i128)
    }
}

impl From<i128> for Value {
    fn from(value: i128) -> Self {
        Value::Int(value)
    }
}

impl From<i32> for Value {
    fn from(value: i32) -> Self {
        Value::Int(value as i128)
    }
}

impl From<u64> for Value {
    fn from(value: u64) -> Self {
        Value::Int(value as i128)
    }
}

impl From<u32> for Value {
    fn from(value: u32) -> Self {
        Value::Int(value as i128)
    }
}

impl From<usize> for Value {
    fn from(value: usize) -> Self {
        Value::Int(value as i128)
    }
}

impl From<f64> for Value {
    fn from(value: f64) -> Self {
        Value::Float(value)
    }
}

impl From<f32> for Value {
    fn from(value: f32) -> Self {
        Value::Float(value as f64)
    }
}

impl<T: Into<Value>> From<Vec<T>> for Value {
    fn from(values: Vec<T>) -> Self {
        Value::Array(values.into_iter().map(Into::into).collect())
    }
}

impl Value {
    pub fn as_bool(&self) -> Option<bool> {
        match self {
            Value::Bool(b) => Some(*b),
            _ => None,
        }
    }

    pub fn as_i64(&self) -> Option<i64> {
        match self {
            Value::Int(n) if *n >= i64::MIN as i128 && *n <= i64::MAX as i128 => Some(*n as i64),
            _ => None,
        }
    }

    pub fn as_u64(&self) -> Option<u64> {
        match self {
            Value::Int(n) if *n >= 0 && *n <= u64::MAX as i128 => Some(*n as u64),
            _ => None,
        }
    }

    pub fn as_u32(&self) -> Option<u32> {
        match self {
            Value::Int(n) if *n >= 0 && *n <= u32::MAX as i128 => Some(*n as u32),
            _ => None,
        }
    }

    pub fn as_f64(&self) -> Option<f64> {
        match self {
            Value::Float(f) => Some(*f),
            Value::Int(n) => Some(*n as f64),
            _ => None,
        }
    }

    pub fn as_str(&self) -> Option<&str> {
        match self {
            Value::String(s) => Some(s),
            Value::Identifier(s) => Some(s.as_str()),
            Value::LenientIdentifier(s) => Some(s.as_str()),
            _ => None,
        }
    }

    pub fn as_path(&self) -> Option<&PathBuf> {
        match self {
            Value::Path(p) => Some(p),
            _ => None,
        }
    }

    pub fn as_array(&self) -> Option<&[Value]> {
        match self {
            Value::Array(arr) => Some(arr),
            _ => None,
        }
    }

    pub fn type_name(&self) -> &'static str {
        match self {
            Value::Null => "null",
            Value::Bool(_) => "bool",
            Value::Int(_) => "int",
            Value::Float(_) => "float",
            Value::String(_) => "string",
            Value::Identifier(_) => "identifier",
            Value::LenientIdentifier(_) => "lenient identifier",
            Value::Path(_) => "path",
            Value::Array(_) => "array",
        }
    }
}

#[derive(Debug, Clone, Default)]
pub struct Node {
    pub name: String,
    pub modifier: Modifier,
    pub name_repr: Option<String>,
    pub location: Option<NodeLocation>,
    pub path: Option<String>,
    args: Vec<Value>,
    arg_reprs: Vec<Option<String>>,
    attrs: HashMap<String, Vec<Value>>,
    attr_order: Vec<String>,
    attr_reprs: HashMap<String, String>,
    children: Vec<Node>,
    field_order: FieldOrder,
    bare_identifiers: bool,
}

impl Node {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn named(name: impl Into<String>) -> Self {
        Self {
            name: name.into(),
            bare_identifiers: crate::render::bare_identifiers_enabled(),
            ..Default::default()
        }
    }

    pub fn with_modifier(mut self, modifier: Modifier) -> Self {
        self.modifier = modifier;
        self
    }

    pub fn with_name_repr(mut self, repr: impl Into<String>) -> Self {
        self.name_repr = Some(repr.into());
        self
    }

    pub fn with_location(mut self, location: NodeLocation) -> Self {
        self.location = Some(location);
        self
    }

    pub fn with_path(mut self, path: impl Into<String>) -> Self {
        self.path = Some(path.into());
        self
    }

    pub fn with_arg(mut self, arg: Value) -> Self {
        self.args.push(arg);
        self.arg_reprs.push(None);
        self
    }

    pub fn with_arg_repr(mut self, arg: Value, repr: Option<String>) -> Self {
        self.args.push(arg);
        self.arg_reprs.push(repr);
        self
    }

    pub fn with_attr(mut self, key: impl Into<String>, value: Value) -> Self {
        self.set_attr(key, value);
        self
    }

    pub fn with_attr_repr(mut self, key: impl Into<String>, repr: impl Into<String>) -> Self {
        self.attr_reprs.insert(key.into(), repr.into());
        self
    }

    pub fn with_child(mut self, child: Node) -> Self {
        self.children.push(child);
        self
    }

    pub fn add_arg(&mut self, value: Value) {
        self.args.push(value);
        self.arg_reprs.push(None);
    }

    pub fn add_arg_with_repr(&mut self, value: Value, repr: Option<String>) {
        self.args.push(value);
        self.arg_reprs.push(repr);
    }

    pub fn insert_arg(&mut self, index: usize, value: Value) {
        self.insert_arg_with_repr(index, value, None);
    }

    pub fn insert_arg_with_repr(&mut self, index: usize, value: Value, repr: Option<String>) {
        let idx = index.min(self.args.len());
        self.args.insert(idx, value);
        self.arg_reprs.insert(idx, repr);
    }

    pub fn add_child(&mut self, child: Node) {
        self.children.push(child);
    }

    pub fn set_attr(&mut self, key: impl Into<String>, value: Value) {
        let key = key.into();
        if !self.attrs.contains_key(&key) {
            self.attr_order.push(key.clone());
        }
        self.attrs.entry(key).or_default().push(value);
    }

    pub fn set_attr_repr(&mut self, key: impl Into<String>, repr: impl Into<String>) {
        self.attr_reprs.insert(key.into(), repr.into());
    }

    pub fn set_child(&mut self, child: Node) {
        self.children.push(child);
    }

    pub fn args(&self) -> &[Value] {
        &self.args
    }

    pub fn arg_repr(&self, index: usize) -> Option<&str> {
        self.arg_reprs.get(index).and_then(|repr| repr.as_deref())
    }

    pub fn attrs(&self) -> &HashMap<String, Vec<Value>> {
        &self.attrs
    }

    /// Return attributes in the node's configured rendering order.
    pub fn ordered_attrs(&self) -> Vec<(&str, &[Value])> {
        let mut keys: Vec<&str> = match self.field_order {
            FieldOrder::Declaration => self.attr_order.iter().map(String::as_str).collect(),
            FieldOrder::Canonical | FieldOrder::Lexicographical => {
                self.attrs.keys().map(String::as_str).collect()
            }
        };
        if self.field_order != FieldOrder::Declaration {
            keys.sort_unstable();
        }
        keys.into_iter()
            .filter_map(|key| self.attrs.get(key).map(|values| (key, values.as_slice())))
            .collect()
    }

    /// Set the ordering policy used when this node is rendered.
    pub fn set_field_order(&mut self, field_order: FieldOrder) {
        self.field_order = field_order;
    }

    /// Set the ordering policy used when this node is rendered.
    pub fn with_field_order(mut self, field_order: FieldOrder) -> Self {
        self.field_order = field_order;
        self
    }

    /// Return the ordering policy used when this node is rendered.
    pub fn field_order(&self) -> FieldOrder {
        self.field_order
    }

    pub(crate) fn bare_identifiers(&self) -> bool {
        self.bare_identifiers
    }

    pub fn name_repr(&self) -> Option<&str> {
        self.name_repr.as_deref()
    }

    pub fn location(&self) -> Option<NodeLocation> {
        self.location.clone()
    }

    pub fn path(&self) -> Option<&str> {
        self.path.as_deref()
    }

    pub fn attr_repr(&self, key: &str) -> Option<&str> {
        self.attr_reprs.get(key).map(|v| v.as_str())
    }

    pub fn children(&self) -> &[Node] {
        &self.children
    }

    pub fn attr_values(&self, key: &str) -> Option<&[Value]> {
        self.attrs.get(key).map(|values| values.as_slice())
    }

    pub fn attr(&self, key: &str) -> Option<&Value> {
        self.attr_values(key).and_then(|values| values.first())
    }

    pub fn arg(&self, index: usize) -> Option<&Value> {
        self.args.get(index)
    }

    pub fn child(&self, name: &str) -> Option<&Node> {
        self.children.iter().find(|c| c.name == name)
    }

    pub fn children_named<'a>(&'a self, name: &'a str) -> impl Iterator<Item = &'a Node> + 'a {
        self.children.iter().filter(move |c| c.name == name)
    }

    pub fn without_first_arg(&self) -> Self {
        self.without_arg(0)
    }

    pub fn without_arg(&self, index: usize) -> Self {
        if index >= self.args.len() {
            return self.clone();
        }
        let mut copy = self.clone();
        copy.args.remove(index);
        if index < copy.arg_reprs.len() {
            copy.arg_reprs.remove(index);
        }
        copy
    }

    pub fn without_attr(&self, key: &str) -> Self {
        if !self.attrs.contains_key(key) {
            return self.clone();
        }
        let mut copy = self.clone();
        copy.attrs.remove(key);
        copy.attr_order.retain(|candidate| candidate != key);
        copy.attr_reprs.remove(key);
        copy
    }

    /// Remove all children with the provided name. Returns the number removed.
    pub fn remove_children_named(&mut self, name: &str) -> usize {
        let before = self.children.len();
        self.children.retain(|c| c.name != name);
        before - self.children.len()
    }

    /// Merge another node into this one, appending values and children.
    ///
    /// If names differ and this node already has a name, the other node is added
    /// as a child instead of merging.
    pub fn merge(&mut self, other: Node) {
        self.merge_with(other, MergeModifierPolicy::Consume);
    }

    /// Merge a child node by name, or append if no matching child exists.
    pub fn merge_child_by_name(&mut self, child: Node) {
        self.merge_child_by_name_with(child, MergeModifierPolicy::Consume);
    }

    /// Merge another node into this one, optionally preserving modifiers.
    pub fn merge_with(&mut self, other: Node, policy: MergeModifierPolicy) {
        if self.name.is_empty() {
            self.name = other.name.clone();
        } else if !other.name.is_empty() && self.name != other.name {
            self.merge_child_by_name_with(other, policy);
            return;
        }

        if other.modifier == Modifier::Replace {
            let mut replaced = other;
            if matches!(policy, MergeModifierPolicy::Consume) {
                replaced.modifier = Modifier::Inherit;
            }
            *self = replaced;
            return;
        }

        let mut other = other;
        if matches!(policy, MergeModifierPolicy::Consume) {
            other.modifier = Modifier::Inherit;
        }

        if other.name_repr.is_some() {
            self.name_repr = other.name_repr.clone();
        }
        if other.location.is_some() {
            self.location = other.location;
        }
        if other.path.is_some() {
            self.path = other.path.clone();
        }

        if matches!(policy, MergeModifierPolicy::Preserve) {
            self.modifier = Modifier::Inherit;
        }

        self.args.extend(other.args);
        self.arg_reprs.extend(other.arg_reprs);

        for key in other.attr_order {
            if !self.attrs.contains_key(&key) {
                self.attr_order.push(key);
            }
        }
        for (key, values) in other.attrs {
            self.attrs.entry(key).or_default().extend(values);
        }

        for (key, repr) in other.attr_reprs {
            self.attr_reprs.insert(key, repr);
        }

        for child in other.children {
            self.merge_child_by_name_with(child, policy);
        }
    }

    /// Merge a child node by name, optionally preserving modifiers.
    pub fn merge_child_by_name_with(&mut self, mut child: Node, policy: MergeModifierPolicy) {
        match child.modifier {
            Modifier::Remove => {
                self.remove_children_named(&child.name);
            }
            Modifier::Replace => {
                self.remove_children_named(&child.name);
                if matches!(policy, MergeModifierPolicy::Consume) {
                    child.modifier = Modifier::Inherit;
                }
                self.children.push(child);
            }
            Modifier::Append => {
                if matches!(policy, MergeModifierPolicy::Consume) {
                    child.modifier = Modifier::Inherit;
                }
                self.children.push(child);
            }
            Modifier::Flatten => {
                if let Some(existing) = self.children.iter_mut().find(|c| c.name == child.name) {
                    if matches!(policy, MergeModifierPolicy::Consume) {
                        child.modifier = Modifier::Inherit;
                    }
                    existing.merge_with(child, policy);
                } else {
                    if matches!(policy, MergeModifierPolicy::Consume) {
                        child.modifier = Modifier::Inherit;
                    }
                    self.children.push(child);
                }
            }
            Modifier::Inherit => {
                if let Some(existing) = self.children.iter_mut().find(|c| c.name == child.name) {
                    existing.merge_with(child, policy);
                } else {
                    if matches!(policy, MergeModifierPolicy::Consume) {
                        child.modifier = Modifier::Inherit;
                    }
                    self.children.push(child);
                }
            }
        }
    }

    /// Overlay a child node by name using layered-configuration semantics.
    ///
    /// Unlike [`Self::merge_child_by_name_with`], values supplied by the later
    /// node replace earlier arguments and same-key attributes. Repeated values
    /// within the later node are preserved. Child nodes continue to merge
    /// recursively by name unless a modifier requests append, replace, or
    /// removal.
    pub(crate) fn overlay_child_by_name_with(
        &mut self,
        mut child: Node,
        policy: MergeModifierPolicy,
    ) {
        match child.modifier {
            Modifier::Remove => {
                self.remove_children_named(&child.name);
            }
            Modifier::Replace => {
                self.remove_children_named(&child.name);
                if matches!(policy, MergeModifierPolicy::Consume) {
                    child.modifier = Modifier::Inherit;
                }
                self.children.push(child);
            }
            Modifier::Append => {
                if matches!(policy, MergeModifierPolicy::Consume) {
                    child.modifier = Modifier::Inherit;
                }
                self.children.push(child);
            }
            Modifier::Flatten | Modifier::Inherit => {
                if let Some(existing) = self.children.iter_mut().find(|c| c.name == child.name) {
                    existing.overlay_with(child, policy);
                } else {
                    if matches!(policy, MergeModifierPolicy::Consume) {
                        child.modifier = Modifier::Inherit;
                    }
                    self.children.push(child);
                }
            }
        }
    }

    fn overlay_with(&mut self, mut other: Node, policy: MergeModifierPolicy) {
        if other.modifier == Modifier::Replace {
            if matches!(policy, MergeModifierPolicy::Consume) {
                other.modifier = Modifier::Inherit;
            }
            *self = other;
            return;
        }

        if matches!(policy, MergeModifierPolicy::Consume) {
            other.modifier = Modifier::Inherit;
        }

        if other.name_repr.is_some() {
            self.name_repr = other.name_repr.take();
        }
        if other.location.is_some() {
            self.location = other.location;
        }
        if other.path.is_some() {
            self.path = other.path.take();
        }
        if matches!(policy, MergeModifierPolicy::Preserve) {
            self.modifier = Modifier::Inherit;
        }

        if !other.args.is_empty() {
            self.args = other.args;
            self.arg_reprs = other.arg_reprs;
        }

        for key in other.attr_order {
            if !self.attrs.contains_key(&key) {
                self.attr_order.push(key);
            }
        }
        for (key, values) in other.attrs {
            self.attrs.insert(key, values);
        }
        for (key, repr) in other.attr_reprs {
            self.attr_reprs.insert(key, repr);
        }

        for child in other.children {
            self.overlay_child_by_name_with(child, policy);
        }
    }

    pub fn value(&self) -> Value {
        let args = self.args();
        let children = self.children();
        if args.is_empty() {
            if children.is_empty() {
                return Value::Null;
            }
            return children.first().unwrap().value();
        }
        args.first().unwrap_or(&Value::Null).clone()
    }
}
