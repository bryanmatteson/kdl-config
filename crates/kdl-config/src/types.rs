use std::collections::HashMap;
use std::path::PathBuf;

use crate::newtypes::KdlStr;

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
    String(KdlStr),
    /// A validated string that must render using KDL's bare identifier syntax.
    Identifier(crate::newtypes::Identifier),
    /// A string that prefers bare identifier syntax and uses quotes when needed.
    LenientIdentifier(crate::newtypes::LenientIdentifier),
    Path(PathBuf),
    Array(Vec<Value>),
}

impl From<&kdl::KdlValue> for Value {
    #[inline]
    fn from(value: &kdl::KdlValue) -> Self {
        match value {
            kdl::KdlValue::String(value) => Value::String(KdlStr::from(value.as_str())),
            kdl::KdlValue::Integer(value) => Value::Int(*value),
            kdl::KdlValue::Float(value) => Value::Float(*value),
            kdl::KdlValue::Bool(value) => Value::Bool(*value),
            kdl::KdlValue::Null => Value::Null,
        }
    }
}

impl From<KdlStr> for Value {
    #[inline]
    fn from(value: KdlStr) -> Self {
        Value::String(value)
    }
}

impl From<String> for Value {
    #[inline]
    fn from(value: String) -> Self {
        Value::String(KdlStr::from(value))
    }
}

impl From<&str> for Value {
    #[inline]
    fn from(value: &str) -> Self {
        Value::String(KdlStr::from(value))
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
    #[inline]
    fn from(value: bool) -> Self {
        Value::Bool(value)
    }
}

macro_rules! impl_value_from_integer {
    ($($ty:ty),+ $(,)?) => {
        $(
            impl From<$ty> for Value {
                #[inline]
                fn from(value: $ty) -> Self {
                    Value::Int(value as i128)
                }
            }
        )+
    };
}

impl_value_from_integer!(i8, i16, isize, u8, u16);

impl From<i64> for Value {
    #[inline]
    fn from(value: i64) -> Self {
        Value::Int(value as i128)
    }
}

impl From<i128> for Value {
    #[inline]
    fn from(value: i128) -> Self {
        Value::Int(value)
    }
}

impl From<i32> for Value {
    #[inline]
    fn from(value: i32) -> Self {
        Value::Int(value as i128)
    }
}

impl From<u64> for Value {
    #[inline]
    fn from(value: u64) -> Self {
        Value::Int(value as i128)
    }
}

impl From<u32> for Value {
    #[inline]
    fn from(value: u32) -> Self {
        Value::Int(value as i128)
    }
}

impl From<usize> for Value {
    #[inline]
    fn from(value: usize) -> Self {
        Value::Int(value as i128)
    }
}

impl From<f64> for Value {
    #[inline]
    fn from(value: f64) -> Self {
        Value::Float(value)
    }
}

impl From<f32> for Value {
    #[inline]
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

    #[inline]
    pub fn as_str(&self) -> Option<&str> {
        match self {
            Value::String(s) => Some(s.as_str()),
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

/// Inline-first positional argument storage (0 heap allocations for 0 or 1 positional arg).
#[derive(Debug, Clone, Default)]
enum SmallArgs {
    #[default]
    Empty,
    One(Value),
    Many(Vec<Value>),
}

impl SmallArgs {
    #[inline]
    fn with_capacity(cap: usize) -> Self {
        if cap <= 1 {
            Self::Empty
        } else {
            Self::Many(Vec::with_capacity(cap))
        }
    }

    #[inline]
    fn as_slice(&self) -> &[Value] {
        match self {
            Self::Empty => &[],
            Self::One(v) => std::slice::from_ref(v),
            Self::Many(v) => v.as_slice(),
        }
    }

    #[inline]
    fn len(&self) -> usize {
        self.as_slice().len()
    }

    #[inline]
    fn is_empty(&self) -> bool {
        self.len() == 0
    }

    #[inline]
    fn push(&mut self, value: Value) {
        match std::mem::take(self) {
            Self::Empty => *self = Self::One(value),
            Self::One(first) => {
                let mut v = Vec::with_capacity(4);
                v.push(first);
                v.push(value);
                *self = Self::Many(v);
            }
            Self::Many(mut v) => {
                v.push(value);
                *self = Self::Many(v);
            }
        }
    }

    fn insert(&mut self, index: usize, value: Value) {
        match std::mem::take(self) {
            Self::Empty => *self = Self::One(value),
            Self::One(first) => {
                let mut v = Vec::with_capacity(4);
                if index == 0 {
                    v.push(value);
                    v.push(first);
                } else {
                    v.push(first);
                    v.push(value);
                }
                *self = Self::Many(v);
            }
            Self::Many(mut v) => {
                let idx = index.min(v.len());
                v.insert(idx, value);
                *self = Self::Many(v);
            }
        }
    }

    fn remove(&mut self, index: usize) {
        match self {
            Self::Empty => {}
            Self::One(_) => {
                if index == 0 {
                    *self = Self::Empty;
                }
            }
            Self::Many(v) => {
                if index < v.len() {
                    v.remove(index);
                }
            }
        }
    }

    fn extend_from(&mut self, other: Self) {
        match other {
            Self::Empty => {}
            Self::One(v) => self.push(v),
            Self::Many(other_v) => {
                for v in other_v {
                    self.push(v);
                }
            }
        }
    }
}

/// Inline-first flag storage (0 heap allocations for 0, 1, or 2 flags).
#[derive(Debug, Clone, Default)]
enum SmallFlags {
    #[default]
    Empty,
    One(KdlStr),
    Two([KdlStr; 2]),
    Many(Vec<KdlStr>),
}

impl SmallFlags {
    #[inline]
    fn with_capacity(cap: usize) -> Self {
        if cap <= 2 {
            Self::Empty
        } else {
            Self::Many(Vec::with_capacity(cap))
        }
    }

    #[inline]
    fn as_slice(&self) -> &[KdlStr] {
        match self {
            Self::Empty => &[],
            Self::One(f) => std::slice::from_ref(f),
            Self::Two(pair) => pair.as_slice(),
            Self::Many(v) => v.as_slice(),
        }
    }

    #[inline]
    fn is_empty(&self) -> bool {
        self.as_slice().is_empty()
    }

    #[inline]
    fn push(&mut self, flag: KdlStr) {
        match std::mem::take(self) {
            Self::Empty => *self = Self::One(flag),
            Self::One(a) => *self = Self::Two([a, flag]),
            Self::Two([a, b]) => {
                let mut v = Vec::with_capacity(4);
                v.push(a);
                v.push(b);
                v.push(flag);
                *self = Self::Many(v);
            }
            Self::Many(mut v) => {
                v.push(flag);
                *self = Self::Many(v);
            }
        }
    }

    fn extend_from(&mut self, other: Self) {
        match other {
            Self::Empty => {}
            Self::One(f) => self.push(f),
            Self::Two([a, b]) => {
                self.push(a);
                self.push(b);
            }
            Self::Many(other_v) => {
                for f in other_v {
                    self.push(f);
                }
            }
        }
    }
}

/// Flat insertion-ordered attribute storage with 4 inline slots (0 heap allocations for 0..=4 attrs).
#[derive(Debug, Clone)]
#[allow(clippy::large_enum_variant)]
enum SmallAttrs {
    Inline {
        len: u8,
        items: [(KdlStr, Value); 4],
    },
    Heap(Vec<(KdlStr, Value)>),
}

impl Default for SmallAttrs {
    #[inline]
    fn default() -> Self {
        Self::Inline {
            len: 0,
            items: [
                (KdlStr::empty(), Value::Null),
                (KdlStr::empty(), Value::Null),
                (KdlStr::empty(), Value::Null),
                (KdlStr::empty(), Value::Null),
            ],
        }
    }
}

impl SmallAttrs {
    #[inline]
    fn with_capacity(cap: usize) -> Self {
        if cap <= 4 {
            Self::default()
        } else {
            Self::Heap(Vec::with_capacity(cap))
        }
    }

    #[inline]
    fn as_slice(&self) -> &[(KdlStr, Value)] {
        match self {
            Self::Inline { len, items } => &items[..*len as usize],
            Self::Heap(v) => v.as_slice(),
        }
    }

    #[inline]
    fn count_key(&self, key: &str) -> usize {
        self.as_slice()
            .iter()
            .filter(|(k, _)| k.as_str() == key)
            .count()
    }

    #[inline]
    fn push(&mut self, key: KdlStr, value: Value) {
        match self {
            Self::Inline { len, items } => {
                let n = *len as usize;
                if n < 4 {
                    items[n] = (key, value);
                    *len = (n + 1) as u8;
                    return;
                }
                let mut vec = Vec::with_capacity(8);
                for slot in items.iter_mut() {
                    vec.push(std::mem::replace(slot, (KdlStr::empty(), Value::Null)));
                }
                vec.push((key, value));
                *self = Self::Heap(vec);
            }
            Self::Heap(v) => v.push((key, value)),
        }
    }

    fn retain_not_key(&mut self, key: &str) {
        match self {
            Self::Inline { len, items } => {
                let n = *len as usize;
                let mut write = 0usize;
                for read in 0..n {
                    if items[read].0.as_str() != key {
                        if write != read {
                            items[write] =
                                std::mem::replace(&mut items[read], (KdlStr::empty(), Value::Null));
                        }
                        write += 1;
                    } else {
                        items[read] = (KdlStr::empty(), Value::Null);
                    }
                }
                *len = write as u8;
            }
            Self::Heap(v) => v.retain(|(k, _)| k.as_str() != key),
        }
    }

    fn drain_into_vec(self) -> Vec<(KdlStr, Value)> {
        match self {
            Self::Inline { len, mut items } => {
                let n = len as usize;
                let mut out = Vec::with_capacity(n);
                for item in items.iter_mut().take(n) {
                    out.push(std::mem::replace(item, (KdlStr::empty(), Value::Null)));
                }
                out
            }
            Self::Heap(v) => v,
        }
    }
}

/// Inline-first residual attribute storage (0 heap allocations for 0 or 1 extra attr).
#[derive(Debug, Clone, Default)]
enum SmallExtraAttrs {
    #[default]
    Empty,
    One((KdlStr, Value)),
    Many(Vec<(KdlStr, Value)>),
}

impl SmallExtraAttrs {
    #[inline]
    fn as_slice(&self) -> &[(KdlStr, Value)] {
        match self {
            Self::Empty => &[],
            Self::One(pair) => std::slice::from_ref(pair),
            Self::Many(v) => v.as_slice(),
        }
    }

    #[inline]
    fn is_empty(&self) -> bool {
        self.as_slice().is_empty()
    }

    #[inline]
    fn push(&mut self, key: KdlStr, value: Value) {
        match std::mem::take(self) {
            Self::Empty => *self = Self::One((key, value)),
            Self::One(first) => {
                let mut v = Vec::with_capacity(4);
                v.push(first);
                v.push((key, value));
                *self = Self::Many(v);
            }
            Self::Many(mut v) => {
                v.push((key, value));
                *self = Self::Many(v);
            }
        }
    }

    fn extend_from(&mut self, other: Self) {
        match other {
            Self::Empty => {}
            Self::One((k, v)) => self.push(k, v),
            Self::Many(other_v) => {
                for (k, v) in other_v {
                    self.push(k, v);
                }
            }
        }
    }
}

/// Cold representation/location metadata allocated only when a node carries raw reprs or source info.
#[derive(Debug, Clone, Default)]
struct NodeMeta {
    name_repr: Option<String>,
    location: Option<NodeLocation>,
    path: Option<String>,
    arg_reprs: Vec<Option<String>>,
    attr_reprs: HashMap<KdlStr, String>,
    attr_value_reprs: HashMap<KdlStr, Vec<Option<String>>>,
}

#[derive(Debug, Clone, Default)]
pub struct Node {
    pub name: KdlStr,
    pub modifier: Modifier,
    args: SmallArgs,
    attrs: SmallAttrs,
    extra_attrs: SmallExtraAttrs,
    flags: SmallFlags,
    children: Vec<Node>,
    meta: Option<Box<NodeMeta>>,
    field_order: FieldOrder,
    bare_identifiers: bool,
}

impl Node {
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }

    #[inline]
    pub fn named(name: impl Into<KdlStr>) -> Self {
        Self {
            name: name.into(),
            bare_identifiers: crate::render::bare_identifiers_enabled(),
            ..Default::default()
        }
    }

    #[doc(hidden)]
    #[inline]
    pub fn with_capacities(
        name: impl Into<KdlStr>,
        modifier: Modifier,
        field_order: FieldOrder,
        args_cap: usize,
        attrs_cap: usize,
        flags_cap: usize,
        children_cap: usize,
    ) -> Self {
        Self {
            name: name.into(),
            modifier,
            args: SmallArgs::with_capacity(args_cap),
            attrs: SmallAttrs::with_capacity(attrs_cap),
            extra_attrs: SmallExtraAttrs::Empty,
            flags: SmallFlags::with_capacity(flags_cap),
            children: if children_cap > 0 {
                Vec::with_capacity(children_cap)
            } else {
                Vec::new()
            },
            meta: None,
            field_order,
            bare_identifiers: crate::render::bare_identifiers_enabled(),
        }
    }

    #[inline]
    fn meta_mut(&mut self) -> &mut NodeMeta {
        self.meta.get_or_insert_with(|| Box::new(NodeMeta::default()))
    }

    pub fn with_modifier(mut self, modifier: Modifier) -> Self {
        self.modifier = modifier;
        self
    }

    pub fn with_name_repr(mut self, repr: impl Into<String>) -> Self {
        self.meta_mut().name_repr = Some(repr.into());
        self
    }

    pub fn with_location(mut self, location: NodeLocation) -> Self {
        self.meta_mut().location = Some(location);
        self
    }

    pub fn with_path(mut self, path: impl Into<String>) -> Self {
        self.meta_mut().path = Some(path.into());
        self
    }

    pub fn with_arg(mut self, arg: Value) -> Self {
        self.add_arg(arg);
        self
    }

    pub fn with_arg_repr(mut self, arg: Value, repr: Option<String>) -> Self {
        self.add_arg_with_repr(arg, repr);
        self
    }

    pub fn with_attr(mut self, key: impl Into<KdlStr>, value: Value) -> Self {
        self.set_attr(key, value);
        self
    }

    pub fn with_attr_repr(mut self, key: impl Into<KdlStr>, repr: impl Into<String>) -> Self {
        self.meta_mut().attr_reprs.insert(key.into(), repr.into());
        self
    }

    pub fn with_child(mut self, child: Node) -> Self {
        self.children.push(child);
        self
    }

    #[inline]
    pub fn add_arg(&mut self, value: Value) {
        self.args.push(value);
        if let Some(meta) = self.meta.as_deref_mut()
            && !meta.arg_reprs.is_empty()
        {
            meta.arg_reprs.push(None);
        }
    }

    pub fn add_arg_with_repr(&mut self, value: Value, repr: Option<String>) {
        let prev_len = self.args.len();
        self.args.push(value);
        if repr.is_some()
            || self
                .meta
                .as_deref()
                .is_some_and(|m| !m.arg_reprs.is_empty())
        {
            let meta = self.meta_mut();
            if meta.arg_reprs.len() < prev_len {
                meta.arg_reprs.resize(prev_len, None);
            }
            meta.arg_reprs.push(repr);
        }
    }

    pub fn insert_arg(&mut self, index: usize, value: Value) {
        self.insert_arg_with_repr(index, value, None);
    }

    pub fn insert_arg_with_repr(&mut self, index: usize, value: Value, repr: Option<String>) {
        let prev_len = self.args.len();
        let idx = index.min(prev_len);
        self.args.insert(idx, value);
        if repr.is_some()
            || self
                .meta
                .as_deref()
                .is_some_and(|m| !m.arg_reprs.is_empty())
        {
            let meta = self.meta_mut();
            if meta.arg_reprs.len() < prev_len {
                meta.arg_reprs.resize(prev_len, None);
            }
            meta.arg_reprs.insert(idx, repr);
        }
    }

    #[inline]
    pub fn add_child(&mut self, child: Node) {
        self.children.push(child);
    }

    #[doc(hidden)]
    #[inline]
    pub fn set_attr_static(&mut self, key: &'static str, value: Value) {
        if let Some(meta) = self.meta.as_deref_mut()
            && !meta.attr_value_reprs.is_empty()
            && let Some(reprs) = meta.attr_value_reprs.get_mut(key)
        {
            reprs.push(None);
        }
        self.attrs.push(KdlStr::from_str_slice(key), value);
    }

    #[inline]
    pub fn set_attr(&mut self, key: impl Into<KdlStr>, value: Value) {
        let key = key.into();
        if let Some(meta) = self.meta.as_deref_mut()
            && !meta.attr_value_reprs.is_empty()
            && let Some(reprs) = meta.attr_value_reprs.get_mut(key.as_str())
        {
            reprs.push(None);
        }
        self.attrs.push(key, value);
    }

    pub fn set_attr_with_repr(
        &mut self,
        key: impl Into<KdlStr>,
        value: Value,
        repr: Option<String>,
    ) {
        let key = key.into();
        let prev_len = self.attrs.count_key(key.as_str());
        self.attrs.push(key.clone(), value);
        if repr.is_some()
            || self
                .meta
                .as_deref()
                .is_some_and(|m| m.attr_value_reprs.contains_key(key.as_str()))
        {
            let meta = self.meta_mut();
            let reprs = meta
                .attr_value_reprs
                .entry(key)
                .or_insert_with(|| vec![None; prev_len]);
            reprs.push(repr);
        }
    }

    pub fn attr_value_repr(&self, key: &str, index: usize) -> Option<&str> {
        self.meta
            .as_deref()?
            .attr_value_reprs
            .get(key)
            .and_then(|reprs| reprs.get(index))
            .and_then(|repr| repr.as_deref())
    }

    #[inline]
    pub fn add_extra_attr(&mut self, key: impl Into<KdlStr>, value: Value) {
        self.extra_attrs.push(key.into(), value);
    }

    #[inline]
    pub fn extra_attrs(&self) -> &[(KdlStr, Value)] {
        self.extra_attrs.as_slice()
    }

    #[inline]
    pub fn add_flag(&mut self, flag: impl Into<KdlStr>) {
        self.flags.push(flag.into());
    }

    #[inline]
    pub fn flags(&self) -> &[KdlStr] {
        self.flags.as_slice()
    }

    pub fn set_attr_repr(&mut self, key: impl Into<KdlStr>, repr: impl Into<String>) {
        self.meta_mut().attr_reprs.insert(key.into(), repr.into());
    }

    #[inline]
    pub fn set_child(&mut self, child: Node) {
        self.children.push(child);
    }

    #[inline]
    pub fn args(&self) -> &[Value] {
        self.args.as_slice()
    }

    pub fn arg_repr(&self, index: usize) -> Option<&str> {
        self.meta
            .as_deref()?
            .arg_reprs
            .get(index)
            .and_then(|repr| repr.as_deref())
    }

    /// Return all modeled attributes in flat insertion order.
    #[inline]
    pub fn attrs(&self) -> &[(KdlStr, Value)] {
        self.attrs.as_slice()
    }

    /// Return attributes in the node's configured rendering order, grouping repeated
    /// keys together in insertion order (for `Declaration`) or sorted by key.
    pub fn ordered_attrs(&self) -> Vec<(&str, &Value)> {
        let slice = self.attrs.as_slice();
        if slice.is_empty() {
            return Vec::new();
        }
        if self.field_order == FieldOrder::Declaration {
            let mut out: Vec<(&str, &Value)> = Vec::with_capacity(slice.len());
            for (i, (key, _)) in slice.iter().enumerate() {
                let k = key.as_str();
                if slice[..i].iter().any(|(prev, _)| prev.as_str() == k) {
                    continue;
                }
                for (cand_k, cand_v) in &slice[i..] {
                    if cand_k.as_str() == k {
                        out.push((k, cand_v));
                    }
                }
            }
            out
        } else {
            let mut out: Vec<(&str, &Value)> =
                slice.iter().map(|(k, v)| (k.as_str(), v)).collect();
            out.sort_by(|a, b| a.0.cmp(b.0));
            out
        }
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

    pub(crate) fn set_bare_identifiers(&mut self, bare: bool) {
        self.bare_identifiers = bare;
    }

    pub fn name_repr(&self) -> Option<&str> {
        self.meta.as_deref()?.name_repr.as_deref()
    }

    pub fn clear_name_repr(&mut self) {
        if let Some(meta) = self.meta.as_deref_mut() {
            meta.name_repr = None;
        }
    }

    pub fn location(&self) -> Option<NodeLocation> {
        self.meta.as_deref()?.location.clone()
    }

    pub fn path(&self) -> Option<&str> {
        self.meta.as_deref()?.path.as_deref()
    }

    pub fn attr_repr(&self, key: &str) -> Option<&str> {
        self.meta
            .as_deref()?
            .attr_reprs
            .get(key)
            .map(String::as_str)
    }

    #[inline]
    pub fn children(&self) -> &[Node] {
        &self.children
    }

    /// Iterate all values assigned to attribute `key` in order.
    #[inline]
    pub fn attr_values<'a>(&'a self, key: &'a str) -> impl Iterator<Item = &'a Value> + 'a {
        self.attrs
            .as_slice()
            .iter()
            .filter_map(move |(k, v)| (k.as_str() == key).then_some(v))
    }

    /// Return whether any attribute with name `key` is present.
    #[inline]
    pub fn has_attr(&self, key: &str) -> bool {
        self.attrs.as_slice().iter().any(|(k, _)| k.as_str() == key)
    }

    #[inline]
    pub fn attr(&self, key: &str) -> Option<&Value> {
        self.attrs
            .as_slice()
            .iter()
            .find_map(|(k, v)| (k.as_str() == key).then_some(v))
    }

    #[inline]
    pub fn arg(&self, index: usize) -> Option<&Value> {
        self.args.as_slice().get(index)
    }

    pub fn child(&self, name: &str) -> Option<&Node> {
        self.children.iter().find(|c| c.name.as_str() == name)
    }

    pub fn children_named<'a>(&'a self, name: &'a str) -> impl Iterator<Item = &'a Node> + 'a {
        self.children
            .iter()
            .filter(move |c| c.name.as_str() == name)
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
        if let Some(meta) = copy.meta.as_deref_mut()
            && index < meta.arg_reprs.len()
        {
            meta.arg_reprs.remove(index);
        }
        copy
    }

    pub fn without_attr(&self, key: &str) -> Self {
        if !self.has_attr(key) {
            return self.clone();
        }
        let mut copy = self.clone();
        copy.attrs.retain_not_key(key);
        if let Some(meta) = copy.meta.as_deref_mut() {
            meta.attr_reprs.remove(key);
            meta.attr_value_reprs.remove(key);
        }
        copy
    }

    /// Remove all children with the provided name. Returns the number removed.
    pub fn remove_children_named(&mut self, name: &str) -> usize {
        let before = self.children.len();
        self.children.retain(|c| c.name.as_str() != name);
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

        let mut other_meta = other.meta.take();
        if let Some(om) = other_meta.as_deref_mut() {
            if let Some(nr) = om.name_repr.take() {
                self.meta_mut().name_repr = Some(nr);
            }
            if let Some(loc) = om.location.take() {
                self.meta_mut().location = Some(loc);
            }
            if let Some(p) = om.path.take() {
                self.meta_mut().path = Some(p);
            }
        }

        if matches!(policy, MergeModifierPolicy::Preserve) {
            self.modifier = Modifier::Inherit;
        }

        let prev_args_len = self.args.len();
        let added_args_len = other.args.len();
        self.args.extend_from(other.args);
        let other_arg_reprs = other_meta
            .as_deref_mut()
            .map(|m| std::mem::take(&mut m.arg_reprs))
            .unwrap_or_default();
        if !other_arg_reprs.is_empty()
            || self
                .meta
                .as_deref()
                .is_some_and(|m| !m.arg_reprs.is_empty())
        {
            let meta = self.meta_mut();
            if meta.arg_reprs.len() < prev_args_len {
                meta.arg_reprs.resize(prev_args_len, None);
            }
            if other_arg_reprs.is_empty() {
                meta.arg_reprs.resize(prev_args_len + added_args_len, None);
            } else {
                meta.arg_reprs.extend(other_arg_reprs);
            }
        }

        let mut other_attr_value_reprs = other_meta
            .as_deref_mut()
            .map(|m| std::mem::take(&mut m.attr_value_reprs))
            .unwrap_or_default();
        let other_attrs_vec = other.attrs.drain_into_vec();
        if !other_attrs_vec.is_empty() {
            let mut key_order: Vec<KdlStr> = Vec::new();
            for (k, _) in &other_attrs_vec {
                if !key_order.iter().any(|existing| existing == k) {
                    key_order.push(k.clone());
                }
            }
            let mut prev_counts: Vec<(KdlStr, usize)> = Vec::new();
            if !other_attr_value_reprs.is_empty()
                || self
                    .meta
                    .as_deref()
                    .is_some_and(|m| !m.attr_value_reprs.is_empty())
            {
                for k in &key_order {
                    prev_counts.push((k.clone(), self.attrs.count_key(k.as_str())));
                }
            }
            for (k, v) in other_attrs_vec {
                self.attrs.push(k, v);
            }
            if !prev_counts.is_empty() {
                for (k, prev_len) in prev_counts {
                    let new_total = self.attrs.count_key(k.as_str());
                    if let Some(other_reprs) = other_attr_value_reprs.remove(k.as_str()) {
                        let reprs = self
                            .meta_mut()
                            .attr_value_reprs
                            .entry(k)
                            .or_insert_with(|| vec![None; prev_len]);
                        reprs.extend(other_reprs);
                    } else if let Some(meta) = self.meta.as_deref_mut()
                        && let Some(reprs) = meta.attr_value_reprs.get_mut(k.as_str())
                    {
                        reprs.resize(new_total, None);
                    }
                }
            }
        }

        if let Some(om) = other_meta.as_deref_mut() {
            for (key, repr) in om.attr_reprs.drain() {
                self.meta_mut().attr_reprs.insert(key, repr);
            }
        }

        self.extra_attrs.extend_from(other.extra_attrs);
        self.flags.extend_from(other.flags);

        for child in other.children {
            self.merge_child_by_name_with(child, policy);
        }
    }

    /// Merge a child node by name, optionally preserving modifiers.
    pub fn merge_child_by_name_with(&mut self, mut child: Node, policy: MergeModifierPolicy) {
        match child.modifier {
            Modifier::Remove => {
                self.remove_children_named(child.name.as_str());
            }
            Modifier::Replace => {
                self.remove_children_named(child.name.as_str());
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
    pub(crate) fn overlay_child_by_name_with(
        &mut self,
        mut child: Node,
        policy: MergeModifierPolicy,
    ) {
        match child.modifier {
            Modifier::Remove => {
                self.remove_children_named(child.name.as_str());
            }
            Modifier::Replace => {
                self.remove_children_named(child.name.as_str());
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

        let mut other_meta = other.meta.take();
        if let Some(om) = other_meta.as_deref_mut() {
            if let Some(nr) = om.name_repr.take() {
                self.meta_mut().name_repr = Some(nr);
            }
            if let Some(loc) = om.location.take() {
                self.meta_mut().location = Some(loc);
            }
            if let Some(p) = om.path.take() {
                self.meta_mut().path = Some(p);
            }
        }
        if matches!(policy, MergeModifierPolicy::Preserve) {
            self.modifier = Modifier::Inherit;
        }

        if !other.args.is_empty() {
            self.args = other.args;
            let other_arg_reprs = other_meta
                .as_deref_mut()
                .map(|m| std::mem::take(&mut m.arg_reprs))
                .unwrap_or_default();
            if !other_arg_reprs.is_empty() {
                self.meta_mut().arg_reprs = other_arg_reprs;
            } else if let Some(meta) = self.meta.as_deref_mut() {
                meta.arg_reprs.clear();
            }
        }

        let mut other_attr_value_reprs = other_meta
            .as_deref_mut()
            .map(|m| std::mem::take(&mut m.attr_value_reprs))
            .unwrap_or_default();
        let other_attrs_vec = other.attrs.drain_into_vec();
        if !other_attrs_vec.is_empty() {
            for (k, _) in &other_attrs_vec {
                self.attrs.retain_not_key(k.as_str());
                if let Some(meta) = self.meta.as_deref_mut() {
                    meta.attr_value_reprs.remove(k.as_str());
                }
            }
            for (k, v) in other_attrs_vec {
                self.attrs.push(k, v);
            }
            for (k, reprs) in other_attr_value_reprs.drain() {
                self.meta_mut().attr_value_reprs.insert(k, reprs);
            }
        }
        if let Some(om) = other_meta.as_deref_mut() {
            for (key, repr) in om.attr_reprs.drain() {
                self.meta_mut().attr_reprs.insert(key, repr);
            }
        }
        if !other.extra_attrs.is_empty() {
            self.extra_attrs = other.extra_attrs;
        }
        if !other.flags.is_empty() {
            self.flags = other.flags;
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
