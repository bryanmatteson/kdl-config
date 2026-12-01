use std::fmt;
use std::num::NonZeroU32;
use std::str::FromStr;

use crate::schema::{KdlNodeSchema, KdlSchema, SchemaRef, SchemaRegistry, SchemaType, SchemaValue};
use crate::{
    DecodeContext, FromKdlValue, KdlConfigError, KdlDecode, KdlNode, KdlNodeExt, KdlRender,
    KdlUpdate, NodeRenderer, Placement, UpdateContext, Value, convert_value_checked,
};
use kdl::KdlValue;

/// Generic KDL-renderable scalar wrapper for map value nodes and other
/// node-valued scalar shapes.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash, PartialOrd, Ord)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[cfg_attr(feature = "serde", serde(transparent))]
pub struct Scalar<T> {
    pub value: T,
}

pub type ScalarString = Scalar<String>;
pub type ScalarBool = Scalar<bool>;
pub type ScalarI8 = Scalar<i8>;
pub type ScalarI16 = Scalar<i16>;
pub type ScalarI64 = Scalar<i64>;
pub type ScalarI128 = Scalar<i128>;
pub type ScalarI32 = Scalar<i32>;
pub type ScalarIsize = Scalar<isize>;
pub type ScalarU8 = Scalar<u8>;
pub type ScalarU16 = Scalar<u16>;
pub type ScalarU64 = Scalar<u64>;
pub type ScalarU32 = Scalar<u32>;
pub type ScalarUsize = Scalar<usize>;
pub type ScalarF64 = Scalar<f64>;
pub type ScalarF32 = Scalar<f32>;
pub type ScalarPathBuf = Scalar<std::path::PathBuf>;

impl<T> Scalar<T> {
    pub fn new(value: T) -> Self {
        Self { value }
    }

    pub fn into_inner(self) -> T {
        self.value
    }
}

impl ScalarString {
    pub fn as_str(&self) -> &str {
        self.value.as_str()
    }
}

impl<T> From<T> for Scalar<T> {
    fn from(value: T) -> Self {
        Self { value }
    }
}

impl From<&str> for ScalarString {
    fn from(value: &str) -> Self {
        Self {
            value: value.to_string(),
        }
    }
}

impl<T> std::ops::Deref for Scalar<T> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        &self.value
    }
}

impl<T> AsRef<T> for Scalar<T> {
    fn as_ref(&self) -> &T {
        &self.value
    }
}

impl AsRef<str> for ScalarString {
    fn as_ref(&self) -> &str {
        self.as_str()
    }
}

impl<T: fmt::Display> fmt::Display for Scalar<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.value.fmt(f)
    }
}

impl<T: FromKdlValue> FromKdlValue for Scalar<T> {
    const TYPE_NAME: &'static str = T::TYPE_NAME;

    fn from_value(value: &KdlValue) -> Option<Self> {
        T::from_value(value).map(Self::from)
    }

    #[inline]
    fn from_fast_str(s: &str) -> Option<Self> {
        T::from_fast_str(s).map(Self::from)
    }
}

impl<T: Into<Value>> From<Scalar<T>> for Value {
    fn from(value: Scalar<T>) -> Self {
        value.value.into()
    }
}

impl<T: KdlSchema> KdlSchema for Scalar<T> {
    fn schema_ref() -> SchemaRef {
        T::schema_ref()
    }

    fn register_definitions(registry: &mut SchemaRegistry) {
        T::register_definitions(registry);
    }
}

impl<T: FromKdlValue> KdlDecode for Scalar<T> {
    fn decode(node: &KdlNode, _ctx: &DecodeContext) -> Result<Self, KdlConfigError> {
        let struct_name = std::any::type_name::<Self>();
        let inline_value = node.args().last().copied();
        let value = node
            .iter_children()
            .find(|child| child.base_name() == "value")
            .and_then(|child| child.arg(0))
            .or({
                // If the node carries both map key and scalar payload as positional
                // args, the scalar payload is conventionally the last arg.
                inline_value
            })
            .or_else(|| node.iter_children().next().and_then(|child| child.arg(0)))
            .ok_or_else(|| {
                KdlConfigError::missing_required(struct_name, "value", "value", Placement::Value)
            })?;

        let parsed =
            convert_value_checked::<T>(value, struct_name, "value", "value", Placement::Value)?;
        Ok(Self { value: parsed })
    }
}

impl<T: Clone + Into<Value>> KdlRender for Scalar<T> {
    fn render<W: std::fmt::Write>(
        &self,
        w: &mut W,
        name: &str,
        _indent: usize,
    ) -> std::fmt::Result {
        let mut renderer = NodeRenderer::new(name, crate::Modifier::Inherit);
        renderer.positional(0, &self.value.clone().into());
        write!(w, "{}", renderer.render())
    }
}

impl<T: Clone + Into<Value>> KdlUpdate for Scalar<T> {
    fn update(&self, node: &mut KdlNode, _ctx: &UpdateContext) -> Result<(), KdlConfigError> {
        let value = self.value.clone().into();
        node.entries_mut().clear();
        node.entries_mut().push(crate::value_to_kdl_entry(&value));
        if let Some(children) = node.children_mut() {
            children.nodes_mut().clear();
        }
        Ok(())
    }
}

const KDL_STR_INLINE_CAP: usize = 22;

#[derive(Clone)]
enum KdlStrRepr {
    Inline {
        len: u8,
        buf: [u8; KDL_STR_INLINE_CAP],
    },
    Heap(Box<str>),
}

/// 24-byte inline-optimized UTF-8 string (same footprint as `String`).
///
/// Strings up to 22 UTF-8 bytes live completely inline with zero heap
/// allocations on construction, clone, or drop; longer strings spill to `Box<str>`.
#[derive(Clone)]
pub struct KdlStr(KdlStrRepr);

const _: () = assert!(std::mem::size_of::<KdlStr>() <= std::mem::size_of::<String>());

impl KdlStr {
    /// Construct an empty inline string without allocating.
    #[inline]
    pub const fn empty() -> Self {
        Self(KdlStrRepr::Inline {
            len: 0,
            buf: [0u8; KDL_STR_INLINE_CAP],
        })
    }

    /// Construct a `KdlStr` from any compatible string input.
    #[inline]
    pub fn new(value: impl Into<Self>) -> Self {
        value.into()
    }

    #[inline]
    pub fn from_str_slice(s: &str) -> Self {
        let bytes = s.as_bytes();
        if bytes.len() <= KDL_STR_INLINE_CAP {
            let mut buf = [0u8; KDL_STR_INLINE_CAP];
            buf[..bytes.len()].copy_from_slice(bytes);
            Self(KdlStrRepr::Inline {
                len: bytes.len() as u8,
                buf,
            })
        } else {
            Self(KdlStrRepr::Heap(Box::<str>::from(s)))
        }
    }

    #[inline]
    fn from_string(s: String) -> Self {
        if s.len() <= KDL_STR_INLINE_CAP {
            Self::from_str_slice(&s)
        } else {
            Self(KdlStrRepr::Heap(s.into_boxed_str()))
        }
    }

    #[inline]
    pub fn as_str(&self) -> &str {
        match &self.0 {
            KdlStrRepr::Inline { len, buf } => {
                let n = *len as usize;
                debug_assert!(n <= KDL_STR_INLINE_CAP);
                // SAFETY: `buf[..n]` is only ever populated from valid `&str` bytes.
                unsafe { std::str::from_utf8_unchecked(&buf[..n]) }
            }
            KdlStrRepr::Heap(s) => s,
        }
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.as_str().len()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.as_str().is_empty()
    }

    #[inline]
    pub fn into_string(self) -> String {
        match self.0 {
            KdlStrRepr::Inline { .. } => self.as_str().to_owned(),
            KdlStrRepr::Heap(s) => s.into_string(),
        }
    }
}

impl Default for KdlStr {
    #[inline]
    fn default() -> Self {
        Self::empty()
    }
}

impl fmt::Debug for KdlStr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(self.as_str(), f)
    }
}

impl fmt::Display for KdlStr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

impl std::ops::Deref for KdlStr {
    type Target = str;

    #[inline]
    fn deref(&self) -> &Self::Target {
        self.as_str()
    }
}

impl AsRef<str> for KdlStr {
    #[inline]
    fn as_ref(&self) -> &str {
        self.as_str()
    }
}

impl std::borrow::Borrow<str> for KdlStr {
    #[inline]
    fn borrow(&self) -> &str {
        self.as_str()
    }
}

impl PartialEq for KdlStr {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.as_str() == other.as_str()
    }
}

impl Eq for KdlStr {}

impl PartialEq<str> for KdlStr {
    #[inline]
    fn eq(&self, other: &str) -> bool {
        self.as_str() == other
    }
}

impl PartialEq<&str> for KdlStr {
    #[inline]
    fn eq(&self, other: &&str) -> bool {
        self.as_str() == *other
    }
}

impl PartialEq<String> for KdlStr {
    #[inline]
    fn eq(&self, other: &String) -> bool {
        self.as_str() == other.as_str()
    }
}

impl PartialEq<KdlStr> for &str {
    #[inline]
    fn eq(&self, other: &KdlStr) -> bool {
        *self == other.as_str()
    }
}

impl PartialEq<KdlStr> for String {
    #[inline]
    fn eq(&self, other: &KdlStr) -> bool {
        self.as_str() == other.as_str()
    }
}

impl PartialOrd for KdlStr {
    #[inline]
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for KdlStr {
    #[inline]
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.as_str().cmp(other.as_str())
    }
}

impl std::hash::Hash for KdlStr {
    #[inline]
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.as_str().hash(state);
    }
}

impl From<&str> for KdlStr {
    #[inline]
    fn from(s: &str) -> Self {
        Self::from_str_slice(s)
    }
}

impl From<String> for KdlStr {
    #[inline]
    fn from(s: String) -> Self {
        Self::from_string(s)
    }
}

impl From<&String> for KdlStr {
    #[inline]
    fn from(s: &String) -> Self {
        Self::from_str_slice(s.as_str())
    }
}

impl From<std::borrow::Cow<'_, str>> for KdlStr {
    #[inline]
    fn from(s: std::borrow::Cow<'_, str>) -> Self {
        match s {
            std::borrow::Cow::Borrowed(b) => Self::from_str_slice(b),
            std::borrow::Cow::Owned(o) => Self::from_string(o),
        }
    }
}

impl From<Box<str>> for KdlStr {
    #[inline]
    fn from(s: Box<str>) -> Self {
        if s.len() <= KDL_STR_INLINE_CAP {
            Self::from_str_slice(&s)
        } else {
            Self(KdlStrRepr::Heap(s))
        }
    }
}

impl From<KdlStr> for String {
    #[inline]
    fn from(s: KdlStr) -> Self {
        s.into_string()
    }
}

impl FromStr for KdlStr {
    type Err = std::convert::Infallible;

    #[inline]
    fn from_str(s: &str) -> Result<Self, Self::Err> {
        Ok(Self::from_str_slice(s))
    }
}

#[cfg(feature = "serde")]
impl serde::Serialize for KdlStr {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(self.as_str())
    }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for KdlStr {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        struct KdlStrVisitor;
        impl serde::de::Visitor<'_> for KdlStrVisitor {
            type Value = KdlStr;

            fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
                formatter.write_str("a string")
            }

            fn visit_str<E: serde::de::Error>(self, value: &str) -> Result<Self::Value, E> {
                Ok(KdlStr::from_str_slice(value))
            }

            fn visit_string<E: serde::de::Error>(self, value: String) -> Result<Self::Value, E> {
                Ok(KdlStr::from_string(value))
            }
        }
        deserializer.deserialize_str(KdlStrVisitor)
    }
}

/// A validated KDL identifier that renders without quotation marks.
///
/// Unlike [`String`], this type always uses bare identifier syntax when
/// rendered as a positional value, attribute, or scalar child value.
#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[cfg_attr(feature = "serde", serde(transparent))]
pub struct Identifier(KdlStr);

/// Returned when a string cannot be represented as a bare KDL identifier.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IdentifierError {
    value: String,
}

impl IdentifierError {
    fn new(value: String) -> Self {
        Self { value }
    }

    pub(crate) fn from_rejected(value: String) -> Self {
        Self { value }
    }

    /// Return the rejected string.
    pub fn into_inner(self) -> String {
        self.value
    }
}

impl fmt::Display for IdentifierError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "'{}' is not a valid bare KDL identifier", self.value)
    }
}

impl std::error::Error for IdentifierError {}

impl Identifier {
    /// Construct an identifier, rejecting strings that would require quotes.
    #[inline]
    pub fn new(value: impl Into<KdlStr>) -> Result<Self, IdentifierError> {
        let value = value.into();
        if is_valid_bare_identifier(value.as_str()) {
            Ok(Self(value))
        } else {
            Err(IdentifierError::new(value.into_string()))
        }
    }

    #[inline]
    fn from_validated_str(value: &str) -> Result<Self, IdentifierError> {
        if is_valid_bare_identifier(value) {
            Ok(Self(KdlStr::from_str_slice(value)))
        } else {
            Err(IdentifierError::new(value.to_owned()))
        }
    }

    /// Borrow the identifier text.
    #[inline]
    pub fn as_str(&self) -> &str {
        self.0.as_str()
    }

    /// Consume the newtype and return its identifier text.
    pub fn into_inner(self) -> String {
        self.0.into_string()
    }
}

impl fmt::Display for Identifier {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

impl FromStr for Identifier {
    type Err = IdentifierError;

    fn from_str(value: &str) -> Result<Self, Self::Err> {
        Self::from_validated_str(value)
    }
}

impl TryFrom<String> for Identifier {
    type Error = IdentifierError;

    fn try_from(value: String) -> Result<Self, Self::Error> {
        Self::new(value)
    }
}

impl TryFrom<&str> for Identifier {
    type Error = IdentifierError;

    fn try_from(value: &str) -> Result<Self, Self::Error> {
        Self::from_validated_str(value)
    }
}

impl AsRef<str> for Identifier {
    fn as_ref(&self) -> &str {
        self.as_str()
    }
}

impl std::ops::Deref for Identifier {
    type Target = str;

    fn deref(&self) -> &Self::Target {
        self.as_str()
    }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for Identifier {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        struct IdentVisitor;
        impl serde::de::Visitor<'_> for IdentVisitor {
            type Value = Identifier;

            fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
                formatter.write_str("a bare KDL identifier string")
            }

            fn visit_str<E: serde::de::Error>(self, value: &str) -> Result<Self::Value, E> {
                Identifier::from_validated_str(value).map_err(E::custom)
            }

            fn visit_string<E: serde::de::Error>(self, value: String) -> Result<Self::Value, E> {
                Identifier::new(value).map_err(E::custom)
            }
        }
        deserializer.deserialize_str(IdentVisitor)
    }
}

impl FromKdlValue for Identifier {
    const TYPE_NAME: &'static str = "identifier";

    #[inline]
    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::String(value) => Self::from_fast_str(value),
            _ => None,
        }
    }

    #[inline]
    fn from_fast_str(s: &str) -> Option<Self> {
        if is_valid_bare_identifier(s) {
            Some(Self(KdlStr::from_str_slice(s)))
        } else {
            None
        }
    }
}

impl From<Identifier> for Value {
    fn from(value: Identifier) -> Self {
        Value::Identifier(value)
    }
}

impl From<&Identifier> for Value {
    fn from(value: &Identifier) -> Self {
        Value::Identifier(value.clone())
    }
}

impl KdlSchema for Identifier {
    fn schema_ref() -> SchemaRef {
        SchemaRef::Inline(KdlNodeSchema {
            values: vec![SchemaValue {
                ty: SchemaType::String,
                required: true,
                description: Some("bare KDL identifier".to_string()),
                enum_values: None,
                validations: vec![],
            }],
            ..Default::default()
        })
    }

    fn register_definitions(registry: &mut SchemaRegistry) {
        <String as KdlSchema>::register_definitions(registry);
    }
}

impl KdlRender for Identifier {
    fn render<W: std::fmt::Write>(
        &self,
        w: &mut W,
        name: &str,
        _indent: usize,
    ) -> std::fmt::Result {
        let mut renderer = NodeRenderer::new(name, crate::Modifier::Inherit);
        renderer.positional(0, &Value::from(self));
        write!(w, "{}", renderer.render())
    }
}

impl KdlDecode for Identifier {
    fn decode(node: &KdlNode, _ctx: &DecodeContext) -> Result<Self, KdlConfigError> {
        let value = node.arg(0).ok_or_else(|| {
            KdlConfigError::missing_required(
                "Identifier",
                "value",
                "value",
                Placement::AttrPositional,
            )
        })?;
        convert_value_checked::<Self>(
            value,
            "Identifier",
            "identifier",
            "identifier",
            Placement::Value,
        )
    }
}

impl KdlUpdate for Identifier {
    fn update(&self, node: &mut KdlNode, _ctx: &UpdateContext) -> Result<(), KdlConfigError> {
        node.entries_mut().clear();
        node.entries_mut()
            .push(crate::value_to_kdl_entry(&Value::from(self)));
        if let Some(children) = node.children_mut() {
            children.nodes_mut().clear();
        }
        Ok(())
    }
}

/// A string that renders as a bare KDL identifier when possible.
///
/// Values that are not legal bare identifiers are preserved and rendered as
/// quoted strings. Decoding accepts either representation.
#[derive(Debug, Clone, Default, PartialEq, Eq, Hash, PartialOrd, Ord)]
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[cfg_attr(feature = "serde", serde(transparent))]
pub struct LenientIdentifier(KdlStr);

impl LenientIdentifier {
    /// Construct a value without restricting its contents.
    #[inline]
    pub fn new(value: impl Into<KdlStr>) -> Self {
        Self(value.into())
    }

    /// Borrow the underlying text.
    #[inline]
    pub fn as_str(&self) -> &str {
        self.0.as_str()
    }

    /// Return whether this value can be rendered without quotation marks.
    #[inline]
    pub fn is_bare(&self) -> bool {
        is_valid_bare_identifier(self.as_str())
    }

    #[doc(hidden)]
    #[inline]
    pub fn is_bare_str(value: &str) -> bool {
        is_valid_bare_identifier(value)
    }

    /// Consume the newtype and return its text.
    pub fn into_inner(self) -> String {
        self.0.into_string()
    }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for LenientIdentifier {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        Ok(LenientIdentifier(KdlStr::deserialize(deserializer)?))
    }
}

impl fmt::Display for LenientIdentifier {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

impl FromStr for LenientIdentifier {
    type Err = std::convert::Infallible;

    fn from_str(value: &str) -> Result<Self, Self::Err> {
        Ok(Self(KdlStr::from_str_slice(value)))
    }
}

impl From<String> for LenientIdentifier {
    fn from(value: String) -> Self {
        Self(KdlStr::from(value))
    }
}

impl From<&str> for LenientIdentifier {
    fn from(value: &str) -> Self {
        Self(KdlStr::from_str_slice(value))
    }
}

impl AsRef<str> for LenientIdentifier {
    #[inline]
    fn as_ref(&self) -> &str {
        self.as_str()
    }
}

impl std::ops::Deref for LenientIdentifier {
    type Target = str;

    #[inline]
    fn deref(&self) -> &Self::Target {
        self.as_str()
    }
}

impl FromKdlValue for LenientIdentifier {
    const TYPE_NAME: &'static str = "identifier-like string";

    #[inline]
    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::String(value) => Some(Self(KdlStr::from_str_slice(value))),
            _ => None,
        }
    }

    #[inline]
    fn from_fast_str(s: &str) -> Option<Self> {
        Some(Self(KdlStr::from_str_slice(s)))
    }
}

impl From<LenientIdentifier> for Value {
    fn from(value: LenientIdentifier) -> Self {
        Value::LenientIdentifier(value)
    }
}

impl From<&LenientIdentifier> for Value {
    fn from(value: &LenientIdentifier) -> Self {
        Value::LenientIdentifier(value.clone())
    }
}

impl KdlSchema for LenientIdentifier {
    fn schema_ref() -> SchemaRef {
        SchemaRef::Inline(KdlNodeSchema {
            values: vec![SchemaValue {
                ty: SchemaType::String,
                required: true,
                description: Some(
                    "string rendered as a bare KDL identifier when legal".to_string(),
                ),
                enum_values: None,
                validations: vec![],
            }],
            ..Default::default()
        })
    }

    fn register_definitions(registry: &mut SchemaRegistry) {
        <String as KdlSchema>::register_definitions(registry);
    }
}

impl KdlRender for LenientIdentifier {
    fn render<W: std::fmt::Write>(
        &self,
        w: &mut W,
        name: &str,
        _indent: usize,
    ) -> std::fmt::Result {
        let mut renderer = NodeRenderer::new(name, crate::Modifier::Inherit);
        renderer.positional(0, &Value::from(self));
        write!(w, "{}", renderer.render())
    }
}

impl KdlDecode for LenientIdentifier {
    fn decode(node: &KdlNode, _ctx: &DecodeContext) -> Result<Self, KdlConfigError> {
        let value = node.arg(0).ok_or_else(|| {
            KdlConfigError::missing_required(
                "LenientIdentifier",
                "value",
                "value",
                Placement::AttrPositional,
            )
        })?;
        convert_value_checked::<Self>(
            value,
            "LenientIdentifier",
            "value",
            "value",
            Placement::Value,
        )
    }
}

impl KdlUpdate for LenientIdentifier {
    fn update(&self, node: &mut KdlNode, _ctx: &UpdateContext) -> Result<(), KdlConfigError> {
        node.entries_mut().clear();
        node.entries_mut()
            .push(crate::value_to_kdl_entry(&Value::from(self)));
        if let Some(children) = node.children_mut() {
            children.nodes_mut().clear();
        }
        Ok(())
    }
}

pub(crate) fn is_valid_bare_identifier(value: &str) -> bool {
    let bytes = value.as_bytes();
    if bytes.is_empty() {
        return false;
    }

    // Fast ASCII path matching KDL v2 identifier-string grammar; fall back to
    // `kdl::KdlIdentifier::parse` for any non-ASCII scalar so Unicode rules stay
    // 100% identical to `kdl`.
    let mut all_ascii = true;
    for &b in bytes {
        if b >= 0x7f {
            all_ascii = false;
            break;
        }
        if b <= b' '
            || matches!(
                b,
                b'\\' | b'/' | b'(' | b')' | b'{' | b'}' | b';' | b'[' | b']' | b'"' | b'=' | b'#'
            )
        {
            return false;
        }
    }

    if all_ascii && !matches!(value, "true" | "false" | "null" | "inf" | "-inf" | "nan") {
        let starts_numeric = bytes[0].is_ascii_digit()
            || (matches!(bytes[0], b'+' | b'-')
                && (bytes.get(1).is_some_and(u8::is_ascii_digit)
                    || (bytes.get(1) == Some(&b'.')
                        && bytes.get(2).is_some_and(u8::is_ascii_digit))))
            || (bytes[0] == b'.' && bytes.get(1).is_some_and(u8::is_ascii_digit));
        return !starts_numeric;
    }

    value
        .parse::<kdl::KdlIdentifier>()
        .is_ok_and(|identifier| identifier.value() == value && identifier.repr() == Some(value))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[cfg_attr(feature = "serde", serde(transparent))]
pub struct Duration(std::time::Duration);

#[derive(Debug, Clone, PartialEq, Eq)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub struct DurationParseError {
    input: String,
    reason: &'static str,
}

impl DurationParseError {
    fn new(input: impl Into<String>, reason: &'static str) -> Self {
        Self {
            input: input.into(),
            reason,
        }
    }
}

impl fmt::Display for DurationParseError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "invalid duration '{}' ({})", self.input, self.reason)
    }
}

impl std::error::Error for DurationParseError {}

impl Duration {
    pub fn from_millis(millis: u64) -> Self {
        Self(std::time::Duration::from_millis(millis))
    }

    pub fn from_secs(secs: u64) -> Self {
        Self(std::time::Duration::from_secs(secs))
    }

    pub fn from_minutes(minutes: u64) -> Option<Self> {
        minutes
            .checked_mul(60)
            .map(|secs| Self(std::time::Duration::from_secs(secs)))
    }

    pub fn from_hours(hours: u64) -> Option<Self> {
        hours
            .checked_mul(60 * 60)
            .map(|secs| Self(std::time::Duration::from_secs(secs)))
    }

    pub fn from_days(days: u64) -> Option<Self> {
        days.checked_mul(24 * 60 * 60)
            .map(|secs| Self(std::time::Duration::from_secs(secs)))
    }

    pub fn as_std(&self) -> std::time::Duration {
        self.0
    }

    pub fn as_millis(&self) -> u128 {
        self.0.as_millis()
    }

    pub fn parse(input: &str) -> Result<Self, DurationParseError> {
        let raw = input.trim();
        if raw.is_empty() {
            return Err(DurationParseError::new(input, "empty value"));
        }

        let (num, unit) = if let Some(stripped) = raw.strip_suffix("ms") {
            (stripped, DurationUnit::Millis)
        } else if let Some(stripped) = raw.strip_suffix('s') {
            (stripped, DurationUnit::Seconds)
        } else if let Some(stripped) = raw.strip_suffix('m') {
            (stripped, DurationUnit::Minutes)
        } else if let Some(stripped) = raw.strip_suffix('h') {
            (stripped, DurationUnit::Hours)
        } else if let Some(stripped) = raw.strip_suffix('d') {
            (stripped, DurationUnit::Days)
        } else {
            (raw, DurationUnit::Millis)
        };

        let value: u64 = num
            .trim()
            .parse()
            .map_err(|_| DurationParseError::new(input, "invalid number"))?;

        let duration = match unit {
            DurationUnit::Millis => std::time::Duration::from_millis(value),
            DurationUnit::Seconds => std::time::Duration::from_secs(value),
            DurationUnit::Minutes => value
                .checked_mul(60)
                .map(std::time::Duration::from_secs)
                .ok_or_else(|| DurationParseError::new(input, "overflow"))?,
            DurationUnit::Hours => value
                .checked_mul(60 * 60)
                .map(std::time::Duration::from_secs)
                .ok_or_else(|| DurationParseError::new(input, "overflow"))?,
            DurationUnit::Days => value
                .checked_mul(24 * 60 * 60)
                .map(std::time::Duration::from_secs)
                .ok_or_else(|| DurationParseError::new(input, "overflow"))?,
        };

        Ok(Self(duration))
    }
}

impl From<std::time::Duration> for Duration {
    fn from(duration: std::time::Duration) -> Self {
        Self(duration)
    }
}

impl From<Duration> for std::time::Duration {
    fn from(duration: Duration) -> Self {
        duration.0
    }
}

impl FromStr for Duration {
    type Err = DurationParseError;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        Self::parse(s)
    }
}

impl fmt::Display for Duration {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let total_ms = self.0.as_millis();

        const MS_PER_SEC: u128 = 1_000;
        const MS_PER_MIN: u128 = 60 * MS_PER_SEC;
        const MS_PER_HOUR: u128 = 60 * MS_PER_MIN;
        const MS_PER_DAY: u128 = 24 * MS_PER_HOUR;

        if total_ms == 0 {
            write!(f, "0ms")
        } else if total_ms.is_multiple_of(MS_PER_DAY) {
            write!(f, "{}d", total_ms / MS_PER_DAY)
        } else if total_ms.is_multiple_of(MS_PER_HOUR) {
            write!(f, "{}h", total_ms / MS_PER_HOUR)
        } else if total_ms.is_multiple_of(MS_PER_MIN) {
            write!(f, "{}m", total_ms / MS_PER_MIN)
        } else if total_ms.is_multiple_of(MS_PER_SEC) {
            write!(f, "{}s", total_ms / MS_PER_SEC)
        } else {
            write!(f, "{}ms", total_ms)
        }
    }
}

impl FromKdlValue for Duration {
    const TYPE_NAME: &'static str = "duration";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::String(s) => s.parse().ok(),
            KdlValue::Integer(n) => (*n)
                .try_into()
                .ok()
                .map(|millis: u64| Self(std::time::Duration::from_millis(millis))),
            KdlValue::Float(f) => duration_from_millis_f64(*f).map(Self),
            _ => None,
        }
    }

    #[inline]
    fn from_fast_str(s: &str) -> Option<Self> {
        s.parse().ok()
    }
}

impl From<Duration> for Value {
    fn from(value: Duration) -> Self {
        Value::String(KdlStr::from(value.to_string()))
    }
}

impl KdlSchema for Duration {
    fn schema_ref() -> SchemaRef {
        SchemaRef::Inline(KdlNodeSchema {
            values: vec![SchemaValue {
                ty: SchemaType::AnyOf(vec![
                    SchemaType::Integer,
                    SchemaType::Float,
                    SchemaType::String,
                ]),
                required: true,
                description: Some(
                    "milliseconds (integer/float) or duration string (e.g. \"5m\")".to_string(),
                ),
                enum_values: None,
                validations: vec![],
            }],
            ..Default::default()
        })
    }

    fn register_definitions(registry: &mut SchemaRegistry) {
        let _ = registry;
    }
}

impl KdlRender for Duration {
    fn render<W: std::fmt::Write>(
        &self,
        w: &mut W,
        name: &str,
        _indent: usize,
    ) -> std::fmt::Result {
        let mut renderer = NodeRenderer::new(name, crate::Modifier::Inherit);
        renderer.positional(0, &Value::from(*self));
        write!(w, "{}", renderer.render())
    }
}

impl KdlDecode for Duration {
    fn decode(node: &KdlNode, _ctx: &DecodeContext) -> Result<Self, KdlConfigError> {
        let null_value = KdlValue::Null;
        let value = node
            .arg(0)
            .or_else(|| node.iter_children().next().and_then(|child| child.arg(0)))
            .unwrap_or(&null_value);
        convert_value_checked::<Duration>(
            value,
            "Duration",
            "duration",
            "duration",
            Placement::Value,
        )
    }
}

#[derive(Debug, Clone, Copy, PartialEq, PartialOrd)]
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[cfg_attr(feature = "serde", serde(transparent))]
pub struct Weight(f64);

#[derive(Debug, Clone, Copy, PartialEq)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub struct WeightError {
    value: f64,
}

impl WeightError {
    fn new(value: f64) -> Self {
        Self { value }
    }
}

impl fmt::Display for WeightError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "weight must be between 0.0 and 1.0 inclusive (got {})",
            self.value
        )
    }
}

impl std::error::Error for WeightError {}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for Weight {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let value = <f64 as serde::Deserialize>::deserialize(deserializer)?;
        Self::new(value).map_err(serde::de::Error::custom)
    }
}

impl Weight {
    pub fn new(value: f64) -> Result<Self, WeightError> {
        if value.is_finite() && (0.0..=1.0).contains(&value) {
            Ok(Self(value))
        } else {
            Err(WeightError::new(value))
        }
    }

    pub fn get(self) -> f64 {
        self.0
    }

    pub fn parse(s: &str) -> Result<Self, WeightError> {
        let raw = s.parse::<f64>().map_err(|_| WeightError::new(f64::NAN))?;
        Self::new(raw)
    }

    pub fn as_f32(self) -> f32 {
        self.0 as f32
    }
}

impl TryFrom<f64> for Weight {
    type Error = WeightError;

    fn try_from(value: f64) -> Result<Self, Self::Error> {
        Self::new(value)
    }
}

impl From<Weight> for f64 {
    fn from(value: Weight) -> Self {
        value.0
    }
}

impl FromKdlValue for Weight {
    const TYPE_NAME: &'static str = "weight";

    fn from_value(value: &KdlValue) -> Option<Self> {
        let raw = match value {
            KdlValue::Float(f) => *f,
            KdlValue::Integer(n) => *n as f64,
            _ => return None,
        };

        Weight::new(raw).ok()
    }
}

impl From<Weight> for Value {
    fn from(value: Weight) -> Self {
        Value::Float(value.0)
    }
}

impl KdlSchema for Weight {
    fn schema_ref() -> SchemaRef {
        <f64 as KdlSchema>::schema_ref()
    }

    fn register_definitions(registry: &mut SchemaRegistry) {
        <f64 as KdlSchema>::register_definitions(registry);
    }
}

impl KdlRender for Weight {
    fn render<W: std::fmt::Write>(
        &self,
        w: &mut W,
        name: &str,
        _indent: usize,
    ) -> std::fmt::Result {
        let mut renderer = NodeRenderer::new(name, crate::Modifier::Inherit);
        renderer.positional(0, &Value::from(*self));
        write!(w, "{}", renderer.render())
    }
}

impl KdlDecode for Weight {
    fn decode(node: &KdlNode, _ctx: &DecodeContext) -> Result<Self, KdlConfigError> {
        let null_value = KdlValue::Null;
        let value = node
            .arg(0)
            .or_else(|| node.iter_children().next().and_then(|child| child.arg(0)))
            .unwrap_or(&null_value);
        convert_value_checked::<Weight>(value, "Weight", "weight", "weight", Placement::Value)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum DurationUnit {
    Millis,
    Seconds,
    Minutes,
    Hours,
    Days,
}

fn duration_from_millis_f64(millis: f64) -> Option<std::time::Duration> {
    if !millis.is_finite() || millis < 0.0 {
        return None;
    }
    let truncated = millis.trunc();
    if truncated > u64::MAX as f64 {
        return None;
    }
    Some(std::time::Duration::from_millis(truncated as u64))
}

// ============================================================================
// PositiveCount (NonZeroU32 wrapper)
// ============================================================================

/// A positive count guaranteed to be at least 1.
///
/// Uses `NonZeroU32` internally for niche optimization (`Option<PositiveCount>`
/// has the same size as PositiveCount).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[cfg_attr(feature = "serde", serde(transparent))]
pub struct PositiveCount(NonZeroU32);

impl PositiveCount {
    /// The minimum value (1).
    pub const ONE: Self = Self(NonZeroU32::new(1).unwrap());

    /// Create a new positive count, returning `None` if zero.
    #[inline]
    pub const fn new(value: u32) -> Option<Self> {
        match NonZeroU32::new(value) {
            Some(nz) => Some(Self(nz)),
            None => None,
        }
    }

    /// Create a positive count without validation.
    ///
    /// # Safety
    /// The value must be non-zero.
    #[inline]
    pub const unsafe fn new_unchecked(value: u32) -> Self {
        // SAFETY: Caller guarantees value is non-zero
        Self(unsafe { NonZeroU32::new_unchecked(value) })
    }

    /// Get the inner u32 value.
    #[inline]
    pub const fn get(self) -> u32 {
        self.0.get()
    }

    /// Convert to usize.
    #[inline]
    pub const fn as_usize(self) -> usize {
        self.0.get() as usize
    }

    /// Saturating add.
    #[inline]
    pub fn saturating_add(self, rhs: u32) -> Self {
        Self(self.0.saturating_add(rhs))
    }

    /// Checked multiply.
    #[inline]
    pub fn checked_mul(self, rhs: u32) -> Option<Self> {
        self.0.checked_mul(NonZeroU32::new(rhs)?).map(Self)
    }
}

impl Default for PositiveCount {
    #[inline]
    fn default() -> Self {
        Self::ONE
    }
}

impl fmt::Display for PositiveCount {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)
    }
}

impl TryFrom<u32> for PositiveCount {
    type Error = &'static str;

    fn try_from(value: u32) -> Result<Self, Self::Error> {
        Self::new(value).ok_or("count must be positive (non-zero)")
    }
}

impl TryFrom<usize> for PositiveCount {
    type Error = &'static str;

    fn try_from(value: usize) -> Result<Self, Self::Error> {
        if value == 0 {
            Err("count must be positive (non-zero)")
        } else if value > u32::MAX as usize {
            Err("count too large for u32")
        } else {
            Ok(Self(NonZeroU32::new(value as u32).unwrap()))
        }
    }
}

impl KdlDecode for PositiveCount {
    fn decode(node: &KdlNode, _ctx: &DecodeContext) -> Result<Self, KdlConfigError> {
        let value = node.arg(0).ok_or_else(|| {
            KdlConfigError::missing_required(
                "PositiveCount",
                "value",
                "value",
                Placement::AttrPositional,
            )
        })?;
        <Self as FromKdlValue>::from_value(value)
            .ok_or_else(|| KdlConfigError::custom("PositiveCount", "count must be positive"))
    }
}

impl KdlRender for PositiveCount {
    fn render<W: std::fmt::Write>(
        &self,
        w: &mut W,
        name: &str,
        _indent: usize,
    ) -> std::fmt::Result {
        let mut renderer = NodeRenderer::new(name, crate::Modifier::Inherit);
        renderer.positional(0, &Value::Int(self.get() as i128));
        write!(w, "{}", renderer.render())
    }
}

impl KdlSchema for PositiveCount {
    fn schema_ref() -> SchemaRef {
        <u32 as KdlSchema>::schema_ref()
    }

    fn register_definitions(registry: &mut SchemaRegistry) {
        <u32 as KdlSchema>::register_definitions(registry);
    }
}

impl FromKdlValue for PositiveCount {
    const TYPE_NAME: &'static str = "integer";
    fn from_value(value: &KdlValue) -> Option<Self> {
        u32::from_value(value).and_then(Self::new)
    }
}

impl From<PositiveCount> for Value {
    fn from(v: PositiveCount) -> Self {
        Value::Int(v.get() as i128)
    }
}

#[cfg(test)]
mod tests {
    use super::{Duration, Identifier, PositiveCount, ScalarI64, ScalarString, Weight};
    use crate::FromKdlValue;
    use crate::KdlValue;

    #[test]
    fn duration_parses_units() {
        let d = Duration::parse("100ms").unwrap();
        assert_eq!(d.as_millis(), 100);

        let d = Duration::parse("20s").unwrap();
        assert_eq!(d.as_millis(), 20_000);

        let d = Duration::parse("5m").unwrap();
        assert_eq!(d.as_millis(), 300_000);

        let d = Duration::parse("24h").unwrap();
        assert_eq!(d.as_millis(), 86_400_000);

        let d = Duration::parse("1d").unwrap();
        assert_eq!(d.as_millis(), 86_400_000);

        let d = Duration::parse("500").unwrap();
        assert_eq!(d.as_millis(), 500);
    }

    #[test]
    fn zero_duration_displays_as_milliseconds() {
        assert_eq!(Duration::from_millis(0).to_string(), "0ms");
    }

    #[test]
    fn identifier_enforces_bare_syntax() {
        let identifier = Identifier::new("alpha-beta_1").unwrap();
        assert_eq!(identifier.as_str(), "alpha-beta_1");
        assert!(Identifier::new("über").is_ok());
        assert!(Identifier::new("+target").is_ok());
        assert!(Identifier::new(".profile").is_ok());
        assert!(Identifier::new("").is_err());
        assert!(Identifier::new("two words").is_err());
        assert!(Identifier::new("1st").is_err());
        assert!(Identifier::new("true").is_err());
    }

    #[cfg(feature = "serde")]
    #[test]
    fn identifier_deserialization_preserves_bare_syntax() {
        use serde::Deserialize;

        let valid = Identifier::deserialize(serde::de::value::StringDeserializer::<
            serde::de::value::Error,
        >::new("alpha-beta".to_string()))
        .unwrap();
        assert_eq!(valid.as_str(), "alpha-beta");

        let invalid = Identifier::deserialize(serde::de::value::StringDeserializer::<
            serde::de::value::Error,
        >::new("two words".to_string()));
        assert!(invalid.is_err());
    }

    #[cfg(feature = "serde")]
    #[test]
    fn weight_deserialization_preserves_bounds() {
        use serde::Deserialize;

        let valid = Weight::deserialize(
            serde::de::value::F64Deserializer::<serde::de::value::Error>::new(0.5),
        )
        .unwrap();
        assert_eq!(valid.get(), 0.5);

        let invalid = Weight::deserialize(serde::de::value::F64Deserializer::<
            serde::de::value::Error,
        >::new(2.0));
        assert!(invalid.is_err());
    }

    #[test]
    fn duration_rejects_invalid() {
        assert!(Duration::parse("").is_err());
        assert!(Duration::parse("ms").is_err());
    }

    #[test]
    fn duration_from_kdl_value() {
        let val = KdlValue::String("5m".to_string());
        let parsed = Duration::from_value(&val).unwrap();
        assert_eq!(parsed.as_millis(), 300_000);

        let val = KdlValue::Integer(250);
        let parsed = Duration::from_value(&val).unwrap();
        assert_eq!(parsed.as_millis(), 250);

        let val = KdlValue::Float(2.5);
        let parsed = Duration::from_value(&val).unwrap();
        assert_eq!(parsed.as_millis(), 2);
    }

    #[test]
    fn weight_bounds() {
        assert!(Weight::new(0.0).is_ok());
        assert!(Weight::new(1.0).is_ok());
        assert!(Weight::new(-0.1).is_err());
        assert!(Weight::new(1.1).is_err());
    }

    #[test]
    fn positive_count_from_kdl_value() {
        let val = KdlValue::Integer(1);
        let parsed = PositiveCount::from_value(&val).unwrap();
        assert_eq!(parsed.get(), 1);

        let val = KdlValue::Integer(0);
        assert!(PositiveCount::from_value(&val).is_none());
    }

    #[test]
    fn scalar_decode_from_inline_value() {
        let parsed: ScalarString = crate::parse_str(r#"item "alpha""#).unwrap();
        assert_eq!(parsed.value, "alpha");

        let parsed: ScalarI64 = crate::parse_str("item 42").unwrap();
        assert_eq!(parsed.value, 42);

        let parsed: ScalarString = crate::parse_str(r#"item "key" "payload""#).unwrap();
        assert_eq!(parsed.value, "payload");
    }

    #[test]
    fn scalar_decode_from_value_child() {
        let parsed: ScalarString = crate::parse_str(
            r#"
item {
  value "beta"
}
"#,
        )
        .unwrap();
        assert_eq!(parsed.value, "beta");
    }

    #[test]
    fn scalar_render_as_single_positional_value() {
        let rendered = crate::to_kdl(&ScalarString::from("hello"), "item");
        assert_eq!(rendered.trim(), r#"item "hello""#);
    }

    #[test]
    fn bare_identifier_fast_path_matches_kdl_parser() {
        let kdl_check = |value: &str| {
            value
                .parse::<kdl::KdlIdentifier>()
                .is_ok_and(|id| id.value() == value && id.repr() == Some(value))
        };

        for b in 0u8..128u8 {
            let s = String::from(b as char);
            assert_eq!(
                super::is_valid_bare_identifier(&s),
                kdl_check(&s),
                "mismatch for single ASCII byte 0x{b:02x} ({s:?})"
            );
            let prefixed = format!("a{}", b as char);
            assert_eq!(
                super::is_valid_bare_identifier(&prefixed),
                kdl_check(&prefixed),
                "mismatch for prefixed ASCII byte 0x{b:02x} ({prefixed:?})"
            );
        }

        for sample in [
            "", "+", "-", ".", "+a", "-a", ".a", "+.a", "-.a", "+0", "-0", ".0", "+.0", "-.0",
            "0a", "true", "false", "null", "inf", "-inf", "nan", "True", "a,b", "foo-bar_1",
            "$subject.hostname", "foreach!", "café",
        ] {
            assert_eq!(
                super::is_valid_bare_identifier(sample),
                kdl_check(sample),
                "mismatch for sample {sample:?}"
            );
        }
    }
}
