use crate::error::{KdlConfigError, Placement};
use kdl::KdlValue;
use std::path::PathBuf;

pub trait FromKdlValue: Sized {
    const TYPE_NAME: &'static str;
    fn from_value(value: &KdlValue) -> Option<Self>;

    /// Zero-copy string conversion used by the fast arena decoder.
    #[doc(hidden)]
    #[inline]
    fn from_fast_str(s: &str) -> Option<Self> {
        Self::from_value(&KdlValue::String(s.to_owned()))
    }
}

fn kdl_value_type_name(value: &KdlValue) -> &'static str {
    match value {
        KdlValue::Null => "null",
        KdlValue::Bool(_) => "bool",
        KdlValue::Integer(_) => "int",
        KdlValue::Float(_) => "float",
        KdlValue::String(_) => "string",
    }
}

/// Context for converting a KDL value into a typed field.
#[derive(Debug, Clone, Copy)]
pub struct ConvertContext<'a> {
    pub struct_name: &'a str,
    pub field_name: &'a str,
    pub kdl_key: &'a str,
    pub placement: Placement,
}

impl<'a> ConvertContext<'a> {
    pub fn new(struct_name: &'a str, field_name: &'a str) -> Self {
        Self {
            struct_name,
            field_name,
            kdl_key: field_name,
            placement: Placement::Unknown,
        }
    }

    pub fn key(mut self, kdl_key: &'a str) -> Self {
        self.kdl_key = kdl_key;
        self
    }

    pub fn placement(mut self, placement: Placement) -> Self {
        self.placement = placement;
        self
    }

    pub fn attr(self) -> Self {
        self.placement(Placement::AttrKeyed)
    }

    pub fn positional(self) -> Self {
        self.placement(Placement::AttrPositional)
    }

    pub fn flag(self) -> Self {
        self.placement(Placement::AttrFlag)
    }

    pub fn value(self) -> Self {
        self.placement(Placement::Value)
    }

    pub fn child(self) -> Self {
        self.placement(Placement::Child)
    }

    pub fn children(self) -> Self {
        self.placement(Placement::Children)
    }

    pub fn registry(self) -> Self {
        self.placement(Placement::Registry)
    }
}

impl FromKdlValue for crate::KdlStr {
    const TYPE_NAME: &'static str = "string";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::String(s) => Some(crate::KdlStr::from_str_slice(s)),
            _ => None,
        }
    }

    #[inline]
    fn from_fast_str(s: &str) -> Option<Self> {
        Some(crate::KdlStr::from_str_slice(s))
    }
}

impl FromKdlValue for String {
    const TYPE_NAME: &'static str = "string";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::String(s) => Some(s.clone()),
            _ => None,
        }
    }

    #[inline]
    fn from_fast_str(s: &str) -> Option<Self> {
        Some(s.to_owned())
    }
}

impl FromKdlValue for PathBuf {
    const TYPE_NAME: &'static str = "path";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::String(s) => Some(PathBuf::from(s)),
            _ => None,
        }
    }

    #[inline]
    fn from_fast_str(s: &str) -> Option<Self> {
        Some(PathBuf::from(s))
    }
}

impl FromKdlValue for bool {
    const TYPE_NAME: &'static str = "bool";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::Bool(b) => Some(*b),
            _ => None,
        }
    }
}

macro_rules! impl_from_kdl_signed {
    ($($ty:ty),+ $(,)?) => {
        $(
            impl FromKdlValue for $ty {
                const TYPE_NAME: &'static str = stringify!($ty);

                fn from_value(value: &KdlValue) -> Option<Self> {
                    match value {
                        KdlValue::Integer(n)
                            if *n >= <$ty>::MIN as i128 && *n <= <$ty>::MAX as i128 =>
                        {
                            Some(*n as $ty)
                        }
                        _ => None,
                    }
                }
            }
        )+
    };
}

macro_rules! impl_from_kdl_unsigned {
    ($($ty:ty),+ $(,)?) => {
        $(
            impl FromKdlValue for $ty {
                const TYPE_NAME: &'static str = stringify!($ty);

                fn from_value(value: &KdlValue) -> Option<Self> {
                    match value {
                        KdlValue::Integer(n) if *n >= 0 && *n <= <$ty>::MAX as i128 => {
                            Some(*n as $ty)
                        }
                        _ => None,
                    }
                }
            }
        )+
    };
}

impl_from_kdl_signed!(i8, i16, isize);
impl_from_kdl_unsigned!(u8, u16);

impl FromKdlValue for i64 {
    const TYPE_NAME: &'static str = "i64";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::Integer(n) if *n >= i64::MIN as i128 && *n <= i64::MAX as i128 => {
                Some(*n as i64)
            }
            _ => None,
        }
    }
}

impl FromKdlValue for i128 {
    const TYPE_NAME: &'static str = "i128";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::Integer(n) => Some(*n),
            _ => None,
        }
    }
}

impl FromKdlValue for u64 {
    const TYPE_NAME: &'static str = "u64";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::Integer(n) if *n >= 0 && *n <= u64::MAX as i128 => Some(*n as u64),
            _ => None,
        }
    }
}

impl FromKdlValue for i32 {
    const TYPE_NAME: &'static str = "i32";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::Integer(n) if *n >= i32::MIN as i128 && *n <= i32::MAX as i128 => {
                Some(*n as i32)
            }
            _ => None,
        }
    }
}

impl FromKdlValue for u32 {
    const TYPE_NAME: &'static str = "u32";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::Integer(n) if *n >= 0 && *n <= u32::MAX as i128 => Some(*n as u32),
            _ => None,
        }
    }
}

impl FromKdlValue for usize {
    const TYPE_NAME: &'static str = "usize";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::Integer(n) if *n >= 0 => {
                if *n <= usize::MAX as i128 {
                    Some(*n as usize)
                } else {
                    None
                }
            }
            _ => None,
        }
    }
}

impl FromKdlValue for f64 {
    const TYPE_NAME: &'static str = "f64";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::Float(f) => Some(*f),
            KdlValue::Integer(n) => Some(*n as f64),
            _ => None,
        }
    }
}

impl FromKdlValue for f32 {
    const TYPE_NAME: &'static str = "f32";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::Float(f) => {
                let narrowed = *f as f32;
                (!f.is_finite() || narrowed.is_finite()).then_some(narrowed)
            }
            KdlValue::Integer(n) => {
                let narrowed = *n as f32;
                narrowed.is_finite().then_some(narrowed)
            }
            _ => None,
        }
    }
}

impl<T: FromKdlValue> FromKdlValue for Vec<T> {
    const TYPE_NAME: &'static str = "array";

    fn from_value(value: &KdlValue) -> Option<Self> {
        Some(vec![T::from_value(value)?])
    }

    #[inline]
    fn from_fast_str(s: &str) -> Option<Self> {
        Some(vec![T::from_fast_str(s)?])
    }
}

impl<T: FromKdlValue> FromKdlValue for Option<T> {
    const TYPE_NAME: &'static str = "option";

    fn from_value(value: &KdlValue) -> Option<Self> {
        match value {
            KdlValue::Null => Some(None),
            _ => T::from_value(value).map(Some),
        }
    }

    #[inline]
    fn from_fast_str(s: &str) -> Option<Self> {
        T::from_fast_str(s).map(Some)
    }
}

pub fn convert_value<T: FromKdlValue>(
    value: &KdlValue,
    struct_name: &str,
    field_name: &str,
    kdl_key: &str,
    placement: Placement,
) -> Result<T, KdlConfigError> {
    T::from_value(value).ok_or_else(|| {
        KdlConfigError::type_mismatch(
            struct_name,
            field_name,
            kdl_key,
            placement,
            T::TYPE_NAME,
            kdl_value_type_name(value),
        )
    })
}

pub fn convert_value_checked<T: FromKdlValue>(
    value: &KdlValue,
    struct_name: &str,
    field_name: &str,
    kdl_key: &str,
    placement: Placement,
) -> Result<T, KdlConfigError> {
    if let Some(converted) = T::from_value(value) {
        return Ok(converted);
    }
    if let KdlValue::Integer(n) = value {
        return Err(KdlConfigError::out_of_range(
            struct_name,
            field_name,
            kdl_key,
            placement,
            n.to_string(),
            T::TYPE_NAME,
        ));
    }
    Err(KdlConfigError::type_mismatch(
        struct_name,
        field_name,
        kdl_key,
        placement,
        T::TYPE_NAME,
        kdl_value_type_name(value),
    ))
}

#[doc(hidden)]
#[inline]
pub fn convert_fast_value_checked<T: FromKdlValue>(
    value: &crate::fast_dom::FastValue<'_>,
    struct_name: &str,
    field_name: &str,
    kdl_key: &str,
    placement: Placement,
) -> Result<T, KdlConfigError> {
    let parsed = match value {
        crate::fast_dom::FastValue::String(s) => T::from_fast_str(s.as_ref()),
        crate::fast_dom::FastValue::Int(n) => T::from_value(&KdlValue::Integer(*n)),
        crate::fast_dom::FastValue::Float(f) => T::from_value(&KdlValue::Float(*f)),
        crate::fast_dom::FastValue::Bool(b) => T::from_value(&KdlValue::Bool(*b)),
        crate::fast_dom::FastValue::Null => T::from_value(&KdlValue::Null),
    };
    if let Some(converted) = parsed {
        return Ok(converted);
    }
    if let crate::fast_dom::FastValue::Int(n) = value {
        return Err(KdlConfigError::out_of_range(
            struct_name,
            field_name,
            kdl_key,
            placement,
            n.to_string(),
            T::TYPE_NAME,
        ));
    }
    Err(KdlConfigError::type_mismatch(
        struct_name,
        field_name,
        kdl_key,
        placement,
        T::TYPE_NAME,
        value.type_name(),
    ))
}

/// Arena-aware scalar value decoder supporting zero-copy borrowed types (`&'a str`,
/// `Cow<'a, str>`, [`crate::ArenaIdent`], [`crate::ArenaLenientIdent`], [`crate::ArenaValue`])
/// as well as all owned [`FromKdlValue`] types.
pub trait FromKdlValueIn<'a>: Sized {
    const TYPE_NAME: &'static str;

    fn from_fast_value_in(
        value: &crate::fast_dom::FastValue<'a>,
        arena: &'a crate::KdlArena,
    ) -> Option<Self>;
}

impl<'a, T: FromKdlValue> FromKdlValueIn<'a> for T {
    const TYPE_NAME: &'static str = T::TYPE_NAME;

    #[inline]
    fn from_fast_value_in(
        value: &crate::fast_dom::FastValue<'a>,
        _arena: &'a crate::KdlArena,
    ) -> Option<Self> {
        match value {
            crate::fast_dom::FastValue::String(s) => T::from_fast_str(s.as_ref()),
            crate::fast_dom::FastValue::Int(n) => T::from_value(&KdlValue::Integer(*n)),
            crate::fast_dom::FastValue::Float(f) => T::from_value(&KdlValue::Float(*f)),
            crate::fast_dom::FastValue::Bool(b) => T::from_value(&KdlValue::Bool(*b)),
            crate::fast_dom::FastValue::Null => T::from_value(&KdlValue::Null),
        }
    }
}

impl<'a> FromKdlValueIn<'a> for &'a str {
    const TYPE_NAME: &'static str = "string";

    #[inline]
    fn from_fast_value_in(
        value: &crate::fast_dom::FastValue<'a>,
        arena: &'a crate::KdlArena,
    ) -> Option<Self> {
        match value {
            crate::fast_dom::FastValue::String(std::borrow::Cow::Borrowed(s)) => Some(*s),
            crate::fast_dom::FastValue::String(std::borrow::Cow::Owned(s)) => {
                Some(arena.alloc_str(s))
            }
            _ => None,
        }
    }
}

impl<'a> FromKdlValueIn<'a> for std::borrow::Cow<'a, str> {
    const TYPE_NAME: &'static str = "string";

    #[inline]
    fn from_fast_value_in(
        value: &crate::fast_dom::FastValue<'a>,
        arena: &'a crate::KdlArena,
    ) -> Option<Self> {
        match value {
            crate::fast_dom::FastValue::String(std::borrow::Cow::Borrowed(s)) => {
                Some(std::borrow::Cow::Borrowed(*s))
            }
            crate::fast_dom::FastValue::String(std::borrow::Cow::Owned(s)) => {
                Some(std::borrow::Cow::Borrowed(arena.alloc_str(s)))
            }
            _ => None,
        }
    }
}

impl<'a> FromKdlValueIn<'a> for crate::ArenaIdent<'a> {
    const TYPE_NAME: &'static str = "identifier";

    #[inline]
    fn from_fast_value_in(
        value: &crate::fast_dom::FastValue<'a>,
        arena: &'a crate::KdlArena,
    ) -> Option<Self> {
        match value {
            crate::fast_dom::FastValue::String(std::borrow::Cow::Borrowed(s)) => {
                crate::ArenaIdent::from_valid_str(s)
            }
            crate::fast_dom::FastValue::String(std::borrow::Cow::Owned(s)) => {
                if crate::newtypes::is_valid_bare_identifier(s) {
                    crate::ArenaIdent::from_valid_str(arena.alloc_str(s))
                } else {
                    None
                }
            }
            _ => None,
        }
    }
}

impl<'a> FromKdlValueIn<'a> for crate::ArenaLenientIdent<'a> {
    const TYPE_NAME: &'static str = "identifier";

    #[inline]
    fn from_fast_value_in(
        value: &crate::fast_dom::FastValue<'a>,
        arena: &'a crate::KdlArena,
    ) -> Option<Self> {
        match value {
            crate::fast_dom::FastValue::String(std::borrow::Cow::Borrowed(s)) => {
                Some(crate::ArenaLenientIdent::new(s))
            }
            crate::fast_dom::FastValue::String(std::borrow::Cow::Owned(s)) => {
                Some(crate::ArenaLenientIdent::new(arena.alloc_str(s)))
            }
            _ => None,
        }
    }
}

impl<'a> FromKdlValueIn<'a> for crate::ArenaValue<'a> {
    const TYPE_NAME: &'static str = "value";

    #[inline]
    fn from_fast_value_in(
        value: &crate::fast_dom::FastValue<'a>,
        arena: &'a crate::KdlArena,
    ) -> Option<Self> {
        Some(crate::ArenaValue::from_fast_in(value, arena))
    }
}

#[doc(hidden)]
#[inline]
pub fn convert_fast_value_in_checked<'a, T: FromKdlValueIn<'a>>(
    value: &crate::fast_dom::FastValue<'a>,
    arena: &'a crate::KdlArena,
    struct_name: &str,
    field_name: &str,
    kdl_key: &str,
    placement: Placement,
) -> Result<T, KdlConfigError> {
    if let Some(converted) = T::from_fast_value_in(value, arena) {
        return Ok(converted);
    }
    if let crate::fast_dom::FastValue::Int(n) = value {
        return Err(KdlConfigError::out_of_range(
            struct_name,
            field_name,
            kdl_key,
            placement,
            n.to_string(),
            T::TYPE_NAME,
        ));
    }
    Err(KdlConfigError::type_mismatch(
        struct_name,
        field_name,
        kdl_key,
        placement,
        T::TYPE_NAME,
        value.type_name(),
    ))
}

pub fn convert_value_ctx<T: FromKdlValue>(
    value: &KdlValue,
    ctx: ConvertContext<'_>,
) -> Result<T, KdlConfigError> {
    convert_value(
        value,
        ctx.struct_name,
        ctx.field_name,
        ctx.kdl_key,
        ctx.placement,
    )
}

pub fn convert_value_checked_ctx<T: FromKdlValue>(
    value: &KdlValue,
    ctx: ConvertContext<'_>,
) -> Result<T, KdlConfigError> {
    convert_value_checked(
        value,
        ctx.struct_name,
        ctx.field_name,
        ctx.kdl_key,
        ctx.placement,
    )
}

/// Convenience methods on `Value` for context-aware conversion.
pub trait ValueConvertExt {
    fn convert_with<T: FromKdlValue>(&self, ctx: ConvertContext<'_>) -> Result<T, KdlConfigError>;
    fn convert_with_checked<T: FromKdlValue>(
        &self,
        ctx: ConvertContext<'_>,
    ) -> Result<T, KdlConfigError>;
}

impl ValueConvertExt for KdlValue {
    fn convert_with<T: FromKdlValue>(&self, ctx: ConvertContext<'_>) -> Result<T, KdlConfigError> {
        convert_value_ctx(self, ctx)
    }

    fn convert_with_checked<T: FromKdlValue>(
        &self,
        ctx: ConvertContext<'_>,
    ) -> Result<T, KdlConfigError> {
        convert_value_checked_ctx(self, ctx)
    }
}
