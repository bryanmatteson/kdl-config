use std::path::PathBuf;
use std::{
    collections::{BTreeMap, HashMap},
    hash::Hash,
};

use crate::newtypes::{Duration, Identifier, LenientIdentifier, PositiveCount, Weight};

/// Trait for deep-merging configuration values.
///
/// The semantics are: `self.deep_merge(other)` applies `other` as an overlay,
/// where `Some` values in `other` override `self`, and `None` preserves `self`.
///
/// For collections, the merge behavior depends on the type:
/// - `Vec`: Replace entirely (no element-wise merge)
/// - `Option<T>`: `other` wins if `Some`
/// - Scalar types: other replaces self
pub trait DeepMerge {
    /// Merge `other` into `self`, with `other` taking precedence for set values.
    ///
    /// This consumes both values and returns the merged result.
    fn deep_merge(self, other: Self) -> Self;
}

// ============================================================================
// Primitive implementations
// ============================================================================

impl DeepMerge for bool {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        other
    }
}

macro_rules! impl_deep_merge_replace {
    ($($ty:ty),+ $(,)?) => {
        $(
            impl DeepMerge for $ty {
                #[inline]
                fn deep_merge(self, other: Self) -> Self {
                    other
                }
            }
        )+
    };
}

impl_deep_merge_replace!(i8, i16, i128, isize, u8, u16);

impl DeepMerge for u32 {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        other
    }
}

impl DeepMerge for u64 {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        other
    }
}

impl DeepMerge for i32 {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        other
    }
}

impl DeepMerge for i64 {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        other
    }
}

impl DeepMerge for usize {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        other
    }
}

impl DeepMerge for f32 {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        other
    }
}

impl DeepMerge for f64 {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        other
    }
}

impl DeepMerge for String {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        other
    }
}

impl DeepMerge for PathBuf {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        other
    }
}

impl<T: DeepMerge> DeepMerge for Box<T> {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        Box::new((*self).deep_merge(*other))
    }
}

// ============================================================================
// Newtype implementations
// ============================================================================

impl DeepMerge for Weight {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        other
    }
}

impl DeepMerge for Duration {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        other
    }
}

impl_deep_merge_replace!(Identifier, LenientIdentifier, PositiveCount);

// ============================================================================
// Option implementation
// ============================================================================

impl<T: DeepMerge> DeepMerge for Option<T> {
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        match (self, other) {
            (Some(a), Some(b)) => Some(a.deep_merge(b)),
            (Some(a), None) => Some(a),
            (None, Some(b)) => Some(b),
            (None, None) => None,
        }
    }
}

// ============================================================================
// Collection implementations
// ============================================================================

impl<T> DeepMerge for Vec<T> {
    /// Vectors are replaced entirely (no element-wise merge).
    ///
    /// If the other vector is empty, we keep self (allowing partial override).
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        if other.is_empty() { self } else { other }
    }
}

impl<K, V> DeepMerge for HashMap<K, V>
where
    K: Eq + Hash,
    V: DeepMerge,
{
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        let mut merged = self;
        for (key, value) in other {
            match merged.remove(&key) {
                Some(existing) => {
                    merged.insert(key, existing.deep_merge(value));
                }
                None => {
                    merged.insert(key, value);
                }
            }
        }
        merged
    }
}

impl<K, V> DeepMerge for BTreeMap<K, V>
where
    K: Ord,
    V: DeepMerge,
{
    #[inline]
    fn deep_merge(self, other: Self) -> Self {
        let mut merged = self;
        for (key, value) in other {
            match merged.remove(&key) {
                Some(existing) => {
                    merged.insert(key, existing.deep_merge(value));
                }
                None => {
                    merged.insert(key, value);
                }
            }
        }
        merged
    }
}

/// Explicit append semantics for ordered/map collections.
pub trait MergeAppend {
    fn merge_append(self, other: Self) -> Self;
}

impl<T> MergeAppend for Vec<T> {
    #[inline]
    fn merge_append(mut self, mut other: Self) -> Self {
        self.append(&mut other);
        self
    }
}

impl<K, V> MergeAppend for HashMap<K, V>
where
    K: Eq + Hash,
{
    #[inline]
    fn merge_append(mut self, other: Self) -> Self {
        self.extend(other);
        self
    }
}

impl<K, V> MergeAppend for BTreeMap<K, V>
where
    K: Ord,
{
    #[inline]
    fn merge_append(mut self, other: Self) -> Self {
        self.extend(other);
        self
    }
}

/// Extension trait for applying optional overlays.
pub trait MergeOption<T> {
    /// If `overlay` is `Some`, merge it with `self`. Otherwise return `self`.
    fn merge_with(self, overlay: Option<T>) -> Self;
}

impl<T: DeepMerge> MergeOption<T> for T {
    #[inline]
    fn merge_with(self, overlay: Option<T>) -> Self {
        match overlay {
            Some(o) => self.deep_merge(o),
            None => self,
        }
    }
}

/// Partial configuration wrapper for optional fields.
///
/// Used for configuration layers where all fields are optional (env vars, CLI flags).
/// Call `.apply_to(base)` to merge into a complete config. Generated partials
/// with keyed child collections can use [`PartialConfig::try_apply_to`] to
/// report an overlay entry that does not match the base collection.
pub trait PartialConfig<T: DeepMerge> {
    /// Apply this partial config as an overlay on the base config.
    fn apply_to(self, base: T) -> T;

    /// Fallibly apply this partial config as an overlay on the base config.
    ///
    /// Existing manual implementations retain their `apply_to` behaviour. The
    /// generated implementation overrides this for keyed child collections so
    /// callers can handle an unknown or duplicate key without a panic.
    fn try_apply_to(self, base: T) -> Result<T, PartialConfigError>
    where
        Self: Sized,
    {
        Ok(self.apply_to(base))
    }
}

/// Identity used to match a partial child against a complete child.
///
/// `#[kdl(partial_key)]` generates this implementation for a base type and its
/// generated partial mirror. It is public so explicitly written partials can
/// participate in the same keyed collection merge.
pub trait PartialKey {
    /// The stable identity shared by a base child and its partial mirror.
    type Key: Eq;

    /// Return this child's stable identity.
    fn partial_key(&self) -> &Self::Key;
}

/// A keyed partial collection could not be applied without changing its base.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum PartialConfigError {
    /// An overlay mentioned an entry that is not present in the base layer.
    UnknownKey {
        /// Rust field name of the repeated child collection.
        field: &'static str,
    },
    /// An overlay mentioned the same entry more than once.
    DuplicateKey {
        /// Rust field name of the repeated child collection.
        field: &'static str,
    },
}

impl std::fmt::Display for PartialConfigError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::UnknownKey { field } => {
                write!(
                    f,
                    "partial field `{field}` contains a key not present in the base layer"
                )
            }
            Self::DuplicateKey { field } => {
                write!(
                    f,
                    "partial field `{field}` contains the same key more than once"
                )
            }
        }
    }
}

impl std::error::Error for PartialConfigError {}

/// Merge partial child entries onto base entries by their generated
/// [`PartialKey`], preserving the base collection's order.
///
/// Partial layers intentionally cannot add children: an incomplete generated
/// partial has no principled way to construct a complete new entry. Unknown
/// keys therefore return an error instead of being guessed or dropped.
pub fn merge_keyed_children<T, P>(
    base: Vec<T>,
    partial: Vec<P>,
    field: &'static str,
) -> Result<Vec<T>, PartialConfigError>
where
    T: DeepMerge + PartialKey,
    P: PartialConfig<T> + PartialKey<Key = T::Key>,
{
    for (index, child) in partial.iter().enumerate() {
        if partial[..index]
            .iter()
            .any(|previous| previous.partial_key() == child.partial_key())
        {
            return Err(PartialConfigError::DuplicateKey { field });
        }
    }

    let mut partial = partial.into_iter().map(Some).collect::<Vec<_>>();
    let mut merged = Vec::with_capacity(base.len());
    for child in base {
        let matching = partial.iter().position(|candidate| {
            candidate
                .as_ref()
                .is_some_and(|candidate| candidate.partial_key() == child.partial_key())
        });
        match matching {
            Some(index) => {
                let overlay = partial[index]
                    .take()
                    .expect("matched partial entry is present");
                merged.push(overlay.try_apply_to(child)?);
            }
            None => merged.push(child),
        }
    }

    if partial.iter().any(Option::is_some) {
        return Err(PartialConfigError::UnknownKey { field });
    }

    Ok(merged)
}

#[cfg(test)]
mod tests {
    use super::DeepMerge;

    #[test]
    fn scalar_merge() {
        assert_eq!(42u32.deep_merge(100), 100);
        assert_eq!("hello".to_string().deep_merge("world".to_string()), "world");
    }

    #[test]
    fn option_merge() {
        assert_eq!(Some(1u32).deep_merge(Some(2u32)), Some(2));
        assert_eq!(Some(1u32).deep_merge(None), Some(1));
        assert_eq!(None::<u32>.deep_merge(Some(2)), Some(2));
        assert_eq!(None::<u32>.deep_merge(None), None);
    }

    #[test]
    fn vec_merge() {
        let base = vec![1, 2, 3];
        let overlay = vec![4, 5];
        assert_eq!(base.clone().deep_merge(overlay), vec![4, 5]);

        let empty: Vec<i32> = vec![];
        assert_eq!(base.deep_merge(empty), vec![1, 2, 3]);
    }
}
