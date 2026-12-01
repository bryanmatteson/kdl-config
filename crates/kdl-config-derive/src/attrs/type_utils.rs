//! Type analysis utilities for field types.

use syn::{Type, TypePath};

use super::types::ChildrenMapKind;

/// Check the final path segment of a type.
pub fn is_named_type(ty: &Type, name: &str) -> bool {
    matches!(
        ty,
        Type::Path(TypePath { path, .. })
            if path.segments.last().is_some_and(|segment| segment.ident == name)
    )
}

/// Check if a type is `&'a str` or `Cow<'a, str>`.
pub fn is_borrowed_str_type(ty: &Type) -> bool {
    match ty {
        Type::Reference(r) => r.mutability.is_none() && is_named_type(&r.elem, "str"),
        Type::Path(TypePath { path, .. }) => path
            .segments
            .last()
            .is_some_and(|s| s.ident == "Cow"),
        _ => false,
    }
}

/// Extract inner element type and mutability from `&'a [T]` or `&'a mut [T]`.
pub fn extract_slice_inner(ty: &Type) -> Option<(&Type, bool)> {
    if let Type::Reference(r) = ty
        && let Type::Slice(slice) = r.elem.as_ref()
    {
        return Some((slice.elem.as_ref(), r.mutability.is_some()));
    }
    None
}

/// Check if a type is `&'a [T]` or `&'a mut [T]`.
pub fn is_slice_type(ty: &Type) -> bool {
    extract_slice_inner(ty).is_some()
}

/// Check for the arena residual keyed-attribute slice shape:
/// `&'a [(&'a str, ArenaValue<'a>)]` or `&'a mut [(&'a str, ArenaValue<'a>)]`.
pub fn is_arena_rest_attrs_type(ty: &Type) -> bool {
    extract_slice_inner(ty).is_some_and(|(inner, _)| {
        extract_tuple_types(inner)
            .is_some_and(|(key, value)| is_borrowed_str_type(key) && is_named_type(value, "ArenaValue"))
    })
}

/// Check for the exact residual keyed-attribute field shape.
pub fn is_rest_attrs_type(ty: &Type) -> bool {
    extract_btreemap_types(ty)
        .is_some_and(|(key, value)| is_named_type(key, "String") && is_named_type(value, "Value"))
        || is_arena_rest_attrs_type(ty)
}

/// Check for the arena residual child-node slice shape:
/// `&'a [ArenaNode<'a>]` or `&'a mut [ArenaNode<'a>]`.
pub fn is_arena_rest_children_type(ty: &Type) -> bool {
    extract_slice_inner(ty).is_some_and(|(inner, _)| is_named_type(inner, "ArenaNode"))
}

/// Check for the exact residual child-node field shape.
pub fn is_rest_children_type(ty: &Type) -> bool {
    (is_vec_type(ty) && extract_inner_type(ty).is_some_and(|inner| is_named_type(inner, "KdlNode")))
        || is_arena_rest_children_type(ty)
}

/// Check if a type is `Option<T>`.
pub fn is_option_type(ty: &Type) -> bool {
    match ty {
        Type::Path(TypePath { path, .. }) => path
            .segments
            .last()
            .map(|s| s.ident == "Option")
            .unwrap_or(false),
        _ => false,
    }
}

/// Check if a type is `Vec<T>`.
pub fn is_vec_type(ty: &Type) -> bool {
    match ty {
        Type::Path(TypePath { path, .. }) => path
            .segments
            .last()
            .map(|s| s.ident == "Vec")
            .unwrap_or(false),
        _ => false,
    }
}

/// Check if a type is `HashMap<K, V>`.
pub fn is_hashmap_type(ty: &Type) -> bool {
    match ty {
        Type::Path(TypePath { path, .. }) => path
            .segments
            .last()
            .map(|s| s.ident == "HashMap")
            .unwrap_or(false),
        _ => false,
    }
}

/// Check if a type is `BTreeMap<K, V>`.
pub fn is_btreemap_type(ty: &Type) -> bool {
    match ty {
        Type::Path(TypePath { path, .. }) => path
            .segments
            .last()
            .map(|s| s.ident == "BTreeMap")
            .unwrap_or(false),
        _ => false,
    }
}

/// Check if a type is `bool`.
pub fn is_bool_type(ty: &Type) -> bool {
    match ty {
        Type::Path(TypePath { path, .. }) => path
            .segments
            .last()
            .map(|s| s.ident == "bool")
            .unwrap_or(false),
        _ => false,
    }
}

/// Check if a type is `String` or `PathBuf`.
pub fn is_string_type(ty: &Type) -> bool {
    match ty {
        Type::Path(TypePath { path, .. }) => path
            .segments
            .last()
            .map(|s| s.ident == "String" || s.ident == "PathBuf")
            .unwrap_or(false),
        _ => false,
    }
}

/// Check for a field shape supported by `#[kdl(identifier)]`.
pub fn is_identifier_field_type(ty: &Type) -> bool {
    let is_str_like = |t: &Type| is_named_type(t, "String") || is_borrowed_str_type(t);
    if is_str_like(ty) {
        return true;
    }

    if is_vec_type(ty) || is_slice_type(ty) {
        return extract_inner_type(ty).is_some_and(is_str_like);
    }

    if is_option_type(ty)
        && let Some(inner) = extract_inner_type(ty)
    {
        return is_str_like(inner)
            || ((is_vec_type(inner) || is_slice_type(inner))
                && extract_inner_type(inner).is_some_and(is_str_like));
    }

    false
}

/// Check if a type is one of the built-in identifier scalar newtypes.
pub fn is_identifier_type(ty: &Type) -> bool {
    match ty {
        Type::Path(TypePath { path, .. }) => path
            .segments
            .last()
            .map(|s| {
                matches!(
                    s.ident.to_string().as_str(),
                    "Identifier" | "LenientIdentifier" | "ArenaIdent" | "ArenaLenientIdent"
                )
            })
            .unwrap_or(false),
        _ => false,
    }
}

/// Check if a type is one of the built-in scalar newtypes.
///
/// These types implement the same value conversion traits as the primitive
/// scalar types. Recognising them here keeps attribute placement and generated
/// partials consistent with their runtime behaviour.
pub fn is_builtin_scalar_newtype(ty: &Type) -> bool {
    match ty {
        Type::Path(TypePath { path, .. }) => path
            .segments
            .last()
            .map(|s| {
                matches!(
                    s.ident.to_string().as_str(),
                    "Identifier"
                        | "LenientIdentifier"
                        | "ArenaIdent"
                        | "ArenaLenientIdent"
                        | "ArenaValue"
                        | "KdlStr"
                        | "Duration"
                        | "Weight"
                        | "PositiveCount"
                )
            })
            .unwrap_or(false),
        _ => false,
    }
}

/// Check if a type can be used as a registry key.
pub fn is_registry_key_type(ty: &Type) -> bool {
    is_string_type(ty) || is_identifier_type(ty)
}

/// Check if a type is a numeric primitive.
pub fn is_numeric_type(ty: &Type) -> bool {
    match ty {
        Type::Path(TypePath { path, .. }) => path
            .segments
            .last()
            .map(|s| {
                matches!(
                    s.ident.to_string().as_str(),
                    "i8" | "i16"
                        | "i32"
                        | "i64"
                        | "i128"
                        | "u8"
                        | "u16"
                        | "u32"
                        | "u64"
                        | "isize"
                        | "usize"
                        | "f32"
                        | "f64"
                )
            })
            .unwrap_or(false),
        _ => false,
    }
}

/// KDL integers are signed 128-bit values, so `u128` cannot be rendered
/// losslessly across its full domain.
pub fn contains_unsupported_numeric_type(ty: &Type) -> bool {
    match ty {
        Type::Path(TypePath { path, .. }) => {
            let Some(segment) = path.segments.last() else {
                return false;
            };
            if segment.ident == "u128" {
                return true;
            }
            if let syn::PathArguments::AngleBracketed(args) = &segment.arguments {
                return args.args.iter().any(|arg| {
                    matches!(arg, syn::GenericArgument::Type(inner) if contains_unsupported_numeric_type(inner))
                });
            }
            false
        }
        _ => false,
    }
}

/// Check if a type is `Modifier`.
pub fn is_modifier_type(ty: &Type) -> bool {
    match ty {
        Type::Path(TypePath { path, .. }) => path
            .segments
            .last()
            .map(|s| s.ident == "Modifier")
            .unwrap_or(false),
        _ => false,
    }
}

/// Check if a type is a scalar value type.
pub fn is_value_type(ty: &Type) -> bool {
    if is_bool_type(ty)
        || is_string_type(ty)
        || is_borrowed_str_type(ty)
        || is_numeric_type(ty)
        || is_builtin_scalar_newtype(ty)
    {
        return true;
    }

    if is_option_type(ty)
        && let Some(inner) = extract_inner_type(ty)
    {
        return is_value_type(inner);
    }

    false
}

/// Extract the inner type from `Option<T>`, `Vec<T>`, `&'a [T]`, or `&'a mut [T]`.
pub fn extract_inner_type(ty: &Type) -> Option<&Type> {
    if let Some((inner, _)) = extract_slice_inner(ty) {
        return Some(inner);
    }
    if let Type::Path(TypePath { path, .. }) = ty
        && let Some(segment) = path.segments.last()
        && let syn::PathArguments::AngleBracketed(args) = &segment.arguments
        && let Some(syn::GenericArgument::Type(inner)) = args.args.first()
    {
        return Some(inner);
    }
    None
}

/// Extract key and value types from `HashMap<K, V>`.
pub fn extract_hashmap_types(ty: &Type) -> Option<(&Type, &Type)> {
    if let Type::Path(TypePath { path, .. }) = ty
        && let Some(segment) = path.segments.last()
        && segment.ident == "HashMap"
        && let syn::PathArguments::AngleBracketed(args) = &segment.arguments
    {
        let mut iter = args.args.iter();
        if let (
            Some(syn::GenericArgument::Type(key_ty)),
            Some(syn::GenericArgument::Type(val_ty)),
        ) = (iter.next(), iter.next())
        {
            return Some((key_ty, val_ty));
        }
    }
    None
}

/// Extract key and value types from `BTreeMap<K, V>`.
pub fn extract_btreemap_types(ty: &Type) -> Option<(&Type, &Type)> {
    if let Type::Path(TypePath { path, .. }) = ty
        && let Some(segment) = path.segments.last()
        && segment.ident == "BTreeMap"
        && let syn::PathArguments::AngleBracketed(args) = &segment.arguments
    {
        let mut iter = args.args.iter();
        if let (
            Some(syn::GenericArgument::Type(key_ty)),
            Some(syn::GenericArgument::Type(val_ty)),
        ) = (iter.next(), iter.next())
        {
            return Some((key_ty, val_ty));
        }
    }
    None
}

/// Extract types from a 2-tuple `(A, B)`.
pub fn extract_tuple_types(ty: &Type) -> Option<(&Type, &Type)> {
    if let Type::Tuple(tuple) = ty
        && tuple.elems.len() == 2
    {
        let mut iter = tuple.elems.iter();
        if let (Some(first), Some(second)) = (iter.next(), iter.next()) {
            return Some((first, second));
        }
    }
    None
}

/// Extract types from `Vec<(A, B)>`.
pub fn extract_vec_tuple_types(ty: &Type) -> Option<(&Type, &Type)> {
    if let Type::Path(TypePath { path, .. }) = ty
        && let Some(segment) = path.segments.last()
        && segment.ident == "Vec"
        && let syn::PathArguments::AngleBracketed(args) = &segment.arguments
        && let Some(syn::GenericArgument::Type(inner)) = args.args.first()
    {
        return extract_tuple_types(inner);
    }
    None
}

/// Extract types from children_map field types.
///
/// Supports:
/// - `HashMap<K, V>` -> `(ChildrenMapKind::HashMap, K, V)`
/// - `BTreeMap<K, V>` -> `(ChildrenMapKind::BTreeMap, K, V)`
/// - `Vec<(K, V)>` -> `(ChildrenMapKind::Vec, K, V)`
/// - `Option<Vec<(K, V)>>` -> `(ChildrenMapKind::OptionVec, K, V)`
pub fn extract_children_map_types(ty: &Type) -> Option<(ChildrenMapKind, &Type, &Type)> {
    if let Some((key_ty, val_ty)) = extract_hashmap_types(ty) {
        return Some((ChildrenMapKind::HashMap, key_ty, val_ty));
    }

    if let Some((key_ty, val_ty)) = extract_btreemap_types(ty) {
        return Some((ChildrenMapKind::BTreeMap, key_ty, val_ty));
    }

    if let Some((key_ty, val_ty)) = extract_vec_tuple_types(ty) {
        return Some((ChildrenMapKind::Vec, key_ty, val_ty));
    }

    if is_option_type(ty)
        && let Some(inner) = extract_inner_type(ty)
        && let Some((key_ty, val_ty)) = extract_vec_tuple_types(inner)
    {
        return Some((ChildrenMapKind::OptionVec, key_ty, val_ty));
    }

    None
}

/// Extract key and value types from registry Vec types.
///
/// Supports:
/// - `Vec<(K, V)>` -> `(K, V, false)`
/// - `Option<Vec<(K, V)>>` -> `(K, V, true)`
///
/// `K` may be `String`, `Identifier`, or `LenientIdentifier`.
pub fn extract_registry_vec_types(ty: &Type) -> Option<(&Type, &Type, bool)> {
    if let Some((key_ty, val_ty)) = extract_vec_tuple_types(ty)
        && is_registry_key_type(key_ty)
    {
        return Some((key_ty, val_ty, false));
    }

    if is_option_type(ty)
        && let Some(inner) = extract_inner_type(ty)
        && let Some((key_ty, val_ty)) = extract_vec_tuple_types(inner)
        && is_registry_key_type(key_ty)
    {
        return Some((key_ty, val_ty, true));
    }

    None
}

/// Extract the value type from a registry Vec.
pub fn extract_registry_vec_value(ty: &Type) -> Option<(&Type, bool)> {
    extract_registry_vec_types(ty).map(|(_, value_ty, is_option)| (value_ty, is_option))
}
