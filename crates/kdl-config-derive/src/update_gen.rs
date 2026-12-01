use proc_macro2::TokenStream;
use quote::{format_ident, quote};

use crate::attrs::{
    BoolMode, CollectionMode, DefaultPlacement, FieldInfo, FieldKind, FlagStyle, RenderPlacement,
    SelectorAst, StructAttrs, field_kind, is_borrowed_str_type,
};
use crate::render_gen::FieldAccessor;

/// Generate a `Value::from(...)` expression, optionally converting through an intermediate type.
fn value_from_expr(field: &FieldInfo, value_expr: TokenStream) -> TokenStream {
    if field.identifier {
        quote! {
            ::kdl_config::Value::from(::kdl_config::LenientIdentifier::new(#value_expr))
        }
    } else if let Some(from_ty) = &field.from_type {
        quote! { ::kdl_config::Value::from(<#from_ty>::from(#value_expr)) }
    } else {
        quote! { ::kdl_config::Value::from(#value_expr) }
    }
}

pub fn generate_update_impl(
    struct_name: &syn::Ident,
    lifetime: Option<&syn::Lifetime>,
    struct_attrs: &StructAttrs,
    fields: &[FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
    prelude: Option<TokenStream>,
) -> TokenStream {
    let (impl_generics, ty_generics) = match lifetime {
        Some(lt) => (quote! { <#lt> }, quote! { <#lt> }),
        None => (quote! {}, quote! {}),
    };
    let struct_name_str = struct_name.to_string();
    let struct_overrides = crate::parse_gen::generate_struct_overrides(struct_attrs);
    let reserved_child_names = reserved_child_names(fields);

    let mut update_fields_non_bool = Vec::new();
    let mut update_fields_bool = Vec::new();
    for field in fields
        .iter()
        .filter(|field| !field.is_skipped && !field.rest_attrs && !field.rest_children)
    {
        let tokens = generate_field_update(
            field,
            struct_name,
            lifetime,
            struct_attrs,
            accessor,
            &reserved_child_names,
        );
        if field.is_bool {
            update_fields_bool.push(tokens);
        } else {
            update_fields_non_bool.push(tokens);
        }
    }
    let mut optional_positionals: Vec<_> = fields
        .iter()
        .filter(|field| {
            !field.is_skipped && field.is_optional && field.placement.positional.is_some()
        })
        .collect();
    optional_positionals.sort_by_key(|field| std::cmp::Reverse(field.placement.positional));
    let remove_absent_positionals = optional_positionals.into_iter().map(|field| {
        let index = field.placement.positional.expect("filtered positional");
        let reference = accessor(field).reference;
        quote! {
            if (#reference).is_none() {
                ::kdl_config::remove_positional_entry(node, #index);
            }
        }
    });

    let prelude = prelude.unwrap_or_else(|| quote! {});
    let residual_fields: Vec<&FieldInfo> = fields
        .iter()
        .filter(|field| field.rest_attrs || field.rest_children)
        .collect();
    let can_fast_snapshot_residuals = !fields.iter().any(|f| {
        !f.is_skipped
            && !f.rest_attrs
            && !f.rest_children
            && (f.flatten
                || f.collection.is_some()
                || f.placement.children_any
                || f.tag_attr.is_some()
                || !f.hoist_attrs.is_empty()
                || f.select.is_some()
                || f.path.is_some())
    });

    let residual_snapshot = if residual_fields.is_empty() {
        quote! {}
    } else if can_fast_snapshot_residuals {
        let mut modeled_attrs: Vec<String> = fields
            .iter()
            .filter(|f| !f.is_skipped && !f.rest_attrs && !f.rest_children)
            .filter(|f| matches!(field_kind(f), FieldKind::ValueScalar | FieldKind::ValueVec))
            .flat_map(|f| std::iter::once(f.kdl_key.clone()).chain(f.kdl_aliases.iter().cloned()))
            .collect();
        modeled_attrs.sort();
        modeled_attrs.dedup();
        let modeled_children = &reserved_child_names;
        let snapshots = residual_fields.iter().map(|field| {
            let ident = &field.ident;
            let previous_ident = format_ident!("__kdl_previous_{}", ident);
            if field.rest_attrs {
                quote! {
                    let #previous_ident = ::kdl_config::snapshot_rest_attrs_known(
                        node,
                        &[#(#modeled_attrs),*],
                    );
                }
            } else {
                quote! {
                    let #previous_ident = ::kdl_config::snapshot_rest_children_known(
                        node,
                        &[#(#modeled_children),*],
                    );
                }
            }
        });
        quote! { #(#snapshots)* }
    } else {
        let snapshots = residual_fields.iter().map(|field| {
            let ident = &field.ident;
            let previous_ident = format_ident!("__kdl_previous_{}", ident);
            quote! {
                let #previous_ident = __kdl_previous.#ident;
            }
        });
        quote! {
            let __kdl_decode_ctx =
                ::kdl_config::DecodeContext::new(ctx.config, None).with_any_name();
            let __kdl_previous =
                <Self as ::kdl_config::KdlDecode>::decode(node, &__kdl_decode_ctx)?;
            #(#snapshots)*
        }
    };
    let residual_updates = residual_fields.iter().map(|field| {
        let ident = &field.ident;
        let previous_ident = format_ident!("__kdl_previous_{}", ident);
        let reference = accessor(field).reference;
        if field.rest_attrs {
            if field.is_arena_rest_attrs {
                let value = accessor(field).value;
                quote! {
                    ::kdl_config::fast_dom::update_rest_attrs_slice(node, &#previous_ident, #value);
                }
            } else {
                quote! {
                    ::kdl_config::update_rest_attrs(node, &#previous_ident, #reference);
                }
            }
        } else if field.is_arena_rest_children {
            let value = accessor(field).value;
            quote! {
                ::kdl_config::fast_dom::update_rest_children_arena(node, &#previous_ident, #value);
            }
        } else {
            quote! {
                ::kdl_config::update_rest_children(node, &#previous_ident, #reference);
            }
        }
    });
    let update_body = quote! {
        use ::kdl_config::KdlNodeExt as _;
        let struct_overrides = #struct_overrides;
        let struct_config = ::kdl_config::resolve_struct(ctx.config, struct_overrides);
        #prelude
        #residual_snapshot
        #(#remove_absent_positionals)*
        #(#update_fields_non_bool)*
        #(#update_fields_bool)*
        #(#residual_updates)*
        let _ = #struct_name_str;
        Ok(())
    };
    let update_body = if struct_attrs.bare_identifiers {
        quote! {
            ::kdl_config::with_bare_identifiers(|| { #update_body })
        }
    } else {
        update_body
    };

    let patch_stream_methods = if prelude.is_empty() {
        try_generate_patch_stream(lifetime, struct_attrs, fields, &struct_overrides)
            .unwrap_or_default()
    } else {
        quote! {}
    };

    quote! {
        #[automatically_derived]
        impl #impl_generics ::kdl_config::KdlUpdate for #struct_name #ty_generics {
            #[allow(clippy::result_large_err)]
            fn update(&self, node: &mut ::kdl_config::KdlNode, ctx: &::kdl_config::UpdateContext) -> ::core::result::Result<(), ::kdl_config::KdlConfigError> {
                #update_body
            }

            #patch_stream_methods
        }
    }
}

fn patch_scalar_mode(field: &FieldInfo) -> Option<u8> {
    if field.is_vec || field.is_option_vec || field.from_type.is_some() {
        return None;
    }
    let inner = if field.is_optional {
        crate::attrs::extract_inner_type(&field.ty)?
    } else {
        &field.ty
    };
    if is_borrowed_str_type(inner) {
        return Some(if field.identifier { 2 } else { 0 });
    }
    let syn::Type::Path(tp) = inner else {
        return None;
    };
    let seg = tp.path.segments.last()?;
    let name = seg.ident.to_string();
    match name.as_str() {
        "Identifier" | "ArenaIdent" => Some(1),
        "LenientIdentifier" | "ArenaLenientIdent" => Some(2),
        "String" | "KdlStr" => Some(if field.identifier { 2 } else { 0 }),
        "bool" | "i8" | "i16" | "i32" | "i64" | "i128" | "isize" | "u8" | "u16" | "u32" | "u64"
        | "usize" | "f32" | "f64" => Some(0),
        _ => None,
    }
}

fn try_generate_patch_stream(
    lifetime: Option<&syn::Lifetime>,
    struct_attrs: &StructAttrs,
    fields: &[FieldInfo],
    struct_overrides: &TokenStream,
) -> Option<TokenStream> {
    let mut scalar_checks: Vec<TokenStream> = Vec::new();
    let mut replace_arms: Vec<TokenStream> = Vec::new();
    let mut append_stmts: Vec<TokenStream> = Vec::new();
    let mut bool_checks: Vec<TokenStream> = Vec::new();
    let mut rest_attrs_fields: Vec<&FieldInfo> = Vec::new();
    let mut rest_children_fields: Vec<&FieldInfo> = Vec::new();
    let mut named_child_fields: Vec<&FieldInfo> = Vec::new();
    let mut named_children_fields: Vec<&FieldInfo> = Vec::new();
    let mut children_any_fields: Vec<&FieldInfo> = Vec::new();

    let mut slot: u8 = 0;

    for field in fields {
        if field.is_skipped {
            continue;
        }
        if field.rest_attrs {
            rest_attrs_fields.push(field);
            continue;
        }
        if field.rest_children {
            rest_children_fields.push(field);
            continue;
        }
        if field.is_modifier
            || field.flatten
            || field.collection.is_some()
            || field.select.is_some()
            || field.path.is_some()
            || field.tag_attr.is_some()
            || !field.hoist_attrs.is_empty()
            || field.placement.positional_list
            || !field.kdl_aliases.is_empty()
            || field.from_type.is_some()
            || field.skip_serializing_if.is_some()
            || field.skip_serialize_none
            || field.skip_serialize_empty_collections
        {
            return None;
        }

        let kind = field_kind(field);
        let ident = &field.ident;
        let kdl_key = &field.kdl_key;

        match kind {
            FieldKind::ValueScalar => {
                let rp = render_placement_for(struct_attrs, field, kind);
                if !matches!(rp, RenderPlacement::Attr) {
                    return None;
                }
                let mode = patch_scalar_mode(field)?;

                if field.is_bool && field.placement.positional.is_none() {
                    if matches!(field.placement.flag, Some((Some(_), Some(_)))) {
                        return None;
                    }
                    let no_key = format!("no-{kdl_key}");
                    let with_key = format!("with-{kdl_key}");
                    let without_key = format!("without-{kdl_key}");
                    let bm_expr = match field.bool_mode {
                        Some(BoolMode::PresenceOnly) => quote! { ::kdl_config::BoolMode::PresenceOnly },
                        Some(BoolMode::ValueOnly) => quote! { ::kdl_config::BoolMode::ValueOnly },
                        Some(BoolMode::PresenceAndValue) => {
                            quote! { ::kdl_config::BoolMode::PresenceAndValue }
                        }
                        None => quote! { struct_config.bool_mode },
                    };
                    let fs_expr = match field.flag_style {
                        Some(FlagStyle::ValueNo) => quote! { ::kdl_config::FlagStyle::ValueNo },
                        Some(FlagStyle::WithWithout) => {
                            quote! { ::kdl_config::FlagStyle::WithWithout }
                        }
                        Some(FlagStyle::Both) => quote! { ::kdl_config::FlagStyle::Both },
                        None => quote! { struct_config.flag_style },
                    };
                    let val_opt_expr = if field.is_optional {
                        quote! { self.#ident }
                    } else {
                        quote! { ::core::option::Option::Some(self.#ident) }
                    };
                    bool_checks.push(quote! {
                        if !::kdl_config::fast_dom::patch_bool_flag_unchanged(
                            __kdl_entries,
                            &mut __kdl_claimed_mask,
                            #kdl_key,
                            #no_key,
                            #with_key,
                            #without_key,
                            #bm_expr,
                            #fs_expr,
                            #val_opt_expr,
                        ) {
                            return Ok(false);
                        }
                    });
                } else if let Some(pos_idx) = field.placement.positional {
                    if slot >= 30 {
                        return None;
                    }
                    let tag = slot + 2;
                    slot += 1;
                    if field.is_optional {
                        scalar_checks.push(quote! {
                            {
                                let mut __seen = 0usize;
                                let mut __found = ::core::option::Option::None;
                                for (__i, __e) in __kdl_entries.iter().enumerate() {
                                    if __e.name.is_none() {
                                        if __seen == #pos_idx {
                                            __found = ::core::option::Option::Some(__i);
                                            break;
                                        }
                                        __seen += 1;
                                    }
                                }
                                match (&self.#ident, __found) {
                                    (::core::option::Option::Some(__val), ::core::option::Option::Some(__idx)) => {
                                        __kdl_claimed_mask |= 1u32 << __idx;
                                        let __e = &__kdl_entries[__idx];
                                        if !::kdl_config::fast_dom::KdlPatchScalar::matches_fast_value(
                                            __val,
                                            &__e.value,
                                            &__kdl_src[__e.val_start..__e.val_end],
                                            __e.val_quoted_or_raw,
                                            #mode,
                                        ) {
                                            __kdl_actions[__idx] = #tag;
                                            __kdl_any_change = true;
                                        }
                                    }
                                    (::core::option::Option::None, ::core::option::Option::None) => {}
                                    _ => return Ok(false),
                                }
                            }
                        });
                        replace_arms.push(quote! {
                            #tag => {
                                if let ::core::option::Option::Some(__val) = &self.#ident {
                                    ::kdl_config::fast_dom::KdlPatchScalar::write_kdl_repr(__val, out, #mode);
                                }
                            }
                        });
                    } else {
                        scalar_checks.push(quote! {
                            {
                                let mut __seen = 0usize;
                                let mut __found = ::core::option::Option::None;
                                for (__i, __e) in __kdl_entries.iter().enumerate() {
                                    if __e.name.is_none() {
                                        if __seen == #pos_idx {
                                            __found = ::core::option::Option::Some(__i);
                                            break;
                                        }
                                        __seen += 1;
                                    }
                                }
                                let ::core::option::Option::Some(__idx) = __found else {
                                    return Ok(false);
                                };
                                __kdl_claimed_mask |= 1u32 << __idx;
                                let __e = &__kdl_entries[__idx];
                                if !::kdl_config::fast_dom::KdlPatchScalar::matches_fast_value(
                                    &self.#ident,
                                    &__e.value,
                                    &__kdl_src[__e.val_start..__e.val_end],
                                    __e.val_quoted_or_raw,
                                    #mode,
                                ) {
                                    __kdl_actions[__idx] = #tag;
                                    __kdl_any_change = true;
                                }
                            }
                        });
                        replace_arms.push(quote! {
                            #tag => {
                                ::kdl_config::fast_dom::KdlPatchScalar::write_kdl_repr(&self.#ident, out, #mode);
                            }
                        });
                    }
                } else {
                    if slot >= 30 {
                        return None;
                    }
                    let bit = 1u32 << slot;
                    let tag = slot + 2;
                    slot += 1;
                    let has_explicit_attr =
                        field.placement.attr || field.placement.keyed || field.placement.flag.is_some();
                    let missing_attr_action = if has_explicit_attr {
                        quote! {
                            __kdl_append_mask |= #bit;
                            __kdl_any_change = true;
                        }
                    } else {
                        quote! {
                            if header.open_brace_after.is_some() {
                                return Ok(false);
                            }
                            __kdl_append_mask |= #bit;
                            __kdl_any_change = true;
                        }
                    };
                    let write_key = quote! {
                        ::kdl_config::fast_dom::write_kdl_ident_str(out, #kdl_key);
                    };
                    if field.is_optional {
                        scalar_checks.push(quote! {
                            {
                                let mut __count = 0usize;
                                let mut __last_idx = 0usize;
                                for (__i, __e) in __kdl_entries.iter().enumerate() {
                                    if __e.name_str() == ::core::option::Option::Some(#kdl_key) {
                                        __kdl_claimed_mask |= 1u32 << __i;
                                        __count += 1;
                                        __last_idx = __i;
                                    }
                                }
                                match &self.#ident {
                                    ::core::option::Option::None => {
                                        if __count > 0 {
                                            for (__i, __e) in __kdl_entries.iter().enumerate() {
                                                if __e.name_str() == ::core::option::Option::Some(#kdl_key) {
                                                    __kdl_actions[__i] = 1;
                                                }
                                            }
                                            __kdl_any_change = true;
                                        } else if !#has_explicit_attr && header.open_brace_after.is_some() {
                                            return Ok(false);
                                        }
                                    }
                                    ::core::option::Option::Some(__val) => {
                                        if __count == 1 {
                                            let __e = &__kdl_entries[__last_idx];
                                            if !::kdl_config::fast_dom::KdlPatchScalar::matches_fast_value(
                                                __val,
                                                &__e.value,
                                                &__kdl_src[__e.val_start..__e.val_end],
                                                __e.val_quoted_or_raw,
                                                #mode,
                                            ) {
                                                __kdl_actions[__last_idx] = #tag;
                                                __kdl_any_change = true;
                                            }
                                        } else if __count == 0 {
                                            #missing_attr_action
                                        } else {
                                            return Ok(false);
                                        }
                                    }
                                }
                            }
                        });
                        replace_arms.push(quote! {
                            #tag => {
                                if let ::core::option::Option::Some(__val) = &self.#ident {
                                    ::kdl_config::fast_dom::KdlPatchScalar::write_kdl_repr(__val, out, #mode);
                                }
                            }
                        });
                        append_stmts.push(quote! {
                            if (__kdl_append_mask & #bit) != 0 {
                                if let ::core::option::Option::Some(__val) = &self.#ident {
                                    out.push(' ');
                                    #write_key
                                    out.push('=');
                                    ::kdl_config::fast_dom::KdlPatchScalar::write_kdl_repr(__val, out, #mode);
                                }
                            }
                        });
                    } else {
                        scalar_checks.push(quote! {
                            {
                                let mut __count = 0usize;
                                let mut __last_idx = 0usize;
                                for (__i, __e) in __kdl_entries.iter().enumerate() {
                                    if __e.name_str() == ::core::option::Option::Some(#kdl_key) {
                                        __kdl_claimed_mask |= 1u32 << __i;
                                        __count += 1;
                                        __last_idx = __i;
                                    }
                                }
                                if __count == 1 {
                                    let __e = &__kdl_entries[__last_idx];
                                    if !::kdl_config::fast_dom::KdlPatchScalar::matches_fast_value(
                                        &self.#ident,
                                        &__e.value,
                                        &__kdl_src[__e.val_start..__e.val_end],
                                        __e.val_quoted_or_raw,
                                        #mode,
                                    ) {
                                        __kdl_actions[__last_idx] = #tag;
                                        __kdl_any_change = true;
                                    }
                                } else if __count == 0 {
                                    #missing_attr_action
                                } else {
                                    return Ok(false);
                                }
                            }
                        });
                        replace_arms.push(quote! {
                            #tag => {
                                ::kdl_config::fast_dom::KdlPatchScalar::write_kdl_repr(&self.#ident, out, #mode);
                            }
                        });
                        append_stmts.push(quote! {
                            if (__kdl_append_mask & #bit) != 0 {
                                out.push(' ');
                                #write_key
                                out.push('=');
                                ::kdl_config::fast_dom::KdlPatchScalar::write_kdl_repr(&self.#ident, out, #mode);
                            }
                        });
                    }
                }
            }
            FieldKind::Node => {
                if field.placement.children_any {
                    return None;
                }
                named_child_fields.push(field);
            }
            FieldKind::NodeVec => {
                if field.is_option_vec {
                    return None;
                }
                if field.placement.children_any
                    || !(field.placement.child || field.placement.children)
                {
                    children_any_fields.push(field);
                } else {
                    named_children_fields.push(field);
                }
            }
            FieldKind::ValueVec | FieldKind::Flatten | FieldKind::Collection | FieldKind::Modifier => {
                return None;
            }
        }
    }

    if children_any_fields.len() > 1 {
        return None;
    }

    let mut seen_child_keys = std::collections::HashSet::<&str>::new();
    for f in &named_child_fields {
        if !seen_child_keys.insert(f.kdl_key.as_str()) {
            return None;
        }
    }
    for f in &named_children_fields {
        if !seen_child_keys.insert(f.kdl_key.as_str()) {
            return None;
        }
    }

    let rest_attrs_checks: Vec<TokenStream> = rest_attrs_fields
        .iter()
        .map(|f| {
            let ident = &f.ident;
            if f.is_arena_rest_attrs {
                quote! {
                    if !::kdl_config::fast_dom::patch_rest_attrs_slice_unchanged(
                        __kdl_entries,
                        __kdl_claimed_mask,
                        self.#ident,
                    ) {
                        return Ok(false);
                    }
                }
            } else {
                quote! {
                    if !::kdl_config::fast_dom::patch_rest_attrs_unchanged(
                        __kdl_entries,
                        __kdl_claimed_mask,
                        &self.#ident,
                    ) {
                        return Ok(false);
                    }
                }
            }
        })
        .collect();

    let rest_children_prechecks: Vec<TokenStream> = rest_children_fields
        .iter()
        .map(|f| {
            let ident = &f.ident;
            quote! {
                if !self.#ident.is_empty() {
                    return Ok(false);
                }
            }
        })
        .collect();
    let has_rest_children = !rest_children_fields.is_empty();

    let mut child_idx_decls = Vec::new();
    let mut child_match_arms = Vec::new();
    let mut child_finish_checks = Vec::new();

    for f in &named_child_fields {
        let ident = &f.ident;
        let kdl_key = &f.kdl_key;
        let seen_ident = format_ident!("__kdl_pseen_{}", ident);
        child_idx_decls.push(quote! { let mut #seen_ident = false; });
        if f.is_optional {
            child_match_arms.push(quote! {
                #kdl_key => {
                    __kdl_matched = true;
                    if #seen_ident {
                        return Ok(false);
                    }
                    #seen_ident = true;
                    let ::core::option::Option::Some(__child_val) = &self.#ident else {
                        return Ok(false);
                    };
                    if !::kdl_config::KdlUpdate::patch_stream(__child_val, cursor, &__ch, ctx, out)? {
                        return Ok(false);
                    }
                }
            });
            child_finish_checks.push(quote! {
                if self.#ident.is_some() != #seen_ident {
                    return Ok(false);
                }
            });
        } else {
            child_match_arms.push(quote! {
                #kdl_key => {
                    __kdl_matched = true;
                    if #seen_ident {
                        return Ok(false);
                    }
                    #seen_ident = true;
                    if !::kdl_config::KdlUpdate::patch_stream(&self.#ident, cursor, &__ch, ctx, out)? {
                        return Ok(false);
                    }
                }
            });
            child_finish_checks.push(quote! {
                if !#seen_ident {
                    return Ok(false);
                }
            });
        }
    }

    for f in &named_children_fields {
        let ident = &f.ident;
        let kdl_key = &f.kdl_key;
        let idx_ident = format_ident!("__kdl_pidx_{}", ident);
        child_idx_decls.push(quote! { let mut #idx_ident: usize = 0; });
        child_match_arms.push(quote! {
            #kdl_key => {
                __kdl_matched = true;
                let ::core::option::Option::Some(__elem) = self.#ident.get(#idx_ident) else {
                    return Ok(false);
                };
                #idx_ident += 1;
                if !::kdl_config::KdlUpdate::patch_stream(__elem, cursor, &__ch, ctx, out)? {
                    return Ok(false);
                }
            }
        });
        child_finish_checks.push(quote! {
            if #idx_ident != self.#ident.len() {
                return Ok(false);
            }
        });
    }

    let any_child_dispatch = if let Some(&f) = children_any_fields.first() {
        let ident = &f.ident;
        let elem_ty = crate::attrs::extract_inner_type(&f.ty)?;
        child_idx_decls.push(quote! { let mut __kdl_any_pidx: usize = 0; });
        child_finish_checks.push(quote! {
            if __kdl_any_pidx != self.#ident.len() {
                return Ok(false);
            }
        });
        let accepts_expr = if let Some(lt) = lifetime {
            quote! { <#elem_ty as ::kdl_config::KdlDecodeIn<#lt>>::accepts_node_name(__ch.name_str()) }
        } else {
            quote! { <#elem_ty as ::kdl_config::KdlDecode>::accepts_node_name(__ch.name_str()) }
        };
        quote! {
            if !__kdl_matched && #accepts_expr {
                __kdl_matched = true;
                let ::core::option::Option::Some(__elem) = self.#ident.get(__kdl_any_pidx) else {
                    return Ok(false);
                };
                __kdl_any_pidx += 1;
                if !::kdl_config::KdlUpdate::patch_stream(__elem, cursor, &__ch, ctx, out)? {
                    return Ok(false);
                }
            }
        }
    } else {
        quote! {}
    };

    let has_child_fields = !named_child_fields.is_empty()
        || !named_children_fields.is_empty()
        || !children_any_fields.is_empty();

    let children_section = if !has_child_fields && !has_rest_children {
        quote! {
            if header.open_brace_after.is_some() {
                cursor.copy_children_block_verbatim(header, out)?;
            }
        }
    } else {
        let named_match = if child_match_arms.is_empty() {
            quote! {}
        } else {
            quote! {
                match __ch.name_str() {
                    #(#child_match_arms)*
                    _ => {}
                }
            }
        };
        let unmatched_stmt = if has_rest_children {
            quote! { return Ok(false); }
        } else {
            quote! { cursor.copy_node_verbatim(&__ch, out)?; }
        };
        quote! {
            #(#rest_children_prechecks)*
            #(#child_idx_decls)*
            if header.open_brace_after.is_some() {
                while let ::core::option::Option::Some(__ch) = cursor.next_node_header(true)? {
                    let mut __kdl_matched = false;
                    #named_match
                    #any_child_dispatch
                    if !__kdl_matched {
                        #unmatched_stmt
                    }
                }
                cursor.finish_children_block(header, out)?;
            }
            #(#child_finish_checks)*
        }
    };

    let patch_body = quote! {
        if ::kdl_config::uses_legacy_fragment_keywords(ctx.config) {
            return Ok(false);
        }
        let struct_overrides = #struct_overrides;
        let struct_config = ::kdl_config::resolve_struct(ctx.config, struct_overrides);
        let __kdl_src = cursor.source();
        {
            let __kdl_entries = cursor.entries_of(header);
            if __kdl_entries.len() > 32 {
                return Ok(false);
            }
            let mut __kdl_actions: [u8; 32] = [0; 32];
            let mut __kdl_claimed_mask: u32 = 0;
            let mut __kdl_append_mask: u32 = 0;
            let mut __kdl_any_change = false;

            #(#scalar_checks)*
            #(#bool_checks)*
            #(#rest_attrs_checks)*

            if !__kdl_any_change {
                let __end = header.open_brace_after.unwrap_or(header.node_end);
                out.push_str(&__kdl_src[header.leading_start..__end]);
            } else {
                let mut __emitted = header.leading_start;
                for (__i, __e) in __kdl_entries.iter().enumerate() {
                    let __act = __kdl_actions[__i];
                    if __act == 0 {
                        continue;
                    } else if __act == 1 {
                        out.push_str(&__kdl_src[__emitted..__e.full_start]);
                        __emitted = __e.full_end;
                    } else {
                        out.push_str(&__kdl_src[__emitted..__e.val_start]);
                        match __act {
                            #(#replace_arms)*
                            _ => {}
                        }
                        __emitted = __e.val_end;
                    }
                }
                if __kdl_append_mask != 0 {
                    out.push_str(&__kdl_src[__emitted..header.after_entries]);
                    #(#append_stmts)*
                    __emitted = header.after_entries;
                }
                let __end = header.open_brace_after.unwrap_or(header.node_end);
                out.push_str(&__kdl_src[__emitted..__end]);
            }
        }
        cursor.release_entries(header);
        #children_section
        Ok(true)
    };

    let patch_body = if struct_attrs.bare_identifiers {
        quote! {
            ::kdl_config::with_bare_identifiers(|| { #patch_body })
        }
    } else {
        patch_body
    };

    Some(quote! {
        const SUPPORTS_STREAM_PATCH: bool = true;

        #[allow(clippy::result_large_err, unused_mut, unused_variables)]
        fn patch_stream<'src>(
            &self,
            cursor: &mut ::kdl_config::fast_dom::PatchCursor<'src>,
            header: &::kdl_config::fast_dom::PatchNodeHeader<'src>,
            ctx: &::kdl_config::UpdateContext,
            out: &mut ::std::string::String,
        ) -> ::core::result::Result<bool, ::kdl_config::KdlConfigError> {
            #patch_body
        }
    })
}

pub(crate) fn generate_field_update(
    field: &FieldInfo,
    struct_name: &syn::Ident,
    lifetime: Option<&syn::Lifetime>,
    struct_attrs: &StructAttrs,
    accessor: fn(&FieldInfo) -> FieldAccessor,
    reserved_child_names: &[String],
) -> TokenStream {
    if field.rest_attrs || field.rest_children {
        return quote! {};
    }
    let access = accessor(field);
    let field_name = field.ident.to_string();
    let kdl_key = field.kdl_key.clone();
    let struct_name_str = struct_name.to_string();

    if field.is_modifier {
        let update_body = generate_update_modifier(field, &access);
        return quote! {
            #update_body
            let _ = (#field_name, #kdl_key);
        };
    }

    let cond = render_condition(field, &access);
    let kind = field_kind(field);
    let render_placement = render_placement_for(struct_attrs, field, kind);
    let has_explicit_placement = field.placement.attr
        || field.placement.keyed
        || field.placement.positional.is_some()
        || field.placement.positional_list
        || field.placement.flag.is_some()
        || field.placement.value
        || field.placement.child
        || field.placement.children
        || field.placement.children_any
        || field.placement.registry;

    let update_body = if !has_explicit_placement
        && matches!(kind, FieldKind::ValueScalar | FieldKind::ValueVec)
    {
        let attr_update = generate_update_attr(field, &access);
        let value_update = generate_update_value(field, &access);
        let exhaustive_update = if matches!(kind, FieldKind::ValueVec) {
            &value_update
        } else {
            &attr_update
        };
        quote! {
            let __kdl_has_attr = node.attr_values(#kdl_key).is_some();
            let __kdl_has_child = node
                .children()
                .is_some_and(|children| children.nodes().iter().any(
                    |child| child.base_name() == #kdl_key
                ));
            if __kdl_has_attr {
                #attr_update
            } else if __kdl_has_child {
                #value_update
            } else {
                match struct_config.default_placement {
                    ::kdl_config::DefaultPlacement::Attr => {
                        #attr_update
                    }
                    ::kdl_config::DefaultPlacement::Exhaustive => {
                        #exhaustive_update
                    }
                    ::kdl_config::DefaultPlacement::Value
                    | ::kdl_config::DefaultPlacement::Child => {
                        #value_update
                    }
                }
            }
        }
    } else {
        match render_placement {
            RenderPlacement::Attr => generate_update_attr(field, &access),
            RenderPlacement::Value => generate_update_value(field, &access),
            RenderPlacement::Child => {
                generate_update_child(field, &access, &struct_name_str, lifetime, reserved_child_names)
            }
            RenderPlacement::Children => {
                generate_update_children(field, &access, &struct_name_str, lifetime, reserved_child_names)
            }
            RenderPlacement::Registry => {
                generate_update_collection(field, &access, &struct_name_str)
            }
        }
    };

    let remove_body = if !has_explicit_placement
        && matches!(kind, FieldKind::ValueScalar | FieldKind::ValueVec)
    {
        quote! {
            ::kdl_config::remove_attr_entries(node, #kdl_key);
            if let Some(children) = node.children_mut() {
                children.nodes_mut().retain(|child| child.base_name() != #kdl_key);
            }
        }
    } else {
        match render_placement {
            RenderPlacement::Attr => {
                quote! {
                    ::kdl_config::remove_attr_entries(node, #kdl_key);
                }
            }
            RenderPlacement::Value | RenderPlacement::Child | RenderPlacement::Children => {
                let extra_attr_removals = if matches!(render_placement, RenderPlacement::Child)
                    && (field.tag_attr.is_some() || !field.hoist_attrs.is_empty())
                {
                    let tag_attr = field.tag_attr.as_ref().map(|value| {
                        quote! {
                            ::kdl_config::remove_attr_entries(node, #value);
                        }
                    });
                    let hoist_removals = field.hoist_attrs.iter().map(|value| {
                        quote! {
                            ::kdl_config::remove_attr_entries(node, #value);
                        }
                    });
                    quote! {
                        #tag_attr
                        #(#hoist_removals)*
                    }
                } else {
                    quote! {}
                };
                quote! {
                    #extra_attr_removals
                    if let Some(children) = node.children_mut() {
                        children.nodes_mut().retain(|child| child.base_name() != #kdl_key);
                    }
                }
            }
            RenderPlacement::Registry => {
                let filter = match field.collection.as_ref().map(|spec| &spec.mode) {
                    Some(CollectionMode::Registry { container }) => {
                        quote! { child.base_name() != #container }
                    }
                    Some(CollectionMode::ChildrenMapNode { node }) => {
                        quote! { child.base_name() != #node }
                    }
                    Some(CollectionMode::ChildrenMapAll) | None => {
                        quote! { false }
                    }
                };
                quote! {
                    if let Some(children) = node.children_mut() {
                        children.nodes_mut().retain(|child| { #filter });
                    }
                }
            }
        }
    };

    quote! {
        if #cond {
            #update_body
        } else {
            #remove_body
        }
        let _ = (#field_name, #kdl_key);
    }
}

fn render_condition(field: &FieldInfo, accessor: &FieldAccessor) -> TokenStream {
    if let Some(ref predicate) = field.skip_serializing_if {
        let path: TokenStream = predicate.parse().unwrap_or_else(|_| {
            let ident = syn::Ident::new(predicate, proc_macro2::Span::call_site());
            quote! { #ident }
        });
        let reference = &accessor.reference;
        return quote! { !(#path(#reference)) };
    }

    let reference = &accessor.reference;
    let mut checks = Vec::<TokenStream>::new();

    if field.skip_serialize_none {
        checks.push(quote! { (#reference).is_some() });
    }

    if field.skip_serialize_empty_collections {
        if field.is_option_vec {
            checks.push(quote! { (#reference).as_ref().map_or(true, |values| !values.is_empty()) });
        } else if field.is_vec || field.is_hashmap || field.is_btreemap {
            checks.push(quote! { !(#reference).is_empty() });
        }
    }

    if checks.is_empty() {
        quote! { true }
    } else {
        quote! { #(#checks)&&* }
    }
}

/// Determine the render placement for a field during update codegen.
///
/// This intentionally differs from `render_gen::render_placement_for` for
/// collections. Updates use registry semantics to patch every collection mode,
/// while rendering dispatches on `CollectionMode` to produce its output shape.
fn render_placement_for(
    struct_attrs: &StructAttrs,
    field: &FieldInfo,
    kind: FieldKind,
) -> RenderPlacement {
    if let Some(render) = field.render {
        return render;
    }

    if let Some(collection) = field.collection.as_ref() {
        let _ = collection;
        return RenderPlacement::Registry;
    }

    if field.placement.children_any {
        if field.is_vec || field.is_option_vec {
            return RenderPlacement::Children;
        }
        return RenderPlacement::Child;
    }
    if field.placement.child {
        return RenderPlacement::Child;
    }
    if field.placement.children {
        return RenderPlacement::Children;
    }
    let is_vec_field = field.is_vec || field.is_option_vec;
    if field.placement.value && is_vec_field {
        return RenderPlacement::Value;
    }
    if field.placement.attr
        || field.placement.keyed
        || field.placement.positional.is_some()
        || field.placement.positional_list
        || field.placement.flag.is_some()
    {
        return RenderPlacement::Attr;
    }
    if field.placement.value {
        return RenderPlacement::Value;
    }

    let default_placement = struct_attrs
        .default_placement
        .unwrap_or(DefaultPlacement::Exhaustive);
    match kind {
        FieldKind::ValueScalar => RenderPlacement::Attr,
        FieldKind::ValueVec => match default_placement {
            DefaultPlacement::Attr => RenderPlacement::Attr,
            DefaultPlacement::Exhaustive | DefaultPlacement::Value | DefaultPlacement::Child => {
                RenderPlacement::Value
            }
        },
        FieldKind::Node => RenderPlacement::Child,
        FieldKind::NodeVec => RenderPlacement::Children,
        FieldKind::Flatten => RenderPlacement::Child,
        FieldKind::Collection => RenderPlacement::Children,
        FieldKind::Modifier => RenderPlacement::Child,
    }
}

fn str_update_mode(field: &FieldInfo) -> Option<u8> {
    if field.from_type.is_some() {
        return None;
    }
    if field.identifier {
        return Some(2);
    }
    let inner = if field.is_optional {
        crate::attrs::extract_inner_type(&field.ty)?
    } else {
        &field.ty
    };
    if is_borrowed_str_type(inner) {
        return Some(0);
    }
    let syn::Type::Path(tp) = inner else {
        return None;
    };
    let seg = tp.path.segments.last()?;
    if seg.ident == "String" || seg.ident == "KdlStr" {
        Some(0)
    } else if seg.ident == "Identifier" || seg.ident == "ArenaIdent" {
        Some(1)
    } else if seg.ident == "LenientIdentifier" || seg.ident == "ArenaLenientIdent" {
        Some(2)
    } else {
        None
    }
}

fn generate_update_attr(field: &FieldInfo, access: &FieldAccessor) -> TokenStream {
    let kdl_key = &field.kdl_key;

    let is_bool = field.is_bool;
    let bool_mode = field.bool_mode;
    let flag_style = field.flag_style;
    let str_mode = str_update_mode(field);

    if !is_bool {
        if field.placement.positional_list {
            let reference = &access.reference;
            let val_expr = value_from_expr(field, quote! { value.clone() });
            if field.is_option_vec {
                return quote! {
                    if let Some(values) = #reference {
                        node.entries_mut().retain(|entry| entry.name().is_some());
                        for (idx, value) in values.iter().enumerate() {
                            let __kdl_value = #val_expr;
                            ::kdl_config::update_or_insert_positional_value(node, idx, &__kdl_value);
                        }
                    } else {
                        node.entries_mut().retain(|entry| entry.name().is_some());
                    }
                };
            }
            return quote! {
                node.entries_mut().retain(|entry| entry.name().is_some());
                for (idx, value) in (#reference).iter().enumerate() {
                    let __kdl_value = #val_expr;
                    ::kdl_config::update_or_insert_positional_value(node, idx, &__kdl_value);
                }
            };
        }

        if let Some(positional) = field.placement.positional {
            let reference = &access.reference;
            if let Some(mode) = str_mode {
                if field.is_optional {
                    return quote! {
                        if let Some(value) = #reference {
                            ::kdl_config::update_or_insert_positional_str(node, #positional, ::core::convert::AsRef::<str>::as_ref(value), #mode);
                        }
                    };
                }
                return quote! {
                    ::kdl_config::update_or_insert_positional_str(node, #positional, ::core::convert::AsRef::<str>::as_ref(#reference), #mode);
                };
            }
            if field.is_optional {
                let val_expr = value_from_expr(field, quote! { value.clone() });
                return quote! {
                    if let Some(value) = #reference {
                        let __kdl_value = #val_expr;
                        ::kdl_config::update_or_insert_positional_value(node, #positional, &__kdl_value);
                    }
                };
            }
            let value = &access.value;
            let val_expr = value_from_expr(field, quote! { #value.clone() });
            return quote! {
                let __kdl_value = #val_expr;
                ::kdl_config::update_or_insert_positional_value(node, #positional, &__kdl_value);
            };
        }
    }

    let update_keyed = if field.is_vec || field.is_option_vec {
        let reference = &access.reference;
        let val_expr = value_from_expr(field, quote! { value.clone() });
        if field.is_option_vec {
            quote! {
                if let Some(values) = #reference {
                    ::kdl_config::remove_attr_entries(node, #kdl_key);
                    for value in values {
                        let __kdl_value = #val_expr;
                        let mut entry = ::kdl_config::value_to_kdl_entry(&__kdl_value);
                        entry.set_name(Some(#kdl_key.to_string()));
                        node.entries_mut().push(entry);
                    }
                } else {
                    ::kdl_config::remove_attr_entries(node, #kdl_key);
                }
            }
        } else {
            quote! {
                ::kdl_config::remove_attr_entries(node, #kdl_key);
                for value in #reference {
                    let __kdl_value = #val_expr;
                    let mut entry = ::kdl_config::value_to_kdl_entry(&__kdl_value);
                    entry.set_name(Some(#kdl_key.to_string()));
                    node.entries_mut().push(entry);
                }
            }
        }
    } else if let Some(mode) = str_mode {
        let reference = &access.reference;
        if field.is_optional {
            quote! {
                if let Some(value) = #reference {
                    ::kdl_config::update_or_insert_attr_str(node, #kdl_key, ::core::convert::AsRef::<str>::as_ref(value), #mode);
                } else {
                    ::kdl_config::remove_attr_entries(node, #kdl_key);
                }
            }
        } else {
            quote! {
                ::kdl_config::update_or_insert_attr_str(node, #kdl_key, ::core::convert::AsRef::<str>::as_ref(#reference), #mode);
            }
        }
    } else if field.is_optional {
        let reference = &access.reference;
        let val_expr = value_from_expr(field, quote! { value.clone() });
        quote! {
            if let Some(value) = #reference {
                let __kdl_value = #val_expr;
                ::kdl_config::update_or_insert_attr_value(node, #kdl_key, &__kdl_value);
            } else {
                ::kdl_config::remove_attr_entries(node, #kdl_key);
            }
        }
    } else {
        let value = &access.value;
        let val_expr = value_from_expr(field, quote! { #value.clone() });
        quote! {
            let __kdl_value = #val_expr;
            ::kdl_config::update_or_insert_attr_value(node, #kdl_key, &__kdl_value);
        }
    };

    if !is_bool {
        return update_keyed;
    }

    let reference = &access.reference;
    let bool_value = &access.bool_value;

    let bool_mode_tokens = bool_mode_tokens(bool_mode.unwrap_or(BoolMode::PresenceAndValue));
    let flag_style_tokens = flag_style_tokens(flag_style.unwrap_or(FlagStyle::Both));
    let bool_opt_expr = if field.is_optional {
        quote! { *#reference }
    } else {
        quote! { Some(#bool_value) }
    };
    let no_key = format!("no-{kdl_key}");
    let with_key = format!("with-{kdl_key}");
    let without_key = format!("without-{kdl_key}");

    quote! {
        let field_config = ::kdl_config::resolve_field(&struct_config, ::kdl_config::FieldOverrides {
            bool_mode: Some(#bool_mode_tokens),
            flag_style: Some(#flag_style_tokens),
            conflict: None,
        });
        ::kdl_config::update_bool_flag_entry(
            node,
            #kdl_key,
            #no_key,
            #with_key,
            #without_key,
            field_config.bool_mode,
            field_config.flag_style,
            #bool_opt_expr,
        );
    }
}

fn generate_update_value(field: &FieldInfo, access: &FieldAccessor) -> TokenStream {
    let val_expr_elem = value_from_expr(field, quote! { value.clone() });
    let kdl_key = &field.kdl_key;
    let child_names: Vec<&str> = std::iter::once(field.kdl_key.as_str())
        .chain(field.kdl_aliases.iter().map(String::as_str))
        .collect();
    let child_matches = quote! {
        [#(#child_names),*].contains(&child.base_name())
    };

    if field.is_vec || field.is_option_vec {
        let reference = &access.reference;
        if field.is_option_vec {
            quote! {
                if let Some(values) = #reference {
                    let mut target_child: ::core::option::Option<&mut ::kdl_config::KdlNode> = None;
                    if let Some(children) = node.children_mut() {
                        for child in children.nodes_mut().iter_mut() {
                            if #child_matches {
                                target_child = Some(child);
                                break;
                            }
                        }
                    }
                    if target_child.is_none() {
                        let new_child = ::kdl_config::new_kdl_node_with_config(#kdl_key, ctx.config);
                        let children = node.ensure_children();
                        children.nodes_mut().push(new_child);
                        let last = children.nodes().len() - 1;
                        target_child = children.nodes_mut().get_mut(last);
                    }
                    if let Some(child) = target_child {
                        child.entries_mut().retain(|entry| entry.name().is_none());
                        child.entries_mut().clear();
                        for value in values {
                            let __kdl_value = #val_expr_elem;
                            child.entries_mut().push(::kdl_config::value_to_kdl_entry(&__kdl_value));
                        }
                    }
                } else {
                    if let Some(children) = node.children_mut() {
                        children.nodes_mut().retain(|child| !(#child_matches));
                    }
                }
            }
        } else {
            quote! {
                if (#reference).is_empty() {
                    if let Some(children) = node.children_mut() {
                        children.nodes_mut().retain(|child| !(#child_matches));
                    }
                } else {
                let mut target_child: ::core::option::Option<&mut ::kdl_config::KdlNode> = None;
                if let Some(children) = node.children_mut() {
                    for child in children.nodes_mut().iter_mut() {
                        if #child_matches {
                            target_child = Some(child);
                            break;
                        }
                    }
                }
                if target_child.is_none() {
                    let new_child = ::kdl_config::new_kdl_node_with_config(#kdl_key, ctx.config);
                    let children = node.ensure_children();
                    children.nodes_mut().push(new_child);
                    let last = children.nodes().len() - 1;
                    target_child = children.nodes_mut().get_mut(last);
                }
                if let Some(child) = target_child {
                    child.entries_mut().retain(|entry| entry.name().is_none());
                    child.entries_mut().clear();
                    for value in #reference {
                        let __kdl_value = #val_expr_elem;
                        child.entries_mut().push(::kdl_config::value_to_kdl_entry(&__kdl_value));
                    }
                }
                }
            }
        }
    } else if field.is_optional {
        let reference = &access.reference;
        quote! {
            if let Some(value) = #reference {
                let mut target_child: ::core::option::Option<&mut ::kdl_config::KdlNode> = None;
                if let Some(children) = node.children_mut() {
                    for child in children.nodes_mut().iter_mut() {
                        if #child_matches {
                            target_child = Some(child);
                            break;
                        }
                    }
                }
                if target_child.is_none() {
                    let new_child = ::kdl_config::new_kdl_node_with_config(#kdl_key, ctx.config);
                    let children = node.ensure_children();
                    children.nodes_mut().push(new_child);
                    let last = children.nodes().len() - 1;
                    target_child = children.nodes_mut().get_mut(last);
                }
                if let Some(child) = target_child {
                    child.entries_mut().retain(|entry| entry.name().is_none());
                    child.entries_mut().clear();
                    let __kdl_value = #val_expr_elem;
                    child.entries_mut().push(::kdl_config::value_to_kdl_entry(&__kdl_value));
                }
            } else {
                if let Some(children) = node.children_mut() {
                    children.nodes_mut().retain(|child| !(#child_matches));
                }
            }
        }
    } else {
        let value = &access.value;
        let val_expr_owned = value_from_expr(field, quote! { #value.clone() });
        quote! {
            let mut target_child: ::core::option::Option<&mut ::kdl_config::KdlNode> = None;
            if let Some(children) = node.children_mut() {
                for child in children.nodes_mut().iter_mut() {
                    if #child_matches {
                        target_child = Some(child);
                        break;
                    }
                }
            }
            if target_child.is_none() {
                let new_child = ::kdl_config::new_kdl_node_with_config(#kdl_key, ctx.config);
                let children = node.ensure_children();
                children.nodes_mut().push(new_child);
                let last = children.nodes().len() - 1;
                target_child = children.nodes_mut().get_mut(last);
            }
            if let Some(child) = target_child {
                child.entries_mut().retain(|entry| entry.name().is_none());
                child.entries_mut().clear();
                let __kdl_value = #val_expr_owned;
                child.entries_mut().push(::kdl_config::value_to_kdl_entry(&__kdl_value));
            }
        }
    }
}

fn generate_update_modifier(field: &FieldInfo, access: &FieldAccessor) -> TokenStream {
    let cond = render_condition(field, access);
    let modifier_expr = if field.is_optional {
        let reference = &access.reference;
        quote! { (*#reference).unwrap_or(::kdl_config::Modifier::Inherit) }
    } else {
        let value = &access.value;
        quote! { #value }
    };

    quote! {
        if #cond {
            let modifier = #modifier_expr;
            let base = node.base_name().to_string();
            let name = match modifier {
                ::kdl_config::Modifier::Inherit => base,
                ::kdl_config::Modifier::Append => format!("+{}", base),
                ::kdl_config::Modifier::Remove => format!("-{}", base),
                ::kdl_config::Modifier::Replace => format!("!{}", base),
                ::kdl_config::Modifier::Flatten => format!("~{}", base),
            };
            ::kdl_config::set_kdl_node_name_with_config(node, name, ctx.config);
        } else {
            let base = node.base_name().to_string();
            ::kdl_config::set_kdl_node_name_with_config(node, base, ctx.config);
        }
    }
}

fn generate_update_child(
    field: &FieldInfo,
    access: &FieldAccessor,
    struct_name: &str,
    lifetime: Option<&syn::Lifetime>,
    reserved_child_names: &[String],
) -> TokenStream {
    let kdl_key = &field.kdl_key;
    let child_names: Vec<&str> = std::iter::once(field.kdl_key.as_str())
        .chain(field.kdl_aliases.iter().map(String::as_str))
        .collect();
    let child_matches = if field.placement.children_any {
        let value_ty = if field.is_optional {
            field
                .inner_type()
                .expect("Option<T> child field has an inner type")
        } else {
            &field.ty
        };
        let accepts = if let Some(lt) = lifetime {
            quote! { <#value_ty as ::kdl_config::KdlDecodeIn<#lt>>::accepts_node_name(child.base_name()) }
        } else {
            quote! { <#value_ty as ::kdl_config::KdlDecode>::accepts_node_name(child.base_name()) }
        };
        quote! {
            #accepts
                && ![#(#reserved_child_names),*].contains(&child.base_name())
        }
    } else {
        quote! { [#(#child_names),*].contains(&child.base_name()) }
    };
    let tagged_child = field.tag_attr.is_some() || !field.hoist_attrs.is_empty();

    if tagged_child {
        let tag_attr = field.tag_attr.as_ref().map(|value| quote! { #value });
        let hoist_attrs: Vec<TokenStream> = field
            .hoist_attrs
            .iter()
            .map(|value| quote! { #value })
            .collect();
        let canonicalize_child = {
            let hoist_parent = hoist_attrs.iter().map(|attr| {
                quote! {
                    ::kdl_config::remove_attr_entries(node, #attr);
                    if rendered_child.has_attr(#attr) {
                        let values: ::std::vec::Vec<::kdl_config::Value> = rendered_child.attr_values(#attr).cloned().collect();
                        for value in values {
                            ::kdl_config::update_or_insert_attr_value(node, #attr, &value);
                        }
                        rendered_child = rendered_child.without_attr(#attr);
                    }
                }
            });
            let tag_parent = if let Some(tag_attr) = tag_attr {
                quote! {
                    ::kdl_config::remove_attr_entries(node, #tag_attr);
                    if rendered_child.has_attr(#tag_attr) {
                        let values: ::std::vec::Vec<::kdl_config::Value> = rendered_child.attr_values(#tag_attr).cloned().collect();
                        for value in values {
                            ::kdl_config::update_or_insert_attr_value(node, #tag_attr, &value);
                        }
                        rendered_child = rendered_child.without_attr(#tag_attr);
                    }
                }
            } else {
                quote! {}
            };
            quote! {
                #tag_parent
                #(#hoist_parent)*
            }
        };

        if field.is_optional {
            let reference = &access.reference;
            let remove_tag_attr = if let Some(tag_attr) = field.tag_attr.as_ref() {
                quote! { ::kdl_config::remove_attr_entries(node, #tag_attr); }
            } else {
                quote! {}
            };
            let remove_hoist_attrs = field.hoist_attrs.iter().map(|attr| {
                quote! { ::kdl_config::remove_attr_entries(node, #attr); }
            });
            return quote! {
                if let Some(value) = #reference {
                    let mut rendered_child = ::kdl_config::KdlRender::render_node(value, #kdl_key);
                    #canonicalize_child

                    let child_is_empty = rendered_child.args().is_empty()
                        && rendered_child.attrs().is_empty()
                        && rendered_child.children().is_empty();

                    if child_is_empty {
                        if let Some(children) = node.children_mut() {
                            children.nodes_mut().retain(|child| !(#child_matches));
                        }
                    } else {
                        let rendered = ::kdl_config::render_node(&rendered_child);
                        let doc: ::kdl_config::KdlDocument = rendered.parse().map_err(|e: ::kdl_config::kdl::KdlError| {
                            ::kdl_config::KdlConfigError::custom(#struct_name, e.to_string())
                        })?;
                        let new_node = doc.nodes()[0].clone();

                        let mut target_child: ::core::option::Option<&mut ::kdl_config::KdlNode> = None;
                        if let Some(children) = node.children_mut() {
                            for child in children.nodes_mut().iter_mut() {
                                if #child_matches {
                                    target_child = Some(child);
                                    break;
                                }
                            }
                        }
                        if let Some(child) = target_child {
                            *child = new_node;
                        } else {
                            node.ensure_children().nodes_mut().push(new_node);
                        }
                    }
                } else {
                    #remove_tag_attr
                    #(#remove_hoist_attrs)*
                    if let Some(children) = node.children_mut() {
                        children.nodes_mut().retain(|child| !(#child_matches));
                    }
                }
            };
        }

        let value = &access.value;
        return quote! {
            let mut rendered_child = ::kdl_config::KdlRender::render_node(&#value, #kdl_key);
            #canonicalize_child

            let child_is_empty = rendered_child.args().is_empty()
                && rendered_child.attrs().is_empty()
                && rendered_child.children().is_empty();

            if child_is_empty {
                if let Some(children) = node.children_mut() {
                    children.nodes_mut().retain(|child| !(#child_matches));
                }
            } else {
                let rendered = ::kdl_config::render_node(&rendered_child);
                let doc: ::kdl_config::KdlDocument = rendered.parse().map_err(|e: ::kdl_config::kdl::KdlError| {
                    ::kdl_config::KdlConfigError::custom(#struct_name, e.to_string())
                })?;
                let new_node = doc.nodes()[0].clone();

                let mut target_child: ::core::option::Option<&mut ::kdl_config::KdlNode> = None;
                if let Some(children) = node.children_mut() {
                    for child in children.nodes_mut().iter_mut() {
                        if #child_matches {
                            target_child = Some(child);
                            break;
                        }
                    }
                }
                if let Some(child) = target_child {
                    *child = new_node;
                } else {
                    node.ensure_children().nodes_mut().push(new_node);
                }
            }
        };
    }

    if field.is_optional {
        let reference = &access.reference;
        quote! {
            if let Some(value) = #reference {
                let mut target_child: ::core::option::Option<&mut ::kdl_config::KdlNode> = None;
                if let Some(children) = node.children_mut() {
                    for child in children.nodes_mut().iter_mut() {
                        if #child_matches {
                            target_child = Some(child);
                            break;
                        }
                    }
                }
                if let Some(child) = target_child {
                    value.update(child, ctx)?;
                } else {
                    let rendered = ::kdl_config::to_kdl(value, #kdl_key);
                    let doc: ::kdl_config::KdlDocument = rendered.parse().map_err(|e: ::kdl_config::kdl::KdlError| {
                        ::kdl_config::KdlConfigError::custom(#struct_name, e.to_string())
                    })?;
                    let new_node = doc.nodes()[0].clone();
                    node.ensure_children().nodes_mut().push(new_node);
                }
            } else if let Some(children) = node.children_mut() {
                children.nodes_mut().retain(|child| !(#child_matches));
            }
        }
    } else {
        let value = &access.value;
        let reference = &access.reference;
        quote! {
            let mut target_child: ::core::option::Option<&mut ::kdl_config::KdlNode> = None;
            if let Some(children) = node.children_mut() {
                for child in children.nodes_mut().iter_mut() {
                    if #child_matches {
                        target_child = Some(child);
                        break;
                    }
                }
            }
            if let Some(child) = target_child {
                #value.update(child, ctx)?;
            } else {
                let rendered = ::kdl_config::to_kdl(#reference, #kdl_key);
                let doc: ::kdl_config::KdlDocument = rendered.parse().map_err(|e: ::kdl_config::kdl::KdlError| {
                    ::kdl_config::KdlConfigError::custom(#struct_name, e.to_string())
                })?;
                let new_node = doc.nodes()[0].clone();
                node.ensure_children().nodes_mut().push(new_node);
            }
        }
    }
}

fn generate_update_children(
    field: &FieldInfo,
    access: &FieldAccessor,
    struct_name: &str,
    lifetime: Option<&syn::Lifetime>,
    reserved_child_names: &[String],
) -> TokenStream {
    let kdl_key = &field.kdl_key;
    let child_names: Vec<&str> = std::iter::once(field.kdl_key.as_str())
        .chain(field.kdl_aliases.iter().map(String::as_str))
        .collect();
    let children_any = field.placement.children_any;
    let filter_expr = if children_any {
        let element_ty = if field.is_option_vec {
            field
                .inner_type()
                .and_then(crate::attrs::extract_inner_type)
                .expect("Option<Vec<T>> has an element type")
        } else {
            field.inner_type().expect("Vec<T> has an element type")
        };
        let accepts = if let Some(lt) = lifetime {
            quote! { <#element_ty as ::kdl_config::KdlDecodeIn<#lt>>::accepts_node_name(child.base_name()) }
        } else {
            quote! { <#element_ty as ::kdl_config::KdlDecode>::accepts_node_name(child.base_name()) }
        };
        quote! {
            #accepts
                && ![#(#reserved_child_names),*].contains(&child.base_name())
        }
    } else {
        quote! { [#(#child_names),*].contains(&child.base_name()) }
    };

    let in_place_update = |values_expr: TokenStream| {
        quote! {
            let mut __kdl_val_iter = (#values_expr).iter();
            let mut __kdl_extra_children = false;
            if let Some(children) = node.children_mut() {
                for child in children.nodes_mut().iter_mut() {
                    if #filter_expr {
                        if let Some(value) = __kdl_val_iter.next() {
                            value.update(child, ctx)?;
                        } else {
                            __kdl_extra_children = true;
                        }
                    }
                }
                if __kdl_extra_children {
                    let __kdl_keep_count = (#values_expr).len();
                    let mut __kdl_seen = 0usize;
                    children.nodes_mut().retain(|child| {
                        if #filter_expr {
                            __kdl_seen += 1;
                            __kdl_seen <= __kdl_keep_count
                        } else {
                            true
                        }
                    });
                }
            }
            for value in __kdl_val_iter {
                let new_node = ::kdl_config::KdlEncode::encode(value, #kdl_key);
                node.ensure_children().nodes_mut().push(new_node);
            }
            let _ = #struct_name;
        }
    };

    if field.is_option_vec {
        let reference = &access.reference;
        let body = in_place_update(quote! { values });
        quote! {
            if let Some(values) = #reference {
                #body
            } else if let Some(children) = node.children_mut() {
                children.nodes_mut().retain(|child| !(#filter_expr));
            }
        }
    } else {
        let reference = &access.reference;
        in_place_update(quote! { #reference })
    }
}

fn reserved_child_names(fields: &[FieldInfo]) -> Vec<String> {
    let mut names = Vec::new();
    for field in fields.iter().filter(|field| {
        !field.is_skipped
            && !field.rest_attrs
            && !field.rest_children
            && !field.placement.children_any
    }) {
        match field_kind(field) {
            FieldKind::Node | FieldKind::NodeVec => {
                names.push(field.kdl_key.clone());
                names.extend(field.kdl_aliases.iter().cloned());
            }
            FieldKind::ValueScalar | FieldKind::ValueVec if field.placement.value => {
                names.push(field.kdl_key.clone());
                names.extend(field.kdl_aliases.iter().cloned());
            }
            FieldKind::Collection => {
                if let Some(collection) = &field.collection {
                    match &collection.mode {
                        CollectionMode::Registry { container } => names.push(container.clone()),
                        CollectionMode::ChildrenMapNode { node } => names.push(node.clone()),
                        CollectionMode::ChildrenMapAll => {}
                    }
                }
            }
            _ => {}
        }
    }
    names.sort();
    names.dedup();
    names
}

fn generate_update_collection(
    field: &FieldInfo,
    access: &FieldAccessor,
    struct_name: &str,
) -> TokenStream {
    let field_name = field.ident.to_string();
    let collection = field.collection.as_ref().expect("collection spec");
    let (container, map_node, all_children) = match &collection.mode {
        CollectionMode::Registry { container } => (Some(container.clone()), None, false),
        CollectionMode::ChildrenMapNode { node } => (None, Some(node.clone()), false),
        CollectionMode::ChildrenMapAll => (None, None, true),
    };
    let container_expr = container.as_ref().map(|s| quote! { #s });
    let map_node_expr = map_node.as_ref().map(|s| quote! { #s });
    let selector = &collection.selector;
    let (key_ty, is_registry) = if matches!(collection.mode, CollectionMode::Registry { .. }) {
        let key_ty = if field.is_hashmap {
            crate::attrs::extract_hashmap_types(&field.ty)
                .map(|(key_ty, _)| key_ty)
                .expect("registry requires HashMap")
        } else if field.is_btreemap {
            crate::attrs::extract_btreemap_types(&field.ty)
                .map(|(key_ty, _)| key_ty)
                .expect("registry requires BTreeMap")
        } else {
            crate::attrs::extract_registry_vec_types(&field.ty)
                .map(|(key_ty, _, _)| key_ty)
                .expect("registry vec requires String, Identifier, or LenientIdentifier keys")
        };
        (Some(key_ty.clone()), true)
    } else {
        let (_kind, key_ty, _val_ty) = crate::attrs::extract_children_map_types(&field.ty)
            .expect("children_map requires HashMap<K, V>, BTreeMap<K, V>, or Vec<(K, V)>");
        (Some(key_ty.clone()), false)
    };
    let is_hashmap = field.is_hashmap || field.is_btreemap;
    let is_option_vec = field.is_option_vec;

    let filter = if all_children {
        quote! { true }
    } else if let Some(container) = container_expr.as_ref() {
        quote! { child.base_name() == #container }
    } else if let Some(node_name) = map_node_expr.as_ref() {
        quote! { child.base_name() == #node_name }
    } else {
        quote! { true }
    };

    let key_extract = generate_collection_key_extract(
        selector,
        struct_name,
        &field_name,
        key_ty.as_ref(),
        is_registry,
    );
    let key_set_child = generate_collection_key_set(selector, quote! { child });
    let key_set_new = generate_collection_key_set(selector, quote! { &mut new_node });

    let insert_render = match &collection.mode {
        CollectionMode::Registry { container } => {
            quote! {
                let rendered = ::kdl_config::to_kdl(value, #container);
            }
        }
        CollectionMode::ChildrenMapNode { node } => {
            quote! {
                let rendered = ::kdl_config::to_kdl(value, #node);
            }
        }
        CollectionMode::ChildrenMapAll => {
            quote! {
                let node_name = key.to_string();
                let rendered = ::kdl_config::to_kdl(value, &node_name);
            }
        }
    };

    let update_existing = quote! {
        if let Some(children) = node.children_mut() {
            if let Some(child) = children.nodes_mut().get_mut(idx) {
                used[idx] = true;
                #key_set_child
                value.update(child, ctx)?;
            }
        }
    };

    let insert_new = quote! {
        #insert_render
        let doc: ::kdl_config::KdlDocument = rendered.parse().map_err(|e: ::kdl_config::kdl::KdlError| {
            ::kdl_config::KdlConfigError::custom(#struct_name, e.to_string())
        })?;
        let mut new_node = doc.nodes()[0].clone();
        #key_set_new
        node.ensure_children().nodes_mut().push(new_node);
        used.push(true);
    };

    let iter_body = quote! {
        let mut found_idx: ::core::option::Option<usize> = None;
        if let Some(children) = node.children_mut() {
            for (idx, child) in children.nodes_mut().iter_mut().enumerate() {
                if used.get(idx).copied().unwrap_or(false) {
                    continue;
                }
                if !(#filter) {
                    continue;
                }
                if let Some(existing_key) = { #key_extract } {
                    if &existing_key == key {
                        found_idx = Some(idx);
                        break;
                    }
                }
            }
        }
        if let Some(idx) = found_idx {
            #update_existing
        } else {
            #insert_new
        }
    };

    let reference = &access.reference;
    let update_entries = if is_hashmap {
        quote! {
            let reference = #reference;
            for (key, value) in reference.iter() {
                #iter_body
            }
        }
    } else if is_option_vec {
        quote! {
            if let Some(entries) = #reference {
                for (key, value) in entries {
                    #iter_body
                }
            }
        }
    } else {
        quote! {
            let reference = #reference;
            for (key, value) in reference.iter() {
                #iter_body
            }
        }
    };

    quote! {
        let mut used: ::std::vec::Vec<bool> = Vec::new();
        if let Some(children) = node.children_mut() {
            used = vec![false; children.nodes().len()];
        }

        #update_entries

        if let Some(children) = node.children_mut() {
            let mut idx = 0usize;
            while idx < children.nodes().len() {
                if used.get(idx).copied().unwrap_or(false) {
                    idx += 1;
                    continue;
                }
                let remove = {
                    let child = &children.nodes()[idx];
                    #filter
                };
                if remove {
                    children.nodes_mut().remove(idx);
                } else {
                    idx += 1;
                }
            }
        }
    }
}

fn generate_collection_key_extract(
    selector: &SelectorAst,
    struct_name: &str,
    field_name: &str,
    key_ty: Option<&syn::Type>,
    is_registry: bool,
) -> TokenStream {
    let key_ty_tokens = key_ty.map(|ty| quote! { #ty });
    match selector {
        SelectorAst::Arg(index) => {
            let idx = *index as usize;
            if let Some(key_ty) = key_ty_tokens {
                quote! {
                    child.arg(#idx)
                        .and_then(|v| ::kdl_config::convert_value_checked::<#key_ty>(
                            v,
                            #struct_name,
                            #field_name,
                            #field_name,
                            ::kdl_config::Placement::Children,
                        ).ok())
                }
            } else {
                quote! { None }
            }
        }
        SelectorAst::Attr(name) => {
            if let Some(key_ty) = key_ty_tokens {
                quote! {
                    child
                        .attr_values(#name)
                        .and_then(|vals| if vals.len() == 1 {
                            ::kdl_config::convert_value_checked::<#key_ty>(
                                &vals[0],
                                #struct_name,
                                #field_name,
                                #field_name,
                                ::kdl_config::Placement::Children,
                            ).ok()
                        } else { None })
                }
            } else {
                quote! { None }
            }
        }
        SelectorAst::Name => {
            if is_registry {
                quote! { None }
            } else if let Some(key_ty) = key_ty_tokens {
                quote! {
                    ::kdl_config::convert_value_checked::<#key_ty>(
                        &::kdl_config::KdlValue::String(child.base_name().to_string()),
                        #struct_name,
                        #field_name,
                        #field_name,
                        ::kdl_config::Placement::Children,
                    ).ok()
                }
            } else {
                quote! { None }
            }
        }
        SelectorAst::Func(path) => {
            let key_fn: TokenStream = path.parse().unwrap_or_else(|_| {
                let ident = syn::Ident::new(path, proc_macro2::Span::call_site());
                quote! { #ident }
            });
            quote! { #key_fn(child).ok() }
        }
        SelectorAst::Any(selectors) => {
            let attempts: Vec<TokenStream> = selectors
                .iter()
                .map(|sel| {
                    generate_collection_key_extract(
                        sel,
                        struct_name,
                        field_name,
                        key_ty,
                        is_registry,
                    )
                })
                .collect();
            quote! {
                {
                    let mut result = None;
                    #(
                        if result.is_none() {
                            result = { #attempts };
                        }
                    )*
                    result
                }
            }
        }
    }
}

fn generate_collection_key_set(selector: &SelectorAst, target: TokenStream) -> TokenStream {
    match selector {
        SelectorAst::Arg(index) => {
            let idx = *index as usize;
            quote! {
                let __kdl_value = ::kdl_config::Value::from(key.clone());
                ::kdl_config::update_or_insert_positional_value(#target, #idx, &__kdl_value);
            }
        }
        SelectorAst::Attr(name) => {
            quote! {
                let __kdl_value = ::kdl_config::Value::from(key.clone());
                ::kdl_config::update_or_insert_attr_value(#target, #name, &__kdl_value);
            }
        }
        SelectorAst::Name => {
            quote! {
                ::kdl_config::set_kdl_node_name_with_config(#target, key.to_string(), ctx.config);
            }
        }
        SelectorAst::Func(_) => {
            quote! {}
        }
        SelectorAst::Any(_) => {
            quote! {}
        }
    }
}

fn bool_mode_tokens(mode: BoolMode) -> TokenStream {
    match mode {
        BoolMode::PresenceAndValue => quote! { ::kdl_config::BoolMode::PresenceAndValue },
        BoolMode::ValueOnly => quote! { ::kdl_config::BoolMode::ValueOnly },
        BoolMode::PresenceOnly => quote! { ::kdl_config::BoolMode::PresenceOnly },
    }
}

fn flag_style_tokens(style: FlagStyle) -> TokenStream {
    match style {
        FlagStyle::Both => quote! { ::kdl_config::FlagStyle::Both },
        FlagStyle::ValueNo => quote! { ::kdl_config::FlagStyle::ValueNo },
        FlagStyle::WithWithout => quote! { ::kdl_config::FlagStyle::WithWithout },
    }
}
