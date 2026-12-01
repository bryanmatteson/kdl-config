use proc_macro2::TokenStream;
use quote::{format_ident, quote};
use std::collections::BTreeMap;
use syn::Ident;

use crate::attrs::{
    BoolMode, ChildrenMapKind, CollectionMode, ConflictPolicy, DefaultLiteral, DefaultPlacement,
    DefaultSpec, FieldInfo, FieldKind, FlagStyle, InjectOpt, SelectorAst, StructAttrs,
    ValidationRule, extract_children_map_types, extract_hashmap_types, extract_inner_type,
    field_kind, is_bool_type, is_borrowed_str_type, is_numeric_type, is_string_type,
};

pub fn generate_parse_impl(
    struct_name: &Ident,
    struct_attrs: &StructAttrs,
    fields: &[FieldInfo],
    skipped_fields: &[Ident],
    skipped_infos: &[FieldInfo],
) -> TokenStream {
    let struct_name_str = struct_name.to_string();
    let expected_node_name = struct_attrs.resolved_node_name(&struct_name_str);

    let positional_list_fields: Vec<&FieldInfo> = fields
        .iter()
        .filter(|field| field.placement.positional_list && !field.is_skipped)
        .collect();
    let positional_index_fields: Vec<&FieldInfo> = fields
        .iter()
        .filter(|field| field.placement.positional.is_some() && !field.is_skipped)
        .collect();

    if positional_list_fields.len() > 1 {
        return quote! { compile_error!("only one positional list field is allowed per struct"); };
    }
    if !positional_list_fields.is_empty() && !positional_index_fields.is_empty() {
        return quote! { compile_error!("positional list fields cannot be combined with indexed positional fields"); };
    }

    let validate_name = if let Some(ref node_name) = expected_node_name {
        quote! {
            if !ctx.allow_any_name && node.name_str() != #node_name {
                return Err(::kdl_config::KdlConfigError::node_name_mismatch(
                    #struct_name_str,
                    #node_name,
                    node.name_str(),
                ));
            }
        }
    } else {
        quote! {}
    };
    let accepts_node_name = if let Some(ref node_name) = expected_node_name {
        quote! {
            fn accepts_node_name(name: &str) -> bool {
                name == #node_name
            }
        }
    } else {
        quote! {}
    };

    let struct_overrides = generate_struct_overrides(struct_attrs);

    let ordinary_field_parsers = fields
        .iter()
        .filter(|field| !field.rest_attrs && !field.rest_children && !field.placement.children_any);
    let catch_all_field_parsers = fields
        .iter()
        .filter(|field| !field.rest_attrs && !field.rest_children && field.placement.children_any);
    let field_parsers: Vec<TokenStream> = ordinary_field_parsers
        .chain(catch_all_field_parsers)
        .map(|field| generate_field_parser(field, &struct_name_str))
        .collect();
    let rest_captures: Vec<TokenStream> = fields
        .iter()
        .filter_map(|field| {
            let ident = &field.ident;
            if field.rest_attrs {
                Some(quote! {
                    let #ident = ::kdl_config::capture_rest_attrs(node, &mut claims);
                })
            } else if field.rest_children {
                Some(quote! {
                    let #ident = ::kdl_config::capture_rest_children(node, &mut claims);
                })
            } else {
                None
            }
        })
        .collect();

    let skip_marks: Vec<TokenStream> = skipped_infos
        .iter()
        .map(|field| generate_skip_marks(field, &struct_name_str))
        .collect();

    let field_names: Vec<&Ident> = fields.iter().map(|f| &f.ident).collect();

    let mut valid_attr_keys: Vec<String> = fields
        .iter()
        .filter(|f| !f.is_skipped && !f.rest_attrs && !f.rest_children)
        .filter(|f| matches!(field_kind(f), FieldKind::ValueScalar | FieldKind::ValueVec))
        .flat_map(|f| std::iter::once(f.kdl_key.clone()).chain(f.kdl_aliases.iter().cloned()))
        .collect();
    for field in fields
        .iter()
        .filter(|f| !f.is_skipped && !f.rest_attrs && !f.rest_children)
    {
        if let Some(tag_attr) = field.tag_attr.as_ref() {
            valid_attr_keys.push(tag_attr.clone());
        }
        valid_attr_keys.extend(field.hoist_attrs.iter().cloned());
    }
    valid_attr_keys.sort();
    valid_attr_keys.dedup();
    let valid_child_names: Vec<String> = fields
        .iter()
        .filter(|f| !f.is_skipped && !f.rest_attrs && !f.rest_children)
        .filter(|f| {
            matches!(
                field_kind(f),
                FieldKind::Node | FieldKind::NodeVec | FieldKind::Flatten | FieldKind::Collection
            )
        })
        .flat_map(|f| std::iter::once(f.kdl_key.clone()).chain(f.kdl_aliases.iter().cloned()))
        .collect();

    let mut alias_to_key: BTreeMap<String, String> = BTreeMap::new();
    for field in fields
        .iter()
        .filter(|f| !f.is_skipped && !f.rest_attrs && !f.rest_children)
    {
        for alias in &field.kdl_aliases {
            if alias == &field.kdl_key {
                continue;
            }
            match alias_to_key.get(alias) {
                Some(existing) if existing != &field.kdl_key => {
                    let msg = format!(
                        "alias '{alias}' is assigned to multiple fields ('{existing}' and '{}')",
                        field.kdl_key
                    );
                    return quote! { compile_error!(#msg); };
                }
                _ => {
                    alias_to_key.insert(alias.clone(), field.kdl_key.clone());
                }
            }
        }
    }
    let alias_pairs: Vec<(String, String)> = alias_to_key.into_iter().collect();
    let mut attr_claims: BTreeMap<String, String> = BTreeMap::new();
    for field in fields
        .iter()
        .filter(|f| !f.is_skipped && !f.rest_attrs && !f.rest_children)
    {
        if matches!(
            field_kind(field),
            FieldKind::ValueScalar | FieldKind::ValueVec
        ) {
            for key in
                std::iter::once(field.kdl_key.clone()).chain(field.kdl_aliases.iter().cloned())
            {
                match attr_claims.get(&key) {
                    Some(existing) if existing != &field.kdl_key => {
                        let msg = format!(
                            "attribute '{key}' is claimed by multiple fields ('{existing}' and '{}')",
                            field.kdl_key
                        );
                        return quote! { compile_error!(#msg); };
                    }
                    _ => {
                        attr_claims.insert(key, field.kdl_key.clone());
                    }
                }
            }
        }

        let tagged_owner = format!("tagged child '{}'", field.kdl_key);
        if let Some(tag_attr) = field.tag_attr.as_ref() {
            match attr_claims.get(tag_attr) {
                Some(existing) if existing != &tagged_owner => {
                    let msg = format!(
                        "attribute '{tag_attr}' is claimed by multiple fields ('{existing}' and '{tagged_owner}')"
                    );
                    return quote! { compile_error!(#msg); };
                }
                _ => {
                    attr_claims.insert(tag_attr.clone(), tagged_owner.clone());
                }
            }
        }
        for hoist_attr in &field.hoist_attrs {
            match attr_claims.get(hoist_attr) {
                Some(existing) if existing != &tagged_owner => {
                    let msg = format!(
                        "attribute '{hoist_attr}' is claimed by multiple fields ('{existing}' and '{tagged_owner}')"
                    );
                    return quote! { compile_error!(#msg); };
                }
                _ => {
                    attr_claims.insert(hoist_attr.clone(), tagged_owner.clone());
                }
            }
        }
    }
    let alias_node_setup = if alias_pairs.is_empty() {
        quote! {}
    } else {
        let aliases = alias_pairs
            .iter()
            .map(|(alias, key)| quote! { (#alias, #key) });
        quote! {
            let __kdl_alias_node = ::kdl_config::helpers::canonicalize_node_aliases_cow(
                node,
                &[#(#aliases),*],
            );
            let node: &::kdl_config::KdlNode = __kdl_alias_node.as_ref();
        }
    };

    let cross_field_validations = generate_cross_field_validations(fields, &struct_name_str);
    let struct_validations = generate_struct_validations(struct_attrs, &struct_name_str);
    let post_decode = generate_post_decode_hook(struct_attrs, &struct_name_str);
    let expand_fragments = struct_attrs.fragments.unwrap_or(true);

    let fast_decode_methods = try_generate_fast_decode_pair(
        struct_attrs,
        &struct_name_str,
        expected_node_name.as_deref(),
        fields,
        skipped_fields,
        skipped_infos,
        &valid_attr_keys,
        &valid_child_names,
        &post_decode,
    );

    if let Some((decode_fast_fn, decode_lazy_fn, decode_stream_fn)) = fast_decode_methods {
        return quote! {
            #[automatically_derived]
            impl ::kdl_config::KdlDecode for #struct_name {
                const EXPAND_FRAGMENTS: bool = #expand_fragments;

                #accepts_node_name

                #[allow(clippy::result_large_err)]
                fn decode(node: &::kdl_config::KdlNode, ctx: &::kdl_config::DecodeContext) -> ::core::result::Result<Self, ::kdl_config::KdlConfigError> {
                    let lazy = ::kdl_config::fast_dom::KdlLazyContext::new(ctx);
                    Self::decode_kdl_lazy(node, &lazy)
                }

                #decode_fast_fn
                #decode_lazy_fn
                #decode_stream_fn
            }
        };
    }

    quote! {
        #[automatically_derived]
        impl ::kdl_config::KdlDecode for #struct_name {
            const EXPAND_FRAGMENTS: bool = #expand_fragments;

            #accepts_node_name

            #[allow(clippy::result_large_err)]
            fn decode(node: &::kdl_config::KdlNode, ctx: &::kdl_config::DecodeContext) -> ::core::result::Result<Self, ::kdl_config::KdlConfigError> {
                let result = (|| {
                    use ::kdl_config::KdlNodeExt as _;
                    #validate_name
                    #alias_node_setup
                    let struct_overrides = #struct_overrides;
                    let struct_config = ::kdl_config::resolve_struct(ctx.config, struct_overrides);
                    let mut claims = ::kdl_config::helpers::Claims::new();
                    let mut __kdl_validation_errors: Vec<::kdl_config::KdlConfigError> = Vec::new();

                    #(#field_parsers)*
                    #(#skip_marks)*
                    #(#rest_captures)*

                    if struct_config.deny_unknown {
                        claims.check_unknowns(node, #struct_name_str, &[#(#valid_attr_keys),*], &[#(#valid_child_names),*])?;
                    }

                    #cross_field_validations

                    // Flush collected validation errors before constructing the struct.
                    if let Some(err) = ::kdl_config::KdlConfigError::from_validation_errors(#struct_name_str, __kdl_validation_errors) {
                        return Err(err);
                    }

                    let mut __kdl_value = Self {
                        #(#field_names,)*
                        #(#skipped_fields: ::std::default::Default::default(),)*
                    };

                    #post_decode
                    #struct_validations

                    Ok(__kdl_value)
                })();

                result.map_err(|err| {
                    err.with_node_context(ctx.source, ctx.path.as_ref(), node)
                })
            }
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn try_generate_fast_decode_pair(
    struct_attrs: &StructAttrs,
    struct_name_str: &str,
    expected_node_name: Option<&str>,
    fields: &[FieldInfo],
    skipped_fields: &[Ident],
    skipped_infos: &[FieldInfo],
    valid_attr_keys: &[String],
    valid_child_names: &[String],
    post_decode: &TokenStream,
) -> Option<(TokenStream, TokenStream, TokenStream)> {
    let fast_fn = try_generate_fast_decode_for(
        struct_attrs,
        struct_name_str,
        expected_node_name,
        fields,
        skipped_fields,
        skipped_infos,
        valid_attr_keys,
        valid_child_names,
        post_decode,
        false,
    )?;
    let lazy_fn = try_generate_fast_decode_for(
        struct_attrs,
        struct_name_str,
        expected_node_name,
        fields,
        skipped_fields,
        skipped_infos,
        valid_attr_keys,
        valid_child_names,
        post_decode,
        true,
    )?;
    let stream_fn = try_generate_stream_decode(
        struct_attrs,
        struct_name_str,
        expected_node_name,
        fields,
        skipped_fields,
        skipped_infos,
        valid_attr_keys,
        valid_child_names,
        post_decode,
        None,
    )
    .unwrap_or_default();
    Some((fast_fn, lazy_fn, stream_fn))
}

/// Generate `impl<'a> KdlDecodeIn<'a> for Struct<'a>` for arena-backed borrowed structs.
pub fn generate_arena_parse_impl(
    struct_name: &Ident,
    lifetime: &syn::Lifetime,
    struct_attrs: &StructAttrs,
    fields: &[FieldInfo],
    skipped_fields: &[Ident],
    skipped_infos: &[FieldInfo],
) -> TokenStream {
    let struct_name_str = struct_name.to_string();
    let expected_node_name = struct_attrs.resolved_node_name(&struct_name_str);
    let expand_fragments = struct_attrs.fragments.unwrap_or(true);
    let accepts_node_name = if let Some(ref node_name) = expected_node_name {
        quote! {
            fn accepts_node_name(name: &str) -> bool {
                name == #node_name
            }
        }
    } else {
        quote! {}
    };

    let mut valid_attr_keys: Vec<String> = fields
        .iter()
        .filter(|f| !f.is_skipped && !f.rest_attrs && !f.rest_children)
        .filter(|f| matches!(field_kind(f), FieldKind::ValueScalar | FieldKind::ValueVec))
        .flat_map(|f| std::iter::once(f.kdl_key.clone()).chain(f.kdl_aliases.iter().cloned()))
        .collect();
    valid_attr_keys.sort();
    valid_attr_keys.dedup();
    let valid_child_names: Vec<String> = fields
        .iter()
        .filter(|f| !f.is_skipped && !f.rest_attrs && !f.rest_children)
        .filter(|f| {
            matches!(
                field_kind(f),
                FieldKind::Node | FieldKind::NodeVec | FieldKind::Flatten | FieldKind::Collection
            )
        })
        .flat_map(|f| std::iter::once(f.kdl_key.clone()).chain(f.kdl_aliases.iter().cloned()))
        .collect();

    let post_decode = generate_post_decode_hook(struct_attrs, &struct_name_str);

    let Some(decode_method) = try_generate_stream_decode(
        struct_attrs,
        &struct_name_str,
        expected_node_name.as_deref(),
        fields,
        skipped_fields,
        skipped_infos,
        &valid_attr_keys,
        &valid_child_names,
        &post_decode,
        Some(lifetime),
    ) else {
        return quote! {
            compile_error!("borrowed lifetime KdlNode structs currently require streaming-compatible fields (no flatten, registry, path, select, aliases, from/try_from, or field validations)");
        };
    };

    quote! {
        #[automatically_derived]
        impl<#lifetime> ::kdl_config::KdlDecodeIn<#lifetime> for #struct_name<#lifetime> {
            const EXPAND_FRAGMENTS: bool = #expand_fragments;

            #accepts_node_name

            #decode_method
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn try_generate_fast_decode_for(
    struct_attrs: &StructAttrs,
    struct_name_str: &str,
    expected_node_name: Option<&str>,
    fields: &[FieldInfo],
    skipped_fields: &[Ident],
    skipped_infos: &[FieldInfo],
    valid_attr_keys: &[String],
    valid_child_names: &[String],
    post_decode: &TokenStream,
    kdl_node_mode: bool,
) -> Option<TokenStream> {
    if !skipped_infos.is_empty() || !struct_attrs.validations.is_empty() {
        return None;
    }

    for f in fields {
        if f.is_skipped || f.rest_attrs || f.rest_children {
            continue;
        }
        if f.flatten
            || f.collection.is_some()
            || f.select.is_some()
            || f.path.is_some()
            || f.tag_attr.is_some()
            || !f.hoist_attrs.is_empty()
            || f.placement.positional_list
            || !f.kdl_aliases.is_empty()
            || f.from_type.is_some()
            || !f.schema.validations.is_empty()
        {
            return None;
        }
        if matches!(
            field_kind(f),
            FieldKind::ValueVec | FieldKind::Flatten | FieldKind::Collection
        ) {
            return None;
        }
    }

    // Partition active fields.
    let mut modifier_fields: Vec<&FieldInfo> = Vec::new();
    let mut scalar_fields: Vec<&FieldInfo> = Vec::new();
    let mut named_child_fields: Vec<&FieldInfo> = Vec::new();
    let mut named_children_fields: Vec<&FieldInfo> = Vec::new();
    let mut children_any_fields: Vec<&FieldInfo> = Vec::new();
    let mut rest_attrs_fields: Vec<&FieldInfo> = Vec::new();
    let mut rest_children_fields: Vec<&FieldInfo> = Vec::new();

    for f in fields {
        if f.is_skipped {
            continue;
        }
        if f.rest_attrs {
            rest_attrs_fields.push(f);
            continue;
        }
        if f.rest_children {
            rest_children_fields.push(f);
            continue;
        }
        match field_kind(f) {
            FieldKind::Modifier => modifier_fields.push(f),
            FieldKind::ValueScalar => scalar_fields.push(f),
            FieldKind::Node => {
                if f.placement.children_any {
                    children_any_fields.push(f);
                } else {
                    named_child_fields.push(f);
                }
            }
            FieldKind::NodeVec => {
                if f.placement.children_any || !(f.placement.child || f.placement.children) {
                    children_any_fields.push(f);
                } else {
                    named_children_fields.push(f);
                }
            }
            FieldKind::ValueVec | FieldKind::Flatten | FieldKind::Collection => unreachable!(),
        }
    }

    // Bail out if a named child field shares a kdl_key with a value-capable scalar field or
    // another named child field (rare edge case, fall back to standard decode).
    let mut child_match_keys = std::collections::HashSet::<&str>::new();
    for f in &named_child_fields {
        if !child_match_keys.insert(f.kdl_key.as_str()) {
            return None;
        }
    }
    for f in &named_children_fields {
        if !child_match_keys.insert(f.kdl_key.as_str()) {
            return None;
        }
    }
    let mut value_capable_scalars: Vec<&FieldInfo> = Vec::new();
    for f in &scalar_fields {
        let allow_attr_keyed =
            f.placement.keyed || (f.placement.attr && f.placement.flag.is_none());
        let allow_flags = f.placement.flag.is_some() || (f.placement.attr && !f.placement.keyed);
        let has_placement =
            allow_attr_keyed || f.placement.value || f.placement.positional.is_some() || allow_flags;
        let can_be_value_child = f.placement.value || !has_placement;
        if can_be_value_child {
            if !child_match_keys.insert(f.kdl_key.as_str()) {
                return None;
            }
            value_capable_scalars.push(f);
        }
    }

    let convert_fn = if kdl_node_mode {
        quote! { ::kdl_config::convert_value_checked }
    } else {
        quote! { ::kdl_config::convert_fast_value_checked }
    };
    let bool_val_ctor = if kdl_node_mode {
        quote! { ::kdl_config::KdlValue::Bool }
    } else {
        quote! { ::kdl_config::fast_dom::FastValue::Bool }
    };
    let claim_attr_on_fn = if kdl_node_mode {
        quote! { ::kdl_config::fast_dom::kdl_claim_attr_on }
    } else {
        quote! { ::kdl_config::fast_dom::fast_claim_attr_on }
    };
    let parent_frame_expr = if kdl_node_mode {
        quote! { ctx.frame }
    } else {
        quote! { ctx.path }
    };
    let child_decode_method = if kdl_node_mode {
        quote! { decode_kdl_lazy }
    } else {
        quote! { decode_fast }
    };
    let child_span_expr = if kdl_node_mode {
        quote! { __child }
    } else {
        quote! { __child.span_offset() }
    };
    let child_count_expr = if kdl_node_mode {
        quote! { __kdl_children_slice.len() }
    } else {
        quote! { node.child_count() }
    };
    let has_children_expr = if kdl_node_mode {
        quote! { !__kdl_children_slice.is_empty() }
    } else {
        quote! { node.has_children() }
    };

    let validate_name = if let Some(node_name) = expected_node_name {
        quote! {
            if !ctx.allow_any_name && node.name_str() != #node_name {
                return Err(::kdl_config::KdlConfigError::node_name_mismatch(
                    #struct_name_str,
                    #node_name,
                    node.name_str(),
                ));
            }
        }
    } else {
        quote! {}
    };

    let struct_overrides = generate_struct_overrides(struct_attrs);
    let modifier_stmts: Vec<TokenStream> = modifier_fields
        .iter()
        .map(|f| generate_modifier_parser(f))
        .collect();

    // Setup per-scalar accumulators and resolved configs.
    let mut scalar_setup = Vec::new();
    let mut keyed_arms = Vec::new();
    let mut positional_arms = Vec::new();
    let mut flag_feeds = Vec::new();
    let mut flag_finishes = Vec::new();
    let mut scalar_finalizers = Vec::new();
    let mut has_any_flag_field = false;
    let mut has_any_positional_field = false;

    for f in &scalar_fields {
        let ident = &f.ident;
        let field_name = ident.to_string();
        let kdl_key = &f.kdl_key;
        let ty = &f.ty;
        let value_ty = if f.is_optional {
            f.inner_type().unwrap()
        } else {
            ty
        };
        let is_bool = f.is_bool;
        let allow_attr_keyed =
            f.placement.keyed || (f.placement.attr && f.placement.flag.is_none());
        let allow_flags = f.placement.flag.is_some() || (f.placement.attr && !f.placement.keyed);
        let allow_value = f.placement.value;
        let has_placement =
            allow_attr_keyed || allow_value || f.placement.positional.is_some() || allow_flags;

        let cfg_ident = format_ident!("__kdl_cfg_{}", ident);
        let acc_ident = format_ident!("__kdl_acc_{}", ident);
        let attr_cnt_ident = format_ident!("__kdl_attr_cnt_{}", ident);
        let flag_acc_ident = format_ident!("__kdl_flag_acc_{}", ident);
        let overrides = generate_field_overrides(f);

        let (custom_pos_expr, custom_neg_expr) = match &f.placement.flag {
            Some((pos, neg)) => (
                match pos {
                    Some(s) => quote! { ::core::option::Option::Some(#s) },
                    None => quote! { ::core::option::Option::None },
                },
                match neg {
                    Some(s) => quote! { ::core::option::Option::Some(#s) },
                    None => quote! { ::core::option::Option::None },
                },
            ),
            None => (
                quote! { ::core::option::Option::None },
                quote! { ::core::option::Option::None },
            ),
        };

        scalar_setup.push(quote! {
            let #cfg_ident = ::kdl_config::resolve_field(&struct_config, #overrides);
            let mut #acc_ident: ::kdl_config::helpers::ScalarAccumulator<#value_ty, __KdlFastSource> =
                ::kdl_config::helpers::ScalarAccumulator::new(#cfg_ident.conflict);
            let mut #attr_cnt_ident: usize = 0;
        });

        // Keyed attribute match arm.
        if has_placement && !allow_attr_keyed {
            keyed_arms.push(quote! {
                #kdl_key => {
                    return Err(::kdl_config::KdlConfigError::incompatible_placement(
                        #struct_name_str,
                        #field_name,
                        "keyed attributes are not allowed for this field",
                    ));
                }
            });
        } else {
            let keyed_allowed_expr = if has_placement {
                quote! { true }
            } else {
                quote! {
                    matches!(
                        #cfg_ident.default_placement,
                        ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Attr
                    )
                }
            };
            keyed_arms.push(quote! {
                #kdl_key if #keyed_allowed_expr => {
                    __kdl_matched_key = true;
                    #attr_cnt_ident += 1;
                    if #cfg_ident.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name_str,
                            #field_name,
                            "explicit values are not allowed in presence-only mode",
                        ));
                    }
                    let __v = #convert_fn::<#value_ty>(
                        __entry.value(),
                        #struct_name_str,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::AttrKeyed,
                    )?;
                    #acc_ident.push(__v, __KdlFastSource::AttrKeyed(__entry_idx));
                }
            });
        }

        // Positional match arm (buffered so AttrKeyed -> Arg -> Flag -> Child precedence matches `decode`).
        if let Some(pos_idx) = f.placement.positional {
            has_any_positional_field = true;
            let pos_buf_ident = format_ident!("__kdl_pos_buf_{}", ident);
            scalar_setup.push(quote! {
                let mut #pos_buf_ident: ::core::option::Option<#value_ty> = ::core::option::Option::None;
            });
            positional_arms.push(quote! {
                #pos_idx => {
                    if #cfg_ident.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name_str,
                            #field_name,
                            "explicit values are not allowed in presence-only mode",
                        ));
                    }
                    let __v = #convert_fn::<#value_ty>(
                        __entry.value(),
                        #struct_name_str,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::AttrPositional,
                    )?;
                    #pos_buf_ident = ::core::option::Option::Some(__v);
                }
            });
            flag_finishes.insert(
                0,
                quote! {
                    if let ::core::option::Option::Some(__v) = #pos_buf_ident {
                        #acc_ident.push(__v, __KdlFastSource::Arg(#pos_idx));
                    }
                },
            );
        }

        // Bool flag scanning inside the single entry pass.
        if is_bool {
            has_any_flag_field = true;
            scalar_setup.push(quote! {
                let mut #flag_acc_ident = ::kdl_config::fast_dom::FastFlagAcc::new();
            });
            flag_feeds.push(quote! {
                #flag_acc_ident.feed(
                    __flag_tok,
                    __arg_idx,
                    #kdl_key,
                    #cfg_ident.flag_style,
                    #custom_pos_expr,
                    #custom_neg_expr,
                );
            });
            let flags_allowed_expr = if has_placement {
                quote! { #allow_flags }
            } else {
                quote! {
                    matches!(
                        #cfg_ident.default_placement,
                        ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Attr
                    )
                }
            };
            flag_finishes.push(quote! {
                if let Some(__fm) = #flag_acc_ident.finish(
                    #kdl_key,
                    #cfg_ident.flag_style,
                    #custom_pos_expr,
                    #custom_neg_expr,
                    #struct_name_str,
                    #field_name,
                )? {
                    let __flags_allowed = #flags_allowed_expr;
                    if #has_placement && !#allow_flags {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name_str,
                            #field_name,
                            "flag placement is not allowed for this field",
                        ));
                    }
                    if #cfg_ident.bool_mode == ::kdl_config::BoolMode::ValueOnly && __flags_allowed {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name_str,
                            #field_name,
                            "flag placement is not allowed for value-only bools",
                        ));
                    }
                    if __flags_allowed {
                        if #cfg_ident.bool_mode == ::kdl_config::BoolMode::PresenceOnly && !__fm.value {
                            return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                #struct_name_str,
                                #field_name,
                                "negative flags are not allowed in presence-only mode",
                            ));
                        }
                        let __v: #value_ty = #convert_fn(
                            &#bool_val_ctor(__fm.value),
                            #struct_name_str,
                            #field_name,
                            #kdl_key,
                            ::kdl_config::Placement::AttrFlag,
                        )?;
                        #acc_ident.push(__v, __KdlFastSource::Flag(__fm));
                    }
                }
            });
        }

        let default_expr = generate_missing_expr(
            f,
            value_ty,
            struct_name_str,
            &field_name,
            kdl_key,
            false,
            quote! { ::kdl_config::Placement::Unknown },
        );
        let finalize_value = if f.is_optional {
            quote! { Some(__val) }
        } else {
            quote! { __val }
        };
        scalar_finalizers.push(quote! {
            let #ident: #ty = if let Some((__val, __src)) = #acc_ident.finish(#struct_name_str, #field_name, #kdl_key)? {
                match __src {
                    __KdlFastSource::AttrKeyed(__idx) => {
                        if #attr_cnt_ident > 1 {
                            #claim_attr_on_fn(&mut claims, node, #kdl_key);
                        } else {
                            claims.claim_entry(__idx);
                        }
                    }
                    __KdlFastSource::Arg(__idx) => {
                        claims.claim_arg(__idx);
                    }
                    __KdlFastSource::Flag(__fm) => {
                        __fm.claim_all(&mut claims);
                    }
                    __KdlFastSource::Child(__idx) => {
                        claims.claim_child(__idx);
                        __kdl_claimed_children += 1;
                    }
                }
                #finalize_value
            } else {
                #default_expr
            };
        });
    }

    let source_enum = if scalar_fields.is_empty() {
        quote! {}
    } else {
        quote! {
            #[allow(dead_code)]
            enum __KdlFastSource {
                AttrKeyed(usize),
                Arg(usize),
                Flag(::kdl_config::fast_dom::FastFlagMatch),
                Child(usize),
            }
        }
    };

    let entry_pass = if scalar_fields.is_empty() && rest_attrs_fields.is_empty() {
        quote! {}
    } else {
        let pos_block = if has_any_positional_field || has_any_flag_field {
            let pos_match = if has_any_positional_field {
                quote! {
                    match __arg_idx {
                        #(#positional_arms)*
                        _ => {}
                    }
                }
            } else {
                quote! {}
            };
            let flag_block = if has_any_flag_field {
                if kdl_node_mode {
                    quote! {
                        if let ::kdl_config::KdlValue::String(__flag_str) = __entry.value() {
                            let __flag_tok = __flag_str.as_str();
                            #(#flag_feeds)*
                        }
                    }
                } else {
                    quote! {
                        if let ::kdl_config::fast_dom::FastValue::String(__flag_cow) = __entry.value() {
                            let __flag_tok = __flag_cow.as_ref();
                            #(#flag_feeds)*
                        }
                    }
                }
            } else {
                quote! {}
            };
            quote! {
                #pos_match
                #flag_block
                __arg_idx += 1;
            }
        } else {
            quote! {}
        };

        let arg_idx_decl = if has_any_positional_field || has_any_flag_field {
            quote! { let mut __arg_idx: usize = 0; }
        } else {
            quote! {}
        };

        let keyed_branch = if keyed_arms.is_empty() {
            quote! { __kdl_unclaimed_keyed += 1; }
        } else {
            quote! {
                let mut __kdl_matched_key = false;
                match __key {
                    #(#keyed_arms)*
                    _ => {}
                }
                if !__kdl_matched_key {
                    __kdl_unclaimed_keyed += 1;
                }
            }
        };

        let entry_key_expr = if kdl_node_mode {
            quote! { __entry.name().map(|n| n.value()) }
        } else {
            quote! { __entry.name_str() }
        };

        quote! {
            #arg_idx_decl
            for (__entry_idx, __entry) in node.entries().iter().enumerate() {
                if let Some(__key) = #entry_key_expr {
                    #keyed_branch
                } else {
                    #pos_block
                }
            }
            #(#flag_finishes)*
        }
    };

    // Pass A: single-pass children loop for value-capable scalars, named `child`, and named `children`.
    let single_vec_child_field = named_children_fields.len() == 1
        && named_child_fields.is_empty()
        && value_capable_scalars.is_empty()
        && children_any_fields.is_empty();
    let single_any_vec_field = children_any_fields.len() == 1
        && named_child_fields.is_empty()
        && named_children_fields.is_empty()
        && value_capable_scalars.is_empty();

    let mut child_setup = Vec::new();
    let mut child_match_arms = Vec::new();
    let mut child_finalizers = Vec::new();

    for f in &value_capable_scalars {
        let ident = &f.ident;
        let field_name = ident.to_string();
        let kdl_key = &f.kdl_key;
        let ty = &f.ty;
        let value_ty = if f.is_optional {
            f.inner_type().unwrap()
        } else {
            ty
        };
        let is_bool = f.is_bool;
        let cfg_ident = format_ident!("__kdl_cfg_{}", ident);
        let acc_ident = format_ident!("__kdl_acc_{}", ident);
        let allow_value = f.placement.value;
        let val_allowed_expr = if allow_value {
            quote! { true }
        } else {
            quote! {
                matches!(
                    #cfg_ident.default_placement,
                    ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Value
                )
            }
        };

        let argc_expr = if kdl_node_mode {
            quote! { ::kdl_config::helpers::arg_count(__child) }
        } else {
            quote! { __child.arg_count() }
        };
        let child_has_children_expr = if kdl_node_mode {
            quote! { __child.children().is_some_and(|c| !c.nodes().is_empty()) }
        } else {
            quote! { __child.has_children() }
        };
        let child_has_named_expr = if kdl_node_mode {
            quote! { __child.entries().iter().any(|e| e.name().is_some()) }
        } else {
            quote! { __child.has_named_entries() }
        };

        child_match_arms.push(quote! {
            #kdl_key if #val_allowed_expr => {
                let __argc = #argc_expr;
                if #cfg_ident.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                    if __argc == 0 && !#child_has_children_expr && !#child_has_named_expr {
                        let __v: #value_ty = #convert_fn(
                            &#bool_val_ctor(true),
                            #struct_name_str,
                            #field_name,
                            #kdl_key,
                            ::kdl_config::Placement::Value,
                        )?;
                        #acc_ident.push(__v, __KdlFastSource::Child(__child_pos));
                    } else {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name_str,
                            #field_name,
                            "explicit values are not allowed in presence-only mode",
                        ));
                    }
                } else if __argc == 0 {
                    if #is_bool
                        && #cfg_ident.bool_mode != ::kdl_config::BoolMode::ValueOnly
                        && !#child_has_children_expr
                        && !#child_has_named_expr
                    {
                        let __v: #value_ty = #convert_fn(
                            &#bool_val_ctor(true),
                            #struct_name_str,
                            #field_name,
                            #kdl_key,
                            ::kdl_config::Placement::Value,
                        )?;
                        #acc_ident.push(__v, __KdlFastSource::Child(__child_pos));
                    } else {
                        return Err(::kdl_config::KdlConfigError::missing_required(
                            #struct_name_str,
                            #field_name,
                            #kdl_key,
                            ::kdl_config::Placement::Value,
                        ));
                    }
                } else if __argc == 1 {
                    let __arg = __child.arg(0).unwrap();
                    let __v = #convert_fn::<#value_ty>(
                        __arg,
                        #struct_name_str,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::Value,
                    )?;
                    #acc_ident.push(__v, __KdlFastSource::Child(__child_pos));
                } else {
                    return Err(::kdl_config::KdlConfigError::too_many(
                        #struct_name_str,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::Value,
                        __argc,
                    ));
                }
            }
        });
    }

    for f in &named_child_fields {
        let ident = &f.ident;
        let field_name = ident.to_string();
        let kdl_key = &f.kdl_key;
        let ty = &f.ty;
        let child_ty = if f.is_optional {
            f.inner_type().unwrap()
        } else {
            ty
        };
        let cfg_ident = format_ident!("__kdl_cfg_{}", ident);
        let acc_ident = format_ident!("__kdl_acc_{}", ident);
        let sib_ident = format_ident!("__kdl_sib_{}", ident);
        let overrides = generate_field_overrides(f);
        let has_explicit = f.placement.child || f.placement.children;
        let allowed_expr = if has_explicit {
            quote! { true }
        } else {
            quote! {
                matches!(
                    #cfg_ident.default_placement,
                    ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Child
                )
            }
        };

        child_setup.push(quote! {
            let #cfg_ident = ::kdl_config::resolve_field(&struct_config, #overrides);
            let mut #acc_ident: ::kdl_config::helpers::ScalarAccumulator<#child_ty, usize> =
                ::kdl_config::helpers::ScalarAccumulator::new(#cfg_ident.conflict);
            let mut #sib_ident: usize = 0;
        });

        child_match_arms.push(quote! {
            #kdl_key if #allowed_expr => {
                let __sib = #sib_ident;
                #sib_ident += 1;
                let __frame = ::kdl_config::fast_dom::FastPathFrame {
                    parent: #parent_frame_expr,
                    name: #kdl_key,
                    index: __sib,
                };
                let __child_ctx = ctx.with_frame(&__frame);
                let __v = <#child_ty as ::kdl_config::KdlDecode>::#child_decode_method(__child, &__child_ctx)
                    .map_err(|err| __child_ctx.enrich_error(err, #child_span_expr))?;
                #acc_ident.push(__v, __child_pos);
            }
        });

        let default_expr = generate_missing_expr(
            f,
            child_ty,
            struct_name_str,
            &field_name,
            kdl_key,
            false,
            quote! { ::kdl_config::Placement::Child },
        );
        let finalize = if f.is_optional {
            quote! { Some(__val) }
        } else {
            quote! { __val }
        };
        child_finalizers.push(quote! {
            let #ident: #ty = if let Some((__val, __idx)) = #acc_ident.finish(#struct_name_str, #field_name, #kdl_key)? {
                claims.claim_child(__idx);
                __kdl_claimed_children += 1;
                #finalize
            } else {
                #default_expr
            };
        });
    }

    for f in &named_children_fields {
        let ident = &f.ident;
        let field_name = ident.to_string();
        let kdl_key = &f.kdl_key;
        let ty = &f.ty;
        let is_option_vec = f.is_option_vec;
        let inner_vec_ty = if is_option_vec {
            f.inner_type().unwrap()
        } else {
            ty
        };
        let elem_ty = extract_inner_type(inner_vec_ty).unwrap();
        let vec_ident = format_ident!("__kdl_vec_{}", ident);
        let sib_ident = format_ident!("__kdl_sib_{}", ident);
        let vec_init = if single_vec_child_field {
            quote! { ::std::vec::Vec::with_capacity(#child_count_expr) }
        } else {
            quote! { ::std::vec::Vec::new() }
        };

        child_setup.push(quote! {
            let mut #vec_ident: ::std::vec::Vec<#elem_ty> = #vec_init;
            let mut #sib_ident: usize = 0;
        });

        child_match_arms.push(quote! {
            #kdl_key => {
                let __sib = #sib_ident;
                #sib_ident += 1;
                let __frame = ::kdl_config::fast_dom::FastPathFrame {
                    parent: #parent_frame_expr,
                    name: #kdl_key,
                    index: __sib,
                };
                let __child_ctx = ctx.with_frame(&__frame);
                let __v = <#elem_ty as ::kdl_config::KdlDecode>::#child_decode_method(__child, &__child_ctx)
                    .map_err(|err| __child_ctx.enrich_error(err, #child_span_expr))?;
                claims.claim_child(__child_pos);
                __kdl_claimed_children += 1;
                #vec_ident.push(__v);
            }
        });

        let default_expr = generate_missing_expr(
            f,
            inner_vec_ty,
            struct_name_str,
            &field_name,
            kdl_key,
            true,
            quote! { ::kdl_config::Placement::Children },
        );
        let finalize = if is_option_vec {
            quote! { Some(#vec_ident) }
        } else {
            quote! { #vec_ident }
        };
        child_finalizers.push(quote! {
            let #ident: #ty = if !#vec_ident.is_empty() {
                #finalize
            } else {
                #default_expr
            };
        });
    }

    let named_children_pass = if child_match_arms.is_empty() {
        quote! {}
    } else if kdl_node_mode {
        quote! {
            #(#child_setup)*
            if !__kdl_children_slice.is_empty() {
                for (__child_pos, __child) in __kdl_children_slice.iter().enumerate() {
                    match __child.name_str() {
                        #(#child_match_arms)*
                        _ => {}
                    }
                }
            }
            #(#child_finalizers)*
        }
    } else {
        quote! {
            #(#child_setup)*
            if node.has_children() {
                for (__child_pos, &__child_idx) in node.child_indices().iter().enumerate() {
                    let __child = node.child(__child_idx);
                    match __child.name_str() {
                        #(#child_match_arms)*
                        _ => {}
                    }
                }
            }
            #(#child_finalizers)*
        }
    };

    // Pass B: `children_any` fields (and implicit NodeVec without explicit child/children placement).
    let mut any_children_stmts = Vec::new();
    for f in &children_any_fields {
        let ident = &f.ident;
        let field_name = ident.to_string();
        let kdl_key = &f.kdl_key;
        let ty = &f.ty;
        let kind = field_kind(f);
        let cfg_ident = format_ident!("__kdl_cfg_{}", ident);
        let overrides = generate_field_overrides(f);

        match kind {
            FieldKind::NodeVec => {
                let is_option_vec = f.is_option_vec;
                let inner_vec_ty = if is_option_vec {
                    f.inner_type().unwrap()
                } else {
                    ty
                };
                let elem_ty = extract_inner_type(inner_vec_ty).unwrap();
                let vec_init = if single_any_vec_field {
                    quote! { ::std::vec::Vec::with_capacity(#child_count_expr) }
                } else {
                    quote! { ::std::vec::Vec::new() }
                };
                let allowed_expr = if f.placement.children_any {
                    quote! { true }
                } else {
                    quote! {
                        matches!(
                            #cfg_ident.default_placement,
                            ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Child
                        )
                    }
                };
                let default_expr = generate_missing_expr(
                    f,
                    inner_vec_ty,
                    struct_name_str,
                    &field_name,
                    kdl_key,
                    true,
                    quote! { ::kdl_config::Placement::Children },
                );
                let finalize = if is_option_vec {
                    quote! { Some(__vals) }
                } else {
                    quote! { __vals }
                };
                let any_loop_body = quote! {
                    let __child_name = __child.name_str();
                    let __sib = __sibs.next_index(__child_name);
                    if claims.is_child_claimed(__child_pos) {
                        continue;
                    }
                    let __frame = ::kdl_config::fast_dom::FastPathFrame {
                        parent: #parent_frame_expr,
                        name: __child_name,
                        index: __sib,
                    };
                    let __child_ctx = ctx.with_frame(&__frame);
                    match <#elem_ty as ::kdl_config::KdlDecode>::#child_decode_method(__child, &__child_ctx) {
                        Ok(__v) => {
                            claims.claim_child(__child_pos);
                            __kdl_claimed_children += 1;
                            __vals.push(__v);
                        }
                        Err(err) => match err.kind {
                            ::kdl_config::ErrorKind::NodeNameMismatch { .. }
                            | ::kdl_config::ErrorKind::NoMatchingChoice { .. } => continue,
                            _ => return Err(__child_ctx.enrich_error(err, #child_span_expr)),
                        },
                    }
                };
                let any_iter = if kdl_node_mode {
                    quote! {
                        for (__child_pos, __child) in __kdl_children_slice.iter().enumerate() {
                            #any_loop_body
                        }
                    }
                } else {
                    quote! {
                        for (__child_pos, &__child_idx) in node.child_indices().iter().enumerate() {
                            let __child = node.child(__child_idx);
                            #any_loop_body
                        }
                    }
                };
                any_children_stmts.push(quote! {
                    let #ident: #ty = {
                        let #cfg_ident = ::kdl_config::resolve_field(&struct_config, #overrides);
                        let mut __vals: ::std::vec::Vec<#elem_ty> = if #allowed_expr && #has_children_expr {
                            #vec_init
                        } else {
                            ::std::vec::Vec::new()
                        };
                        if #allowed_expr && #has_children_expr {
                            let mut __sibs = ::kdl_config::helpers::SiblingIndexTracker::new();
                            #any_iter
                        }
                        if !__vals.is_empty() {
                            #finalize
                        } else {
                            #default_expr
                        }
                    };
                });
            }
            FieldKind::Node => {
                let child_ty = if f.is_optional {
                    f.inner_type().unwrap()
                } else {
                    ty
                };
                let default_expr = generate_missing_expr(
                    f,
                    child_ty,
                    struct_name_str,
                    &field_name,
                    kdl_key,
                    false,
                    quote! { ::kdl_config::Placement::Child },
                );
                let finalize = if f.is_optional {
                    quote! { Some(__val) }
                } else {
                    quote! { __val }
                };
                let single_any_body = quote! {
                    let __child_name = __child.name_str();
                    let __sib = __sibs.next_index(__child_name);
                    if claims.is_child_claimed(__child_pos) {
                        continue;
                    }
                    let __frame = ::kdl_config::fast_dom::FastPathFrame {
                        parent: #parent_frame_expr,
                        name: __child_name,
                        index: __sib,
                    };
                    let __child_ctx = ctx.with_frame(&__frame);
                    match <#child_ty as ::kdl_config::KdlDecode>::#child_decode_method(__child, &__child_ctx) {
                        Ok(__v) => __acc.push(__v, __child_pos),
                        Err(err) => match err.kind {
                            ::kdl_config::ErrorKind::NodeNameMismatch { .. }
                            | ::kdl_config::ErrorKind::NoMatchingChoice { .. } => continue,
                            _ => return Err(__child_ctx.enrich_error(err, #child_span_expr)),
                        },
                    }
                };
                let single_any_iter = if kdl_node_mode {
                    quote! {
                        for (__child_pos, __child) in __kdl_children_slice.iter().enumerate() {
                            #single_any_body
                        }
                    }
                } else {
                    quote! {
                        for (__child_pos, &__child_idx) in node.child_indices().iter().enumerate() {
                            let __child = node.child(__child_idx);
                            #single_any_body
                        }
                    }
                };
                any_children_stmts.push(quote! {
                    let #ident: #ty = {
                        let #cfg_ident = ::kdl_config::resolve_field(&struct_config, #overrides);
                        let mut __acc: ::kdl_config::helpers::ScalarAccumulator<#child_ty, usize> =
                            ::kdl_config::helpers::ScalarAccumulator::new(#cfg_ident.conflict);
                        if #has_children_expr {
                            let mut __sibs = ::kdl_config::helpers::SiblingIndexTracker::new();
                            #single_any_iter
                        }
                        if let Some((__val, __idx)) = __acc.finish(#struct_name_str, #field_name, #kdl_key)? {
                            claims.claim_child(__idx);
                            __kdl_claimed_children += 1;
                            #finalize
                        } else {
                            #default_expr
                        }
                    };
                });
            }
            _ => unreachable!(),
        }
    }

    let rest_captures: Vec<TokenStream> = fields
        .iter()
        .filter_map(|f| {
            let ident = &f.ident;
            if f.rest_attrs {
                let cap_fn = if kdl_node_mode {
                    quote! { ::kdl_config::capture_rest_attrs }
                } else {
                    quote! { ::kdl_config::fast_dom::fast_capture_rest_attrs }
                };
                Some(quote! {
                    let #ident = if __kdl_unclaimed_keyed > 0 {
                        #cap_fn(node, &mut claims)
                    } else {
                        ::std::collections::BTreeMap::new()
                    };
                })
            } else if f.rest_children {
                let cap_fn = if kdl_node_mode {
                    quote! { ::kdl_config::capture_rest_children }
                } else {
                    quote! { ::kdl_config::fast_dom::fast_capture_rest_children }
                };
                Some(quote! {
                    let #ident = if __kdl_claimed_children < #child_count_expr {
                        #cap_fn(node, &mut claims)
                    } else {
                        ::std::vec::Vec::new()
                    };
                })
            } else {
                None
            }
        })
        .collect();

    let field_names: Vec<&Ident> = fields.iter().map(|f| &f.ident).collect();

    if kdl_node_mode {
        Some(quote! {
            #[allow(clippy::result_large_err, unused_mut, unused_variables)]
            fn decode_kdl_lazy(
                node: &::kdl_config::KdlNode,
                ctx: &::kdl_config::fast_dom::KdlLazyContext<'_>,
            ) -> ::core::result::Result<Self, ::kdl_config::KdlConfigError> {
                let result = (|| {
                    use ::kdl_config::KdlNodeExt as _;
                    #validate_name
                    let struct_overrides = #struct_overrides;
                    let struct_config = ::kdl_config::resolve_struct(ctx.config(), struct_overrides);
                    let mut claims = ::kdl_config::helpers::Claims::new();
                    let mut __kdl_unclaimed_keyed: usize = 0;
                    let mut __kdl_claimed_children: usize = 0;
                    let __kdl_children_slice = node.children().map_or(&[][..], |c| c.nodes());

                    #source_enum
                    #(#modifier_stmts)*
                    #(#scalar_setup)*
                    #entry_pass
                    #named_children_pass
                    #(#scalar_finalizers)*
                    #(#any_children_stmts)*
                    #(#rest_captures)*

                    if struct_config.deny_unknown {
                        claims.check_unknowns(
                            node,
                            #struct_name_str,
                            &[#(#valid_attr_keys),*],
                            &[#(#valid_child_names),*],
                        )?;
                    }

                    let mut __kdl_value = Self {
                        #(#field_names,)*
                        #(#skipped_fields: ::std::default::Default::default(),)*
                    };

                    #post_decode
                    Ok(__kdl_value)
                })();

                result.map_err(|err| ctx.enrich_error(err, node))
            }
        })
    } else {
        Some(quote! {
            #[allow(clippy::result_large_err, unused_mut, unused_variables)]
            fn decode_fast(
                node: ::kdl_config::fast_dom::FastNodeRef<'_, '_>,
                ctx: &::kdl_config::fast_dom::FastDecodeContext<'_>,
            ) -> ::core::result::Result<Self, ::kdl_config::KdlConfigError> {
                let result = (|| {
                    #validate_name
                    let struct_overrides = #struct_overrides;
                    let struct_config = ::kdl_config::resolve_struct(ctx.config, struct_overrides);
                    let mut claims = ::kdl_config::helpers::Claims::new();
                    let mut __kdl_unclaimed_keyed: usize = 0;
                    let mut __kdl_claimed_children: usize = 0;

                    #source_enum
                    #(#modifier_stmts)*
                    #(#scalar_setup)*
                    #entry_pass
                    #named_children_pass
                    #(#scalar_finalizers)*
                    #(#any_children_stmts)*
                    #(#rest_captures)*

                    if struct_config.deny_unknown {
                        ::kdl_config::fast_dom::fast_check_unknowns(
                            &claims,
                            node,
                            #struct_name_str,
                            &[#(#valid_attr_keys),*],
                            &[#(#valid_child_names),*],
                        )?;
                    }

                    let mut __kdl_value = Self {
                        #(#field_names,)*
                        #(#skipped_fields: ::std::default::Default::default(),)*
                    };

                    #post_decode
                    Ok(__kdl_value)
                })();

                result.map_err(|err| ctx.enrich_error(err, node.span_offset()))
            }
        })
    }
}

#[allow(clippy::too_many_arguments)]
fn try_generate_stream_decode(
    struct_attrs: &StructAttrs,
    struct_name_str: &str,
    expected_node_name: Option<&str>,
    fields: &[FieldInfo],
    skipped_fields: &[Ident],
    skipped_infos: &[FieldInfo],
    valid_attr_keys: &[String],
    valid_child_names: &[String],
    post_decode: &TokenStream,
    arena_lt: Option<&syn::Lifetime>,
) -> Option<TokenStream> {
    if !skipped_infos.is_empty() || !struct_attrs.validations.is_empty() {
        return None;
    }

    for f in fields {
        if f.is_skipped || f.rest_attrs || f.rest_children {
            continue;
        }
        if f.flatten
            || f.collection.is_some()
            || f.select.is_some()
            || f.path.is_some()
            || f.tag_attr.is_some()
            || !f.hoist_attrs.is_empty()
            || f.placement.positional_list
            || !f.kdl_aliases.is_empty()
            || f.from_type.is_some()
            || !f.schema.validations.is_empty()
        {
            return None;
        }
        if matches!(
            field_kind(f),
            FieldKind::ValueVec | FieldKind::Flatten | FieldKind::Collection
        ) {
            return None;
        }
    }

    let mut modifier_fields: Vec<&FieldInfo> = Vec::new();
    let mut scalar_fields: Vec<&FieldInfo> = Vec::new();
    let mut named_child_fields: Vec<&FieldInfo> = Vec::new();
    let mut named_children_fields: Vec<&FieldInfo> = Vec::new();
    let mut children_any_fields: Vec<&FieldInfo> = Vec::new();
    let mut rest_attrs_fields: Vec<&FieldInfo> = Vec::new();
    let mut rest_children_fields: Vec<&FieldInfo> = Vec::new();

    for f in fields {
        if f.is_skipped {
            continue;
        }
        if f.rest_attrs {
            rest_attrs_fields.push(f);
            continue;
        }
        if f.rest_children {
            rest_children_fields.push(f);
            continue;
        }
        match field_kind(f) {
            FieldKind::Modifier => modifier_fields.push(f),
            FieldKind::ValueScalar => scalar_fields.push(f),
            FieldKind::Node => {
                if f.placement.children_any {
                    children_any_fields.push(f);
                } else {
                    named_child_fields.push(f);
                }
            }
            FieldKind::NodeVec => {
                if f.placement.children_any || !(f.placement.child || f.placement.children) {
                    children_any_fields.push(f);
                } else {
                    named_children_fields.push(f);
                }
            }
            FieldKind::ValueVec | FieldKind::Flatten | FieldKind::Collection => unreachable!(),
        }
    }

    if children_any_fields.len() > 1 {
        return None;
    }

    let mut child_match_keys = std::collections::HashSet::<&str>::new();
    for f in &named_child_fields {
        if !child_match_keys.insert(f.kdl_key.as_str()) {
            return None;
        }
    }
    for f in &named_children_fields {
        if !child_match_keys.insert(f.kdl_key.as_str()) {
            return None;
        }
    }
    let mut value_capable_scalars: Vec<&FieldInfo> = Vec::new();
    for f in &scalar_fields {
        let allow_attr_keyed =
            f.placement.keyed || (f.placement.attr && f.placement.flag.is_none());
        let allow_flags = f.placement.flag.is_some() || (f.placement.attr && !f.placement.keyed);
        let has_placement =
            allow_attr_keyed || f.placement.value || f.placement.positional.is_some() || allow_flags;
        let can_be_value_child = f.placement.value || !has_placement;
        if can_be_value_child {
            if !child_match_keys.insert(f.kdl_key.as_str()) {
                return None;
            }
            value_capable_scalars.push(f);
        }
    }

    let validate_name = if let Some(node_name) = expected_node_name {
        quote! {
            if !ctx.allow_any_name && node.name_str() != #node_name {
                return Err(::kdl_config::KdlConfigError::node_name_mismatch(
                    #struct_name_str,
                    #node_name,
                    node.name_str(),
                ));
            }
        }
    } else {
        quote! {}
    };

    let struct_overrides = generate_struct_overrides(struct_attrs);
    let modifier_stmts: Vec<TokenStream> = modifier_fields
        .iter()
        .map(|f| generate_modifier_parser(f))
        .collect();

    let mut scalar_setup = Vec::new();
    let mut keyed_arms = Vec::new();
    let mut positional_arms = Vec::new();
    let mut flag_feeds = Vec::new();
    let mut flag_finishes = Vec::new();
    let mut scalar_finalizers = Vec::new();
    let mut has_any_flag_field = false;
    let mut has_any_positional_field = false;

    for f in &scalar_fields {
        let ident = &f.ident;
        let field_name = ident.to_string();
        let kdl_key = &f.kdl_key;
        let ty = &f.ty;
        let value_ty = if f.is_optional {
            f.inner_type().unwrap()
        } else {
            ty
        };
        let is_bool = f.is_bool;
        let allow_attr_keyed =
            f.placement.keyed || (f.placement.attr && f.placement.flag.is_none());
        let allow_flags = f.placement.flag.is_some() || (f.placement.attr && !f.placement.keyed);
        let allow_value = f.placement.value;
        let has_placement =
            allow_attr_keyed || allow_value || f.placement.positional.is_some() || allow_flags;

        let cfg_ident = format_ident!("__kdl_cfg_{}", ident);
        let acc_ident = format_ident!("__kdl_acc_{}", ident);
        let flag_acc_ident = format_ident!("__kdl_flag_acc_{}", ident);
        let overrides = generate_field_overrides(f);

        let (custom_pos_expr, custom_neg_expr) = match &f.placement.flag {
            Some((pos, neg)) => (
                match pos {
                    Some(s) => quote! { ::core::option::Option::Some(#s) },
                    None => quote! { ::core::option::Option::None },
                },
                match neg {
                    Some(s) => quote! { ::core::option::Option::Some(#s) },
                    None => quote! { ::core::option::Option::None },
                },
            ),
            None => (
                quote! { ::core::option::Option::None },
                quote! { ::core::option::Option::None },
            ),
        };

        scalar_setup.push(quote! {
            let #cfg_ident = ::kdl_config::resolve_field(&struct_config, #overrides);
            let mut #acc_ident: ::kdl_config::helpers::ScalarAccumulator<#value_ty, ()> =
                ::kdl_config::helpers::ScalarAccumulator::new(#cfg_ident.conflict);
        });

        if has_placement && !allow_attr_keyed {
            keyed_arms.push(quote! {
                #kdl_key => {
                    return Err(::kdl_config::KdlConfigError::incompatible_placement(
                        #struct_name_str,
                        #field_name,
                        "keyed attributes are not allowed for this field",
                    ));
                }
            });
        } else {
            let keyed_allowed_expr = if has_placement {
                quote! { true }
            } else {
                quote! {
                    matches!(
                        #cfg_ident.default_placement,
                        ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Attr
                    )
                }
            };
            let convert_keyed = if arena_lt.is_some() {
                quote! {
                    ::kdl_config::convert_fast_value_in_checked::<#value_ty>(
                        __entry.value(),
                        arena,
                        #struct_name_str,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::AttrKeyed,
                    )?
                }
            } else {
                quote! {
                    ::kdl_config::convert_fast_value_checked::<#value_ty>(
                        __entry.value(),
                        #struct_name_str,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::AttrKeyed,
                    )?
                }
            };
            keyed_arms.push(quote! {
                #kdl_key if #keyed_allowed_expr => {
                    __kdl_matched_key = true;
                    claims.claim_entry(__entry_idx);
                    if #cfg_ident.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name_str,
                            #field_name,
                            "explicit values are not allowed in presence-only mode",
                        ));
                    }
                    let __v = #convert_keyed;
                    #acc_ident.push(__v, ());
                }
            });
        }

        if let Some(pos_idx) = f.placement.positional {
            has_any_positional_field = true;
            let pos_buf_ident = format_ident!("__kdl_pos_buf_{}", ident);
            scalar_setup.push(quote! {
                let mut #pos_buf_ident: ::core::option::Option<#value_ty> = ::core::option::Option::None;
            });
            let convert_pos = if arena_lt.is_some() {
                quote! {
                    ::kdl_config::convert_fast_value_in_checked::<#value_ty>(
                        __entry.value(),
                        arena,
                        #struct_name_str,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::AttrPositional,
                    )?
                }
            } else {
                quote! {
                    ::kdl_config::convert_fast_value_checked::<#value_ty>(
                        __entry.value(),
                        #struct_name_str,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::AttrPositional,
                    )?
                }
            };
            positional_arms.push(quote! {
                #pos_idx => {
                    if #cfg_ident.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name_str,
                            #field_name,
                            "explicit values are not allowed in presence-only mode",
                        ));
                    }
                    let __v = #convert_pos;
                    claims.claim_arg(#pos_idx);
                    #pos_buf_ident = ::core::option::Option::Some(__v);
                }
            });
            flag_finishes.insert(
                0,
                quote! {
                    if let ::core::option::Option::Some(__v) = #pos_buf_ident {
                        #acc_ident.push(__v, ());
                    }
                },
            );
        }

        if is_bool {
            has_any_flag_field = true;
            scalar_setup.push(quote! {
                let mut #flag_acc_ident = ::kdl_config::fast_dom::FastFlagAcc::new();
            });
            flag_feeds.push(quote! {
                #flag_acc_ident.feed(
                    __flag_tok,
                    __arg_idx,
                    #kdl_key,
                    #cfg_ident.flag_style,
                    #custom_pos_expr,
                    #custom_neg_expr,
                );
            });
            let flags_allowed_expr = if has_placement {
                quote! { #allow_flags }
            } else {
                quote! {
                    matches!(
                        #cfg_ident.default_placement,
                        ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Attr
                    )
                }
            };
            flag_finishes.push(quote! {
                if let Some(__fm) = #flag_acc_ident.finish(
                    #kdl_key,
                    #cfg_ident.flag_style,
                    #custom_pos_expr,
                    #custom_neg_expr,
                    #struct_name_str,
                    #field_name,
                )? {
                    let __flags_allowed = #flags_allowed_expr;
                    if #has_placement && !#allow_flags {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name_str,
                            #field_name,
                            "flag placement is not allowed for this field",
                        ));
                    }
                    if #cfg_ident.bool_mode == ::kdl_config::BoolMode::ValueOnly && __flags_allowed {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name_str,
                            #field_name,
                            "flag placement is not allowed for value-only bools",
                        ));
                    }
                    if __flags_allowed {
                        if #cfg_ident.bool_mode == ::kdl_config::BoolMode::PresenceOnly && !__fm.value {
                            return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                #struct_name_str,
                                #field_name,
                                "negative flags are not allowed in presence-only mode",
                            ));
                        }
                        let __v: #value_ty = if #is_bool {
                            ::kdl_config::convert_fast_value_checked(
                                &::kdl_config::fast_dom::FastValue::Bool(__fm.value),
                                #struct_name_str,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::AttrFlag,
                            )?
                        } else {
                            unreachable!()
                        };
                        __fm.claim_all(&mut claims);
                        #acc_ident.push(__v, ());
                    }
                }
            });
        }

        let default_expr = generate_missing_expr(
            f,
            value_ty,
            struct_name_str,
            &field_name,
            kdl_key,
            false,
            quote! { ::kdl_config::Placement::Unknown },
        );
        let finalize_value = if f.is_optional {
            quote! { Some(__val) }
        } else {
            quote! { __val }
        };
        scalar_finalizers.push(quote! {
            let #ident: #ty = if let Some((__val, ())) = #acc_ident.finish(#struct_name_str, #field_name, #kdl_key)? {
                #finalize_value
            } else {
                #default_expr
            };
        });
    }

    let entry_pass = if scalar_fields.is_empty() && rest_attrs_fields.is_empty() {
        quote! {}
    } else {
        let pos_block = if has_any_positional_field || has_any_flag_field {
            let pos_match = if has_any_positional_field {
                quote! {
                    match __arg_idx {
                        #(#positional_arms)*
                        _ => {}
                    }
                }
            } else {
                quote! {}
            };
            let flag_block = if has_any_flag_field {
                quote! {
                    if let ::kdl_config::fast_dom::FastValue::String(__flag_cow) = __entry.value() {
                        let __flag_tok = __flag_cow.as_ref();
                        #(#flag_feeds)*
                    }
                }
            } else {
                quote! {}
            };
            quote! {
                #pos_match
                #flag_block
                __arg_idx += 1;
            }
        } else {
            quote! {}
        };

        let arg_idx_decl = if has_any_positional_field || has_any_flag_field {
            quote! { let mut __arg_idx: usize = 0; }
        } else {
            quote! {}
        };

        let keyed_branch = if keyed_arms.is_empty() {
            quote! { __kdl_unclaimed_keyed += 1; }
        } else {
            quote! {
                let mut __kdl_matched_key = false;
                match __key {
                    #(#keyed_arms)*
                    _ => {}
                }
                if !__kdl_matched_key {
                    __kdl_unclaimed_keyed += 1;
                }
            }
        };

        quote! {
            {
                let __kdl_entries = cursor.entries_of(node);
                #arg_idx_decl
                for (__entry_idx, __entry) in __kdl_entries.iter().enumerate() {
                    if let Some(__key) = __entry.name_str() {
                        #keyed_branch
                    } else {
                        #pos_block
                    }
                }
                #(#flag_finishes)*
            }
        }
    };

    let rest_attrs_captures: Vec<TokenStream> = rest_attrs_fields
        .iter()
        .map(|f| {
            let ident = &f.ident;
            if f.is_arena_rest_attrs {
                let empty_expr = if crate::attrs::extract_slice_inner(&f.ty)
                    .is_some_and(|(_, is_mut)| is_mut)
                {
                    quote! { &mut [][..] }
                } else {
                    quote! { &[][..] }
                };
                quote! {
                    let #ident = if __kdl_unclaimed_keyed > 0 {
                        ::kdl_config::fast_dom::stream_capture_rest_attrs_in(
                            cursor.entries_of(node),
                            &mut claims,
                            arena,
                        )
                    } else {
                        #empty_expr
                    };
                }
            } else {
                quote! {
                    let #ident = if __kdl_unclaimed_keyed > 0 {
                        ::kdl_config::fast_dom::stream_capture_rest_attrs(
                            cursor.entries_of(node),
                            &mut claims,
                        )
                    } else {
                        ::std::collections::BTreeMap::new()
                    };
                }
            }
        })
        .collect();

    // Children setup, match arms, and finalizers.
    let single_vec_child_field = named_children_fields.len() == 1
        && named_child_fields.is_empty()
        && value_capable_scalars.is_empty()
        && children_any_fields.is_empty();
    let single_any_vec_field = children_any_fields.len() == 1
        && named_child_fields.is_empty()
        && named_children_fields.is_empty()
        && value_capable_scalars.is_empty();

    let mut child_setup = Vec::new();
    let mut child_match_arms = Vec::new();
    let mut child_finalizers = Vec::new();

    for f in &value_capable_scalars {
        let ident = &f.ident;
        let field_name = ident.to_string();
        let kdl_key = &f.kdl_key;
        let ty = &f.ty;
        let value_ty = if f.is_optional {
            f.inner_type().unwrap()
        } else {
            ty
        };
        let is_bool = f.is_bool;
        let cfg_ident = format_ident!("__kdl_cfg_{}", ident);
        let acc_ident = format_ident!("__kdl_acc_{}", ident);
        let allow_value = f.placement.value;
        let val_allowed_expr = if allow_value {
            quote! { true }
        } else {
            quote! {
                matches!(
                    #cfg_ident.default_placement,
                    ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Value
                )
            }
        };

        let convert_val_bool = if arena_lt.is_some() {
            quote! {
                ::kdl_config::convert_fast_value_in_checked(
                    &::kdl_config::fast_dom::FastValue::Bool(true),
                    arena,
                    #struct_name_str,
                    #field_name,
                    #kdl_key,
                    ::kdl_config::Placement::Value,
                )?
            }
        } else {
            quote! {
                ::kdl_config::convert_fast_value_checked(
                    &::kdl_config::fast_dom::FastValue::Bool(true),
                    #struct_name_str,
                    #field_name,
                    #kdl_key,
                    ::kdl_config::Placement::Value,
                )?
            }
        };
        let convert_val_arg = if arena_lt.is_some() {
            quote! {
                ::kdl_config::convert_fast_value_in_checked::<#value_ty>(
                    __arg,
                    arena,
                    #struct_name_str,
                    #field_name,
                    #kdl_key,
                    ::kdl_config::Placement::Value,
                )?
            }
        } else {
            quote! {
                ::kdl_config::convert_fast_value_checked::<#value_ty>(
                    __arg,
                    #struct_name_str,
                    #field_name,
                    #kdl_key,
                    ::kdl_config::Placement::Value,
                )?
            }
        };

        child_match_arms.push(quote! {
            #kdl_key if #val_allowed_expr => {
                __kdl_child_matched = true;
                let (__argc, __child_has_named, __arg0_pos) = {
                    let __ce = cursor.entries_of(&__child_hdr);
                    let mut __c = 0usize;
                    let mut __named = false;
                    let mut __first = 0usize;
                    for (__i, __e) in __ce.iter().enumerate() {
                        if __e.name.is_some() {
                            __named = true;
                        } else {
                            if __c == 0 {
                                __first = __i;
                            }
                            __c += 1;
                        }
                    }
                    (__c, __named, __first)
                };
                if #cfg_ident.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                    let __child_has_children = cursor.consume_node_body_check_children(&__child_hdr)?;
                    if __argc == 0 && !__child_has_children && !__child_has_named {
                        let __v: #value_ty = #convert_val_bool;
                        #acc_ident.push(__v, ());
                    } else {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name_str,
                            #field_name,
                            "explicit values are not allowed in presence-only mode",
                        ));
                    }
                } else if __argc == 0 {
                    let __child_has_children = cursor.consume_node_body_check_children(&__child_hdr)?;
                    if #is_bool
                        && #cfg_ident.bool_mode != ::kdl_config::BoolMode::ValueOnly
                        && !__child_has_children
                        && !__child_has_named
                    {
                        let __v: #value_ty = #convert_val_bool;
                        #acc_ident.push(__v, ());
                    } else {
                        return Err(::kdl_config::KdlConfigError::missing_required(
                            #struct_name_str,
                            #field_name,
                            #kdl_key,
                            ::kdl_config::Placement::Value,
                        ));
                    }
                } else if __argc == 1 {
                    let __v = {
                        let __arg = cursor.entries_of(&__child_hdr)[__arg0_pos].value();
                        #convert_val_arg
                    };
                    cursor.skip_node_body(&__child_hdr)?;
                    #acc_ident.push(__v, ());
                } else {
                    return Err(::kdl_config::KdlConfigError::too_many(
                        #struct_name_str,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::Value,
                        __argc,
                    ));
                }
            }
        });
    }

    for f in &named_child_fields {
        let ident = &f.ident;
        let field_name = ident.to_string();
        let kdl_key = &f.kdl_key;
        let ty = &f.ty;
        let child_ty = if f.is_optional {
            f.inner_type().unwrap()
        } else {
            ty
        };
        let cfg_ident = format_ident!("__kdl_cfg_{}", ident);
        let acc_ident = format_ident!("__kdl_acc_{}", ident);
        let sib_ident = format_ident!("__kdl_sib_{}", ident);
        let overrides = generate_field_overrides(f);
        let has_explicit = f.placement.child || f.placement.children;
        let allowed_expr = if has_explicit {
            quote! { true }
        } else {
            quote! {
                matches!(
                    #cfg_ident.default_placement,
                    ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Child
                )
            }
        };

        child_setup.push(quote! {
            let #cfg_ident = ::kdl_config::resolve_field(&struct_config, #overrides);
            let mut #acc_ident: ::kdl_config::helpers::ScalarAccumulator<#child_ty, ()> =
                ::kdl_config::helpers::ScalarAccumulator::new(#cfg_ident.conflict);
            let mut #sib_ident: usize = 0;
        });

        let decode_child_call = if let Some(lt) = arena_lt {
            quote! { <#child_ty as ::kdl_config::KdlDecodeIn<#lt>>::decode_stream_in(cursor, &__child_hdr, &__child_ctx, arena) }
        } else {
            quote! { <#child_ty as ::kdl_config::KdlDecode>::decode_stream_body(cursor, &__child_hdr, &__child_ctx) }
        };
        child_match_arms.push(quote! {
            #kdl_key if #allowed_expr => {
                __kdl_child_matched = true;
                let __sib = #sib_ident;
                #sib_ident += 1;
                let __frame = ::kdl_config::fast_dom::FastPathFrame {
                    parent: ctx.path,
                    name: #kdl_key,
                    index: __sib,
                };
                let __child_ctx = ctx.with_frame(&__frame);
                let __v = #decode_child_call
                    .map_err(|err| __child_ctx.enrich_error(err, __child_hdr.span_offset()))?;
                #acc_ident.push(__v, ());
            }
        });

        let default_expr = generate_missing_expr(
            f,
            child_ty,
            struct_name_str,
            &field_name,
            kdl_key,
            false,
            quote! { ::kdl_config::Placement::Child },
        );
        let finalize = if f.is_optional {
            quote! { Some(__val) }
        } else {
            quote! { __val }
        };
        child_finalizers.push(quote! {
            let #ident: #ty = if let Some((__val, ())) = #acc_ident.finish(#struct_name_str, #field_name, #kdl_key)? {
                #finalize
            } else {
                #default_expr
            };
        });
    }

    for f in &named_children_fields {
        let ident = &f.ident;
        let field_name = ident.to_string();
        let kdl_key = &f.kdl_key;
        let ty = &f.ty;
        let is_option_vec = f.is_option_vec;
        let inner_vec_ty = if is_option_vec {
            f.inner_type().unwrap()
        } else {
            ty
        };
        let elem_ty = extract_inner_type(inner_vec_ty).unwrap();
        let vec_ident = format_ident!("__kdl_vec_{}", ident);
        let sib_ident = format_ident!("__kdl_sib_{}", ident);

        let use_arena_col = arena_lt.is_some() && f.is_arena_slice;
        if use_arena_col {
            child_setup.push(quote! {
                let mut #vec_ident: ::kdl_config::ArenaCollector<'_, #elem_ty> = ::kdl_config::ArenaCollector::new();
                let mut #sib_ident: usize = 0;
            });
        } else {
            child_setup.push(quote! {
                let mut #vec_ident: ::std::vec::Vec<#elem_ty> = ::std::vec::Vec::new();
                let mut #sib_ident: usize = 0;
            });
        }

        let reserve_first = if single_vec_child_field {
            let reserve_stmt = if use_arena_col {
                quote! { #vec_ident.reserve_in(arena, __est); }
            } else {
                quote! { #vec_ident.reserve(__est); }
            };
            quote! {
                if #vec_ident.is_empty()
                    && (node.is_document_root || ctx.path.is_none_or(|p| p.parent.is_none()))
                {
                    let __item_bytes = cursor.pos().saturating_sub(__child_hdr.start).max(16);
                    let __raw = cursor.remaining_bytes() / __item_bytes;
                    if __raw > 3 {
                        let __est = (__raw + (__raw >> 5) + 2).min(4096);
                        #reserve_stmt
                    }
                }
            }
        } else {
            quote! {}
        };

        let decode_elem_call = if let Some(lt) = arena_lt {
            quote! { <#elem_ty as ::kdl_config::KdlDecodeIn<#lt>>::decode_stream_in(cursor, &__child_hdr, &__child_ctx, arena) }
        } else {
            quote! { <#elem_ty as ::kdl_config::KdlDecode>::decode_stream_body(cursor, &__child_hdr, &__child_ctx) }
        };
        let push_stmt = if use_arena_col {
            quote! { #vec_ident.push(arena, __v); }
        } else {
            quote! { #vec_ident.push(__v); }
        };
        child_match_arms.push(quote! {
            #kdl_key => {
                __kdl_child_matched = true;
                let __sib = #sib_ident;
                #sib_ident += 1;
                let __frame = ::kdl_config::fast_dom::FastPathFrame {
                    parent: ctx.path,
                    name: #kdl_key,
                    index: __sib,
                };
                let __child_ctx = ctx.with_frame(&__frame);
                let __v = #decode_elem_call
                    .map_err(|err| __child_ctx.enrich_error(err, __child_hdr.span_offset()))?;
                #reserve_first
                #push_stmt
            }
        });

        let default_expr = generate_missing_expr(
            f,
            inner_vec_ty,
            struct_name_str,
            &field_name,
            kdl_key,
            true,
            quote! { ::kdl_config::Placement::Children },
        );
        let finished_val = if use_arena_col {
            quote! { #vec_ident.finish(arena) }
        } else {
            quote! { #vec_ident }
        };
        let finalize = if is_option_vec {
            quote! { Some(#finished_val) }
        } else {
            finished_val
        };
        child_finalizers.push(quote! {
            let #ident: #ty = if !#vec_ident.is_empty() {
                #finalize
            } else {
                #default_expr
            };
        });
    }

    let (any_child_setup, any_child_dispatch, any_child_finalizer) =
        if let Some(&f) = children_any_fields.first() {
            let ident = &f.ident;
            let field_name = ident.to_string();
            let kdl_key = &f.kdl_key;
            let ty = &f.ty;
            let cfg_ident = format_ident!("__kdl_cfg_{}", ident);
            let overrides = generate_field_overrides(f);
            match field_kind(f) {
                FieldKind::NodeVec => {
                    let is_option_vec = f.is_option_vec;
                    let inner_vec_ty = if is_option_vec {
                        f.inner_type().unwrap()
                    } else {
                        ty
                    };
                    let elem_ty = extract_inner_type(inner_vec_ty).unwrap();
                    let allowed_expr = if f.placement.children_any {
                        quote! { true }
                    } else {
                        quote! {
                            matches!(
                                #cfg_ident.default_placement,
                                ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Child
                            )
                        }
                    };
                    let default_expr = generate_missing_expr(
                        f,
                        inner_vec_ty,
                        struct_name_str,
                        &field_name,
                        kdl_key,
                        true,
                        quote! { ::kdl_config::Placement::Children },
                    );
                    let use_arena_col = arena_lt.is_some() && f.is_arena_slice;
                    let finished_any = if use_arena_col {
                        quote! { __kdl_any_vals.finish(arena) }
                    } else {
                        quote! { __kdl_any_vals }
                    };
                    let finalize = if is_option_vec {
                        quote! { Some(#finished_any) }
                    } else {
                        finished_any
                    };
                    let reserve_first = if single_any_vec_field {
                        let reserve_stmt = if use_arena_col {
                            quote! { __kdl_any_vals.reserve_in(arena, __est); }
                        } else {
                            quote! { __kdl_any_vals.reserve(__est); }
                        };
                        quote! {
                            if __kdl_any_vals.is_empty()
                                && (node.is_document_root || ctx.path.is_none_or(|p| p.parent.is_none()))
                            {
                                let __item_bytes = cursor.pos().saturating_sub(__child_hdr.start).max(16);
                                let __raw = cursor.remaining_bytes() / __item_bytes;
                                if __raw > 3 {
                                    let __est = (__raw + (__raw >> 5) + 2).min(4096);
                                    #reserve_stmt
                                }
                            }
                        }
                    } else {
                        quote! {}
                    };
                    let any_vals_init = if use_arena_col {
                        quote! { let mut __kdl_any_vals: ::kdl_config::ArenaCollector<'_, #elem_ty> = ::kdl_config::ArenaCollector::new(); }
                    } else {
                        quote! { let mut __kdl_any_vals: ::std::vec::Vec<#elem_ty> = ::std::vec::Vec::new(); }
                    };
                    let any_accepts_call = if let Some(lt) = arena_lt {
                        quote! { <#elem_ty as ::kdl_config::KdlDecodeIn<#lt>>::accepts_node_name(__child_hdr.name_str()) }
                    } else {
                        quote! { <#elem_ty as ::kdl_config::KdlDecode>::accepts_node_name(__child_hdr.name_str()) }
                    };
                    let any_decode_call = if let Some(lt) = arena_lt {
                        quote! { <#elem_ty as ::kdl_config::KdlDecodeIn<#lt>>::decode_stream_in(cursor, &__child_hdr, &__child_ctx, arena) }
                    } else {
                        quote! { <#elem_ty as ::kdl_config::KdlDecode>::decode_stream_body(cursor, &__child_hdr, &__child_ctx) }
                    };
                    let any_push_stmt = if use_arena_col {
                        quote! { __kdl_any_vals.push(arena, __v); }
                    } else {
                        quote! { __kdl_any_vals.push(__v); }
                    };
                    (
                        quote! {
                            let #cfg_ident = ::kdl_config::resolve_field(&struct_config, #overrides);
                            #any_vals_init
                            let mut __kdl_any_sibs = ::kdl_config::fast_dom::StreamSiblingTracker::new();
                        },
                        quote! {
                            let __sib = __kdl_any_sibs.next_index(
                                __child_hdr.borrowed_name_str(),
                                __child_hdr.name_str(),
                            );
                            if !__kdl_child_matched && #allowed_expr && #any_accepts_call {
                                let __frame = ::kdl_config::fast_dom::FastPathFrame {
                                    parent: ctx.path,
                                    name: __child_hdr.name_str(),
                                    index: __sib,
                                };
                                let __child_ctx = ctx.with_frame(&__frame);
                                match #any_decode_call {
                                    Ok(__v) => {
                                        __kdl_child_matched = true;
                                        #reserve_first
                                        #any_push_stmt
                                    }
                                    Err(err) => match err.kind {
                                        ::kdl_config::ErrorKind::NodeNameMismatch { .. }
                                        | ::kdl_config::ErrorKind::NoMatchingChoice { .. } => {
                                            __kdl_child_may_be_consumed = true;
                                        }
                                        _ => return Err(__child_ctx.enrich_error(err, __child_hdr.span_offset())),
                                    },
                                }
                            }
                        },
                        quote! {
                            let #ident: #ty = if !__kdl_any_vals.is_empty() {
                                #finalize
                            } else {
                                #default_expr
                            };
                        },
                    )
                }
                FieldKind::Node => {
                    let child_ty = if f.is_optional {
                        f.inner_type().unwrap()
                    } else {
                        ty
                    };
                    let default_expr = generate_missing_expr(
                        f,
                        child_ty,
                        struct_name_str,
                        &field_name,
                        kdl_key,
                        false,
                        quote! { ::kdl_config::Placement::Child },
                    );
                    let finalize = if f.is_optional {
                        quote! { Some(__val) }
                    } else {
                        quote! { __val }
                    };
                    let any_accepts_call = if let Some(lt) = arena_lt {
                        quote! { <#child_ty as ::kdl_config::KdlDecodeIn<#lt>>::accepts_node_name(__child_hdr.name_str()) }
                    } else {
                        quote! { <#child_ty as ::kdl_config::KdlDecode>::accepts_node_name(__child_hdr.name_str()) }
                    };
                    let any_decode_call = if let Some(lt) = arena_lt {
                        quote! { <#child_ty as ::kdl_config::KdlDecodeIn<#lt>>::decode_stream_in(cursor, &__child_hdr, &__child_ctx, arena) }
                    } else {
                        quote! { <#child_ty as ::kdl_config::KdlDecode>::decode_stream_body(cursor, &__child_hdr, &__child_ctx) }
                    };
                    (
                        quote! {
                            let #cfg_ident = ::kdl_config::resolve_field(&struct_config, #overrides);
                            let mut __kdl_any_acc: ::kdl_config::helpers::ScalarAccumulator<#child_ty, ()> =
                                ::kdl_config::helpers::ScalarAccumulator::new(#cfg_ident.conflict);
                            let mut __kdl_any_sibs = ::kdl_config::fast_dom::StreamSiblingTracker::new();
                        },
                        quote! {
                            let __sib = __kdl_any_sibs.next_index(
                                __child_hdr.borrowed_name_str(),
                                __child_hdr.name_str(),
                            );
                            if !__kdl_child_matched && #any_accepts_call {
                                let __frame = ::kdl_config::fast_dom::FastPathFrame {
                                    parent: ctx.path,
                                    name: __child_hdr.name_str(),
                                    index: __sib,
                                };
                                let __child_ctx = ctx.with_frame(&__frame);
                                match #any_decode_call {
                                    Ok(__v) => {
                                        __kdl_child_matched = true;
                                        __kdl_any_acc.push(__v, ());
                                    }
                                    Err(err) => match err.kind {
                                        ::kdl_config::ErrorKind::NodeNameMismatch { .. }
                                        | ::kdl_config::ErrorKind::NoMatchingChoice { .. } => {
                                            __kdl_child_may_be_consumed = true;
                                        }
                                        _ => return Err(__child_ctx.enrich_error(err, __child_hdr.span_offset())),
                                    },
                                }
                            }
                        },
                        quote! {
                            let #ident: #ty = if let Some((__val, ())) = __kdl_any_acc.finish(#struct_name_str, #field_name, #kdl_key)? {
                                #finalize
                            } else {
                                #default_expr
                            };
                        },
                    )
                }
                _ => unreachable!(),
            }
        } else {
            (quote! {}, quote! {}, quote! {})
        };

    let rest_children_init: Vec<TokenStream> = rest_children_fields
        .iter()
        .map(|f| {
            let ident = &f.ident;
            if arena_lt.is_some() && f.is_arena_rest_children {
                let col_ident = format_ident!("__kdl_rc_{}", ident);
                quote! {
                    let mut #col_ident: ::kdl_config::ArenaCollector<'_, ::kdl_config::ArenaNode<'_>> =
                        ::kdl_config::ArenaCollector::new();
                }
            } else {
                quote! {
                    let mut #ident: ::std::vec::Vec<::kdl_config::KdlNode> = ::std::vec::Vec::new();
                }
            }
        })
        .collect();
    let rest_children_finish: Vec<TokenStream> = rest_children_fields
        .iter()
        .filter_map(|f| {
            if arena_lt.is_some() && f.is_arena_rest_children {
                let ident = &f.ident;
                let col_ident = format_ident!("__kdl_rc_{}", ident);
                Some(quote! {
                    let #ident = #col_ident.finish(arena);
                })
            } else {
                None
            }
        })
        .collect();

    let unmatched_child_action = if !rest_children_fields.is_empty() {
        if rest_children_fields.len() == 1 {
            let f = rest_children_fields[0];
            let ident = &f.ident;
            if arena_lt.is_some() && f.is_arena_rest_children {
                let col_ident = format_ident!("__kdl_rc_{}", ident);
                quote! {
                    let __mat = cursor.materialize_arena_node(&__child_hdr, arena)?;
                    #col_ident.push(arena, __mat);
                }
            } else {
                quote! {
                    #ident.push(cursor.materialize_kdl_node(&__child_hdr)?);
                }
            }
        } else {
            let idents: Vec<&Ident> = rest_children_fields.iter().map(|f| &f.ident).collect();
            quote! {
                let __mat = cursor.materialize_kdl_node(&__child_hdr)?;
                #(#idents.push(__mat.clone());)*
            }
        }
    } else {
        quote! {
            if struct_config.deny_unknown && __kdl_unknown_child_err.is_none() {
                __kdl_unknown_child_err = ::core::option::Option::Some(
                    ::kdl_config::KdlConfigError::unknown_child(
                        #struct_name_str,
                        __child_hdr.raw_name(),
                        &[#(#valid_child_names),*],
                    ),
                );
            }
            if __kdl_child_may_be_consumed {
                cursor.skip_whole_node(&__child_hdr)?;
            } else {
                cursor.skip_node_body(&__child_hdr)?;
            }
        }
    };

    let needs_child_loop = !child_match_arms.is_empty()
        || !children_any_fields.is_empty()
        || !rest_children_fields.is_empty();

    let child_stream_body = if !needs_child_loop {
        quote! {
            if struct_config.deny_unknown {
                while let ::core::option::Option::Some(__child_hdr) = cursor.next_node_header(!node.is_document_root)? {
                    if __kdl_unknown_child_err.is_none() {
                        __kdl_unknown_child_err = ::core::option::Option::Some(
                            ::kdl_config::KdlConfigError::unknown_child(
                                #struct_name_str,
                                __child_hdr.raw_name(),
                                &[#(#valid_child_names),*],
                            ),
                        );
                    }
                    cursor.skip_node_body(&__child_hdr)?;
                }
                cursor.finish_children_block(node)?;
            } else {
                cursor.skip_node_body(node)?;
            }
        }
    } else {
        let named_dispatch = if child_match_arms.is_empty() {
            quote! {}
        } else {
            quote! {
                match __child_hdr.name_str() {
                    #(#child_match_arms)*
                    _ => {}
                }
            }
        };
        quote! {
            while let ::core::option::Option::Some(__child_hdr) = cursor.next_node_header(!node.is_document_root)? {
                let mut __kdl_child_matched = false;
                let mut __kdl_child_may_be_consumed = false;
                #named_dispatch
                #any_child_dispatch
                if !__kdl_child_matched {
                    #unmatched_child_action
                }
            }
            cursor.finish_children_block(node)?;
        }
    };

    let field_names: Vec<&Ident> = fields.iter().map(|f| &f.ident).collect();

    let method_body = quote! {
        let result = (|| {
            #validate_name
            let struct_overrides = #struct_overrides;
            let struct_config = ::kdl_config::resolve_struct(ctx.config, struct_overrides);
            let mut claims = ::kdl_config::helpers::Claims::new();
            let mut __kdl_unclaimed_keyed: usize = 0;

            #(#modifier_stmts)*
            #(#scalar_setup)*
            #entry_pass
            #(#rest_attrs_captures)*

            let mut __kdl_unknown_entry_err: ::core::option::Option<::kdl_config::KdlConfigError> = ::core::option::Option::None;
            if struct_config.deny_unknown {
                if let ::core::result::Result::Err(__err) = ::kdl_config::fast_dom::stream_check_unknown_entries(
                    &claims,
                    cursor.entries_of(node),
                    #struct_name_str,
                    &[#(#valid_attr_keys),*],
                ) {
                    __kdl_unknown_entry_err = ::core::option::Option::Some(__err);
                }
            }

            cursor.release_entries(node);

            #(#child_setup)*
            #any_child_setup
            #(#rest_children_init)*
            let mut __kdl_unknown_child_err: ::core::option::Option<::kdl_config::KdlConfigError> = ::core::option::Option::None;
            if node.has_children_block {
                #child_stream_body
            }

            #(#scalar_finalizers)*
            #(#child_finalizers)*
            #any_child_finalizer
            #(#rest_children_finish)*

            if let ::core::option::Option::Some(__err) = __kdl_unknown_entry_err {
                return ::core::result::Result::Err(__err);
            }
            if let ::core::option::Option::Some(__err) = __kdl_unknown_child_err {
                return ::core::result::Result::Err(__err);
            }

            let mut __kdl_value = Self {
                #(#field_names,)*
                #(#skipped_fields: ::std::default::Default::default(),)*
            };

            #post_decode
            Ok(__kdl_value)
        })();

        result.map_err(|err| ctx.enrich_error(err, node.span_offset()))
    };

    if let Some(lt) = arena_lt {
        Some(quote! {
            #[allow(clippy::result_large_err, unused_mut, unused_variables)]
            fn decode_stream_in(
                cursor: &mut ::kdl_config::fast_dom::StreamCursor<#lt>,
                node: &::kdl_config::fast_dom::StreamNodeHeader<#lt>,
                ctx: &::kdl_config::fast_dom::FastDecodeContext<'_>,
                arena: &#lt ::kdl_config::KdlArena,
            ) -> ::core::result::Result<Self, ::kdl_config::KdlConfigError> {
                #method_body
            }
        })
    } else {
        Some(quote! {
            const SUPPORTS_STREAM_DECODE: bool = true;

            #[allow(clippy::result_large_err, unused_mut, unused_variables)]
            fn decode_stream_body<'src>(
                cursor: &mut ::kdl_config::fast_dom::StreamCursor<'src>,
                node: &::kdl_config::fast_dom::StreamNodeHeader<'src>,
                ctx: &::kdl_config::fast_dom::FastDecodeContext<'_>,
            ) -> ::core::result::Result<Self, ::kdl_config::KdlConfigError> {
                #method_body
            }
        })
    }
}

pub(crate) fn generate_struct_overrides(struct_attrs: &StructAttrs) -> TokenStream {
    let default_placement = match struct_attrs.default_placement {
        Some(DefaultPlacement::Exhaustive) => {
            quote! { Some(::kdl_config::DefaultPlacement::Exhaustive) }
        }
        Some(DefaultPlacement::Attr) => {
            quote! { Some(::kdl_config::DefaultPlacement::Attr) }
        }
        Some(DefaultPlacement::Value) => {
            quote! { Some(::kdl_config::DefaultPlacement::Value) }
        }
        Some(DefaultPlacement::Child) => {
            quote! { Some(::kdl_config::DefaultPlacement::Child) }
        }
        None => quote! { None },
    };

    let default_bool = match struct_attrs.default_bool {
        Some(BoolMode::PresenceAndValue) => {
            quote! { Some(::kdl_config::BoolMode::PresenceAndValue) }
        }
        Some(BoolMode::ValueOnly) => quote! { Some(::kdl_config::BoolMode::ValueOnly) },
        Some(BoolMode::PresenceOnly) => {
            quote! { Some(::kdl_config::BoolMode::PresenceOnly) }
        }
        None => quote! { None },
    };

    let default_flag_style = match struct_attrs.default_flag_style {
        Some(FlagStyle::Both) => quote! { Some(::kdl_config::FlagStyle::Both) },
        Some(FlagStyle::ValueNo) => quote! { Some(::kdl_config::FlagStyle::ValueNo) },
        Some(FlagStyle::WithWithout) => {
            quote! { Some(::kdl_config::FlagStyle::WithWithout) }
        }
        None => quote! { None },
    };

    let default_conflict = match struct_attrs.default_conflict {
        Some(ConflictPolicy::Error) => quote! { Some(::kdl_config::ConflictPolicy::Error) },
        Some(ConflictPolicy::First) => quote! { Some(::kdl_config::ConflictPolicy::First) },
        Some(ConflictPolicy::Last) => quote! { Some(::kdl_config::ConflictPolicy::Last) },
        Some(ConflictPolicy::Append) => {
            quote! { Some(::kdl_config::ConflictPolicy::Append) }
        }
        None => quote! { None },
    };

    let deny_unknown = match struct_attrs.deny_unknown {
        Some(true) => quote! { Some(true) },
        Some(false) => quote! { Some(false) },
        None => quote! { None },
    };

    quote! {
        ::kdl_config::StructOverrides {
            default_placement: #default_placement,
            default_bool: #default_bool,
            default_flag_style: #default_flag_style,
            default_conflict: #default_conflict,
            deny_unknown: #deny_unknown,
        }
    }
}

pub(crate) fn generate_field_parser(field: &FieldInfo, struct_name: &str) -> TokenStream {
    if field.rest_attrs || field.rest_children {
        return quote! {};
    }
    if (field.is_hashmap || field.is_btreemap) && field.collection.is_none() {
        return quote! { compile_error!("HashMap/BTreeMap fields require #[kdl(registry)] or #[kdl(children_map)]"); };
    }
    if crate::attrs::extract_registry_vec_value(&field.ty).is_some() && field.collection.is_none() {
        return quote! { compile_error!("Vec<(String, T)> fields require #[kdl(registry)] or #[kdl(children_map)]"); };
    }

    let field_overrides = generate_field_overrides(field);
    let mark_usage = generate_usage_marks(field);

    let kind = field_kind(field);

    if field
        .select
        .as_ref()
        .and_then(|spec| spec.opts.inject.as_ref())
        .is_some()
    {
        match kind {
            FieldKind::Node | FieldKind::NodeVec | FieldKind::Collection => {}
            _ => {
                return quote! { compile_error!("inject is only supported for child/children/registry/children_map fields"); };
            }
        }
    }

    let parser = match kind {
        FieldKind::Collection => {
            let collection = field
                .collection
                .as_ref()
                .expect("collection fields must have a spec");
            generate_collection_parser(field, struct_name, &field_overrides, mark_usage, collection)
        }
        FieldKind::Flatten => {
            generate_flatten_parser(field, struct_name, &field_overrides, mark_usage)
        }
        FieldKind::NodeVec => {
            generate_node_vec_parser(field, struct_name, &field_overrides, mark_usage)
        }
        FieldKind::Node => generate_node_parser(field, struct_name, &field_overrides, mark_usage),
        FieldKind::ValueVec => {
            generate_value_vec_parser(field, struct_name, &field_overrides, mark_usage)
        }
        FieldKind::ValueScalar => {
            generate_value_scalar_parser(field, struct_name, &field_overrides, mark_usage)
        }
        FieldKind::Modifier => generate_modifier_parser(field),
    };

    let validation = generate_field_validation(field, struct_name, &kind);

    // For non-scalar fields with validations, emit a default None offset variable.
    // Scalar fields emit their own offset variable in generate_value_scalar_parser.
    let has_validations = !field.schema.validations.is_empty();
    let offset_decl = if has_validations && !matches!(kind, FieldKind::ValueScalar) {
        let field_offset_ident = format_ident!("__kdl_field_offset_{}", field.ident);
        quote! { let #field_offset_ident: ::core::option::Option<usize> = ::core::option::Option::None; }
    } else {
        quote! {}
    };
    quote! {
        #parser
        #offset_decl
        #validation
    }
}

fn generate_field_overrides(field: &FieldInfo) -> TokenStream {
    let bool_mode = match field.bool_mode {
        Some(BoolMode::PresenceAndValue) => {
            quote! { Some(::kdl_config::BoolMode::PresenceAndValue) }
        }
        Some(BoolMode::ValueOnly) => quote! { Some(::kdl_config::BoolMode::ValueOnly) },
        Some(BoolMode::PresenceOnly) => {
            quote! { Some(::kdl_config::BoolMode::PresenceOnly) }
        }
        None => quote! { None },
    };

    let flag_style = match field.flag_style {
        Some(FlagStyle::Both) => quote! { Some(::kdl_config::FlagStyle::Both) },
        Some(FlagStyle::ValueNo) => quote! { Some(::kdl_config::FlagStyle::ValueNo) },
        Some(FlagStyle::WithWithout) => {
            quote! { Some(::kdl_config::FlagStyle::WithWithout) }
        }
        None => quote! { None },
    };

    let conflict = match field.conflict {
        Some(ConflictPolicy::Error) => quote! { Some(::kdl_config::ConflictPolicy::Error) },
        Some(ConflictPolicy::First) => quote! { Some(::kdl_config::ConflictPolicy::First) },
        Some(ConflictPolicy::Last) => quote! { Some(::kdl_config::ConflictPolicy::Last) },
        Some(ConflictPolicy::Append) => {
            quote! { Some(::kdl_config::ConflictPolicy::Append) }
        }
        None if field.is_vec || field.is_option_vec => {
            // Vec fields default to append because multiple sources form one collection.
            quote! { Some(::kdl_config::ConflictPolicy::Append) }
        }
        None => quote! { None },
    };

    quote! {
        ::kdl_config::FieldOverrides {
            bool_mode: #bool_mode,
            flag_style: #flag_style,
            conflict: #conflict,
        }
    }
}

fn path_claims_shadow(field: &FieldInfo) -> TokenStream {
    if field.path.is_some() {
        quote! { let mut claims = ::kdl_config::helpers::Claims::new(); }
    } else {
        quote! {}
    }
}

fn path_parent_claims(field: &FieldInfo) -> TokenStream {
    let path = match field.path.as_ref() {
        Some(path) => path,
        None => return quote! {},
    };
    let first = path
        .segments
        .first()
        .expect("path requires at least one segment");
    let claim_block = if path.absolute {
        quote! {
            if let Some(root) = ctx.root {
                if ::core::ptr::eq(root, node) {
                    for (idx, child) in node.iter_children().enumerate() {
                        if child.name_str() == #first {
                            claims.claim_child(idx);
                        }
                    }
                }
            }
        }
    } else {
        quote! {
            for (idx, child) in node.iter_children().enumerate() {
                if child.name_str() == #first {
                    claims.claim_child(idx);
                }
            }
        }
    };

    quote! {
        if struct_config.deny_unknown {
            #claim_block
        }
    }
}

fn wrap_path_scan(
    field: &FieldInfo,
    struct_name: &str,
    field_name: &str,
    kdl_key: &str,
    scan_block: TokenStream,
) -> TokenStream {
    let path = match field.path.as_ref() {
        Some(path) => path,
        None => return scan_block,
    };

    let path_candidates_ident = format_ident!("__kdl_path_candidates_{}", field.ident);
    let path_candidate_ident = format_ident!("__kdl_path_candidate_{}", field.ident);
    let path_ctx_ident = format_ident!("__kdl_path_ctx_{}", field.ident);
    let path_segments: Vec<TokenStream> = path
        .segments
        .iter()
        .map(|segment| quote! { #segment })
        .collect();
    let path_segments_expr = quote! { &[#(#path_segments),*] };
    let path_raw = &path.raw;

    let resolve_expr = if path.absolute {
        quote! {
            if let (Some(root), Some(root_path)) = (ctx.root, ctx.root_path.as_ref()) {
                ::kdl_config::helpers::resolve_path_candidates(root, Some(root_path), #path_segments_expr)
            } else {
                return Err(::kdl_config::KdlConfigError {
                    struct_name: #struct_name.to_string(),
                    field_name: Some(#field_name.to_string()),
                    kdl_key: Some(#kdl_key.to_string()),
                    placement: ::kdl_config::Placement::Unknown,
                    required: false,
                    kind: ::kdl_config::ErrorKind::Custom(format!(
                        "absolute path '{}' requires root context",
                        #path_raw
                    )),
                    node_path: None,
                    location: None,
                });
            }
        }
    } else {
        quote! {
            ::kdl_config::helpers::resolve_path_candidates(node, ctx.path.as_ref(), #path_segments_expr)
        }
    };

    quote! {
        let #path_candidates_ident = { #resolve_expr };
        for #path_candidate_ident in #path_candidates_ident {
            let node = #path_candidate_ident.node;
            let #path_ctx_ident = if let Some(ref path) = #path_candidate_ident.path {
                ctx.with_path(path.clone())
            } else {
                ctx.clone()
            };
            let ctx = &#path_ctx_ident;
            let __kdl_scan_result: ::core::result::Result<(), ::kdl_config::KdlConfigError> = (|| {
                #scan_block
                Ok(())
            })();
            if let Err(err) = __kdl_scan_result {
                return Err(err.with_context(ctx.source, ctx.path.as_ref(), Some(node.span().offset())));
            }
        }
    }
}

fn generate_usage_marks(field: &FieldInfo) -> TokenStream {
    let _ = field;
    quote! {}
}

pub(crate) fn generate_skip_marks(field: &FieldInfo, struct_name: &str) -> TokenStream {
    if field.is_modifier {
        return quote! {};
    }

    if let Some(path) = field.path.as_ref() {
        let _ = path;
        return path_parent_claims(field);
    }

    let key = field.kdl_key.clone();
    let field_name = field.ident.to_string();
    let field_overrides = generate_field_overrides(field);

    if let Some(collection) = field.collection.as_ref() {
        let claims = match &collection.mode {
            CollectionMode::Registry { container } => {
                quote! {
                    for (idx, child) in node.iter_children().enumerate() {
                        if child.name_str() == #container {
                            claims.claim_child(idx);
                        }
                    }
                }
            }
            CollectionMode::ChildrenMapNode { node } => {
                quote! {
                    for (idx, child) in node.iter_children().enumerate() {
                        if child.name_str() == #node {
                            claims.claim_child(idx);
                        }
                    }
                }
            }
            CollectionMode::ChildrenMapAll => {
                quote! {
                    for (idx, _child) in node.iter_children().enumerate() {
                        claims.claim_child(idx);
                    }
                }
            }
        };
        return quote! {
            if struct_config.deny_unknown {
                #claims
            }
        };
    }

    let mut marks = Vec::new();
    let has_explicit = field.placement.attr
        || field.placement.keyed
        || field.placement.positional.is_some()
        || field.placement.positional_list
        || field.placement.flag.is_some()
        || field.placement.value
        || field.placement.child
        || field.placement.children
        || field.placement.children_any;

    if has_explicit {
        if field.placement.children_any {
            marks.push(quote! {
                for (idx, _child) in node.iter_children().enumerate() {
                    claims.claim_child(idx);
                }
            });
        }
        if field.placement.attr || field.placement.keyed {
            marks.push(quote! { claims.claim_attr_on(node, #key); });
        }
        if let Some(idx) = field.placement.positional {
            marks.push(quote! { claims.claim_arg(#idx); });
        }
        if field.placement.positional_list {
            marks.push(quote! {
                for idx in 0..::kdl_config::helpers::arg_count(node) {
                    claims.claim_arg(idx);
                }
            });
        }
        if field.placement.value || field.placement.child || field.placement.children {
            marks.push(quote! {
                for (idx, child) in node.iter_children().enumerate() {
                    if child.name_str() == #key {
                        claims.claim_child(idx);
                    }
                }
            });
        }
    } else {
        match field_kind(field) {
            FieldKind::ValueScalar | FieldKind::ValueVec => {
                marks.push(quote! {
                    match struct_config.default_placement {
                        ::kdl_config::DefaultPlacement::Exhaustive => {
                            claims.claim_attr_on(node, #key);
                            for (idx, child) in node.iter_children().enumerate() {
                                if child.name_str() == #key {
                                    claims.claim_child(idx);
                                }
                            }
                        }
                        ::kdl_config::DefaultPlacement::Attr => {
                            claims.claim_attr_on(node, #key);
                        }
                        ::kdl_config::DefaultPlacement::Value | ::kdl_config::DefaultPlacement::Child => {
                            for (idx, child) in node.iter_children().enumerate() {
                                if child.name_str() == #key {
                                    claims.claim_child(idx);
                                }
                            }
                        }
                    }
                });
            }
            FieldKind::Node | FieldKind::NodeVec => {
                marks.push(quote! {
                    match struct_config.default_placement {
                        ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Child => {
                            for (idx, child) in node.iter_children().enumerate() {
                                if child.name_str() == #key {
                                    claims.claim_child(idx);
                                }
                            }
                        }
                        ::kdl_config::DefaultPlacement::Attr | ::kdl_config::DefaultPlacement::Value => {}
                    }
                });
            }
            FieldKind::Flatten => {
                marks.push(quote! {
                    claims.claim_all_attrs_on(node);
                    for idx in 0..::kdl_config::helpers::arg_count(node) {
                        claims.claim_arg(idx);
                    }
                    for (idx, _child) in node.iter_children().enumerate() {
                        claims.claim_child(idx);
                    }
                });
            }
            FieldKind::Collection => {}
            FieldKind::Modifier => {}
        }
    }

    if field.is_bool {
        let (custom_pos, custom_neg) = match &field.placement.flag {
            Some((pos, neg)) => (pos.clone(), neg.clone()),
            None => (None, None),
        };
        let custom_pos_expr = match custom_pos {
            Some(ref s) => quote! { Some(#s) },
            None => quote! { None },
        };
        let custom_neg_expr = match custom_neg {
            Some(ref s) => quote! { Some(#s) },
            None => quote! { None },
        };
        let allow_flags =
            field.placement.flag.is_some() || (field.placement.attr && !field.placement.keyed);
        let has_explicit_expr = has_explicit;
        marks.push(quote! {
            let field_config = ::kdl_config::resolve_field(&struct_config, #field_overrides);
            let custom_pos: ::core::option::Option<&str> = #custom_pos_expr;
            let custom_neg: ::core::option::Option<&str> = #custom_neg_expr;
            let flags_allowed = if #has_explicit_expr {
                #allow_flags
            } else {
                matches!(field_config.default_placement, ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Attr)
            };
            if flags_allowed && field_config.bool_mode != ::kdl_config::BoolMode::ValueOnly {
                let _ = ::kdl_config::helpers::scan_flag_with_style_claimed(
                    node,
                    #key,
                    field_config.flag_style,
                    custom_pos,
                    custom_neg,
                    #struct_name,
                    #field_name,
                    Some(&mut claims),
                )?;
            }
        });
    }

    if marks.is_empty() {
        quote! {}
    } else {
        quote! {
            if struct_config.deny_unknown {
                #(#marks)*
            }
        }
    }
}

fn generate_modifier_parser(field: &FieldInfo) -> TokenStream {
    let field_ident = &field.ident;
    let ty = &field.ty;

    if field.is_optional {
        quote! {
            let #field_ident: #ty = if node.modifier() == ::kdl_config::Modifier::Inherit {
                None
            } else {
                Some(node.modifier())
            };
        }
    } else {
        quote! {
            let #field_ident: #ty = node.modifier();
        }
    }
}

fn generate_value_scalar_parser(
    field: &FieldInfo,
    struct_name: &str,
    field_overrides: &TokenStream,
    mark_usage: TokenStream,
) -> TokenStream {
    let field_ident = &field.ident;
    let field_name = field.ident.to_string();
    let kdl_key = &field.kdl_key;
    let ty = &field.ty;
    let value_ty = if field.is_optional {
        field.inner_type().unwrap()
    } else {
        ty
    };
    // When from/try_from is set, parse as the intermediate type.
    // Shadow value_ty so all convert_value_checked calls use the intermediate type.
    let field_value_ty = value_ty;
    let value_ty: &syn::Type = match &field.from_type {
        Some(ft) => ft,
        None => field_value_ty,
    };
    let attr_value_ident = format_ident!("__kdl_attr_value_{}", field_ident);
    let arg_value_ident = format_ident!("__kdl_arg_value_{}", field_ident);
    let child_ident = format_ident!("__kdl_child_{}", field_ident);

    let child_arg_ident = format_ident!("__kdl_child_arg_{}", field_ident);

    let is_optional = field.is_optional;
    let is_bool = field.is_bool;
    let source_ident = format_ident!("__KdlScalarSource_{}", snake_to_upper_camel(field_ident));
    let candidates_ident = format_ident!("__kdl_scalar_candidates_{}", field_ident);

    let allow_attr_keyed =
        field.placement.keyed || (field.placement.attr && field.placement.flag.is_none());
    let allow_attr_positional = field.placement.positional;
    let allow_attr_positional_list = field.placement.positional_list;
    let pos_index_expr = match allow_attr_positional {
        Some(idx) => quote! { Some(#idx) },
        None => quote! { None },
    };
    let allow_value = field.placement.value;
    let allow_flags =
        field.placement.flag.is_some() || (field.placement.attr && !field.placement.keyed);

    let (custom_pos, custom_neg) = match &field.placement.flag {
        Some((pos, neg)) => (pos.clone(), neg.clone()),
        None => (None, None),
    };

    let custom_pos_expr = match custom_pos {
        Some(ref s) => quote! { Some(#s) },
        None => quote! { None },
    };
    let custom_neg_expr = match custom_neg {
        Some(ref s) => quote! { Some(#s) },
        None => quote! { None },
    };

    let default_expr = generate_missing_expr(
        field,
        field_value_ty,
        struct_name,
        &field_name,
        kdl_key,
        false,
        quote! { ::kdl_config::Placement::Unknown },
    );
    // Generate from/try_from conversion step (intermediate → field type)
    let from_conversion = if field.from_type.is_some() {
        if field.from_is_try {
            quote! {
                let val = <#field_value_ty>::try_from(val).map_err(|e| {
                    ::kdl_config::KdlConfigError::custom(#struct_name, ::std::string::ToString::to_string(&e))
                })?;
            }
        } else {
            quote! {
                let val = <#field_value_ty>::from(val);
            }
        }
    } else {
        quote! {}
    };
    let finalize_value = if is_optional {
        quote! { Some(val) }
    } else {
        quote! { val }
    };

    let parent_claims = path_parent_claims(field);
    let claims_shadow = path_claims_shadow(field);
    let scan_block = quote! {
        let flags_allowed = if has_placement {
            #allow_flags
        } else {
            matches!(field_config.default_placement, ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Attr)
        };

        if has_placement && !#allow_attr_keyed {
            if ::kdl_config::helpers::has_attr(node, #kdl_key) {
                return Err(::kdl_config::KdlConfigError::incompatible_placement(
                    #struct_name,
                    #field_name,
                    "keyed attributes are not allowed for this field",
                ));
            }
        }

        if #is_bool && has_placement && !#allow_flags {
            if ::kdl_config::helpers::scan_flag_fast(
                node,
                #kdl_key,
                field_config.flag_style,
                custom_pos,
                custom_neg,
                #struct_name,
                #field_name,
            )?.is_some() {
                return Err(::kdl_config::KdlConfigError::incompatible_placement(
                    #struct_name,
                    #field_name,
                    "flag placement is not allowed for this field",
                ));
            }
        }

        if #is_bool && field_config.bool_mode == ::kdl_config::BoolMode::ValueOnly && flags_allowed {
            if ::kdl_config::helpers::scan_flag_fast(
                node,
                #kdl_key,
                field_config.flag_style,
                custom_pos,
                custom_neg,
                #struct_name,
                #field_name,
            )?.is_some() {
                return Err(::kdl_config::KdlConfigError::incompatible_placement(
                    #struct_name,
                    #field_name,
                    "flag placement is not allowed for value-only bools",
                ));
            }
        }

        if !has_placement {
            match field_config.default_placement {
                ::kdl_config::DefaultPlacement::Exhaustive => {
                    for (__kdl_entry_idx, #attr_value_ident) in ::kdl_config::helpers::iter_attr_entries(node, #kdl_key) {
                        __kdl_attr_count += 1;
                        if field_config.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                            return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                #struct_name,
                                #field_name,
                                "explicit values are not allowed in presence-only mode",
                            ));
                        }
                        let v = ::kdl_config::convert_value_checked::<#value_ty>(
                            #attr_value_ident,
                            #struct_name,
                            #field_name,
                            #kdl_key,
                            ::kdl_config::Placement::AttrKeyed,
                        )?;
                        #candidates_ident.push(v, #source_ident::AttrKeyed(__kdl_entry_idx));
                    }

                    if let Some(idx) = pos_index {
                        if let Some(#arg_value_ident) = node.arg(idx) {
                            if field_config.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                                return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                    #struct_name,
                                    #field_name,
                                    "explicit values are not allowed in presence-only mode",
                                ));
                            }
                            let v = ::kdl_config::convert_value_checked::<#value_ty>(
                                #arg_value_ident,
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::AttrPositional,
                            )?;
                            #candidates_ident.push(v, #source_ident::Arg(idx));
                        }
                    }

                    if #is_bool && field_config.bool_mode != ::kdl_config::BoolMode::ValueOnly {
                        if let Some(flag_match) = ::kdl_config::helpers::scan_flag_fast(
                            node,
                            #kdl_key,
                            field_config.flag_style,
                            custom_pos,
                            custom_neg,
                            #struct_name,
                            #field_name,
                        )? {
                            if field_config.bool_mode == ::kdl_config::BoolMode::PresenceOnly && !flag_match.value {
                                return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                    #struct_name,
                                    #field_name,
                                    "negative flags are not allowed in presence-only mode",
                                ));
                            }
                            let v: #value_ty = ::kdl_config::convert_value_checked(
                                &::kdl_config::KdlValue::Bool(flag_match.value),
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::AttrFlag,
                            )?;
                            #candidates_ident.push(v, #source_ident::Flag(flag_match));
                        }
                    }

                    for (child_index, #child_ident) in node.iter_children().enumerate() {
                        if #child_ident.name_str() != #kdl_key {
                            continue;
                        }
                        let __kdl_argc = ::kdl_config::helpers::arg_count(#child_ident);
                        if field_config.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                            if __kdl_argc == 0
                                && #child_ident.iter_children().next().is_none()
                                && !#child_ident.entries().iter().any(|e| e.name().is_some())
                            {
                                let v: #value_ty = ::kdl_config::convert_value_checked(
                                    &::kdl_config::KdlValue::Bool(true),
                                    #struct_name,
                                    #field_name,
                                    #kdl_key,
                                    ::kdl_config::Placement::Value,
                                )?;
                                #candidates_ident.push(v, #source_ident::Child(child_index));
                            } else {
                                return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                    #struct_name,
                                    #field_name,
                                    "explicit values are not allowed in presence-only mode",
                                ));
                            }
                        } else if __kdl_argc == 0 {
                            if #is_bool
                                && field_config.bool_mode != ::kdl_config::BoolMode::ValueOnly
                                && #child_ident.iter_children().next().is_none()
                                && !#child_ident.entries().iter().any(|e| e.name().is_some())
                            {
                                let v: #value_ty = ::kdl_config::convert_value_checked(
                                    &::kdl_config::KdlValue::Bool(true),
                                    #struct_name,
                                    #field_name,
                                    #kdl_key,
                                    ::kdl_config::Placement::Value,
                                )?;
                                #candidates_ident.push(v, #source_ident::Child(child_index));
                            } else {
                                return Err(::kdl_config::KdlConfigError::missing_required(
                                    #struct_name,
                                    #field_name,
                                    #kdl_key,
                                    ::kdl_config::Placement::Value,
                                ));
                            }
                        } else if __kdl_argc == 1 {
                            let #child_arg_ident = #child_ident.arg(0).unwrap();
                            let v = ::kdl_config::convert_value_checked::<#value_ty>(
                                #child_arg_ident,
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::Value,
                            )?;
                            #candidates_ident.push(v, #source_ident::Child(child_index));
                        } else {
                            return Err(::kdl_config::KdlConfigError::too_many(
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::Value,
                                __kdl_argc,
                            ));
                        }
                    }
                }
                ::kdl_config::DefaultPlacement::Attr => {
                    for (__kdl_entry_idx, #attr_value_ident) in ::kdl_config::helpers::iter_attr_entries(node, #kdl_key) {
                        __kdl_attr_count += 1;
                        if field_config.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                            return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                #struct_name,
                                #field_name,
                                "explicit values are not allowed in presence-only mode",
                            ));
                        }
                        let v = ::kdl_config::convert_value_checked::<#value_ty>(
                            #attr_value_ident,
                            #struct_name,
                            #field_name,
                            #kdl_key,
                            ::kdl_config::Placement::AttrKeyed,
                        )?;
                        #candidates_ident.push(v, #source_ident::AttrKeyed(__kdl_entry_idx));
                    }

                    if #is_bool && field_config.bool_mode != ::kdl_config::BoolMode::ValueOnly {
                        if let Some(flag_match) = ::kdl_config::helpers::scan_flag_fast(
                            node,
                            #kdl_key,
                            field_config.flag_style,
                            custom_pos,
                            custom_neg,
                            #struct_name,
                            #field_name,
                        )? {
                            if field_config.bool_mode == ::kdl_config::BoolMode::PresenceOnly && !flag_match.value {
                                return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                    #struct_name,
                                    #field_name,
                                    "negative flags are not allowed in presence-only mode",
                                ));
                            }
                            let v: #value_ty = ::kdl_config::convert_value_checked(
                                &::kdl_config::KdlValue::Bool(flag_match.value),
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::AttrFlag,
                            )?;
                            #candidates_ident.push(v, #source_ident::Flag(flag_match));
                        }
                    }
                }
                ::kdl_config::DefaultPlacement::Value => {
                    for (child_index, #child_ident) in node.iter_children().enumerate() {
                        if #child_ident.name_str() != #kdl_key {
                            continue;
                        }
                        let __kdl_argc = ::kdl_config::helpers::arg_count(#child_ident);
                        if field_config.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                            if __kdl_argc == 0
                                && #child_ident.iter_children().next().is_none()
                                && !#child_ident.entries().iter().any(|e| e.name().is_some())
                            {
                                let v: #value_ty = ::kdl_config::convert_value_checked(
                                    &::kdl_config::KdlValue::Bool(true),
                                    #struct_name,
                                    #field_name,
                                    #kdl_key,
                                    ::kdl_config::Placement::Value,
                                )?;
                                #candidates_ident.push(v, #source_ident::Child(child_index));
                            } else {
                                return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                    #struct_name,
                                    #field_name,
                                    "explicit values are not allowed in presence-only mode",
                                ));
                            }
                        } else if __kdl_argc == 0 {
                            if #is_bool
                                && field_config.bool_mode != ::kdl_config::BoolMode::ValueOnly
                                && #child_ident.iter_children().next().is_none()
                                && !#child_ident.entries().iter().any(|e| e.name().is_some())
                            {
                                let v: #value_ty = ::kdl_config::convert_value_checked(
                                    &::kdl_config::KdlValue::Bool(true),
                                    #struct_name,
                                    #field_name,
                                    #kdl_key,
                                    ::kdl_config::Placement::Value,
                                )?;
                                #candidates_ident.push(v, #source_ident::Child(child_index));
                            } else {
                                return Err(::kdl_config::KdlConfigError::missing_required(
                                    #struct_name,
                                    #field_name,
                                    #kdl_key,
                                    ::kdl_config::Placement::Value,
                                ));
                            }
                        } else if __kdl_argc == 1 {
                            let v = ::kdl_config::convert_value_checked::<#value_ty>(
                                #child_ident.arg(0).unwrap(),
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::Value,
                            )?;
                            #candidates_ident.push(v, #source_ident::Child(child_index));
                        } else {
                            return Err(::kdl_config::KdlConfigError::too_many(
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::Value,
                                __kdl_argc,
                            ));
                        }
                    }
                }
                ::kdl_config::DefaultPlacement::Child => {}
            }
        } else {
            if #allow_attr_keyed {
                for (__kdl_entry_idx, #attr_value_ident) in ::kdl_config::helpers::iter_attr_entries(node, #kdl_key) {
                    __kdl_attr_count += 1;
                    if field_config.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name,
                            #field_name,
                            "explicit values are not allowed in presence-only mode",
                        ));
                    }
                    let v = ::kdl_config::convert_value_checked::<#value_ty>(
                        #attr_value_ident,
                        #struct_name,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::AttrKeyed,
                    )?;
                    #candidates_ident.push(v, #source_ident::AttrKeyed(__kdl_entry_idx));
                }
            }
            if let Some(idx) = pos_index {
                if let Some(#arg_value_ident) = node.arg(idx) {
                    if field_config.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name,
                            #field_name,
                            "explicit values are not allowed in presence-only mode",
                        ));
                    }
                    let v = ::kdl_config::convert_value_checked::<#value_ty>(
                        #arg_value_ident,
                        #struct_name,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::AttrPositional,
                    )?;
                    #candidates_ident.push(v, #source_ident::Arg(idx));
                }
            }
            if #is_bool && #allow_flags && field_config.bool_mode != ::kdl_config::BoolMode::ValueOnly {
                if let Some(flag_match) = ::kdl_config::helpers::scan_flag_fast(
                    node,
                    #kdl_key,
                    field_config.flag_style,
                    custom_pos,
                    custom_neg,
                    #struct_name,
                    #field_name,
                )? {
                    if field_config.bool_mode == ::kdl_config::BoolMode::PresenceOnly && !flag_match.value {
                        return Err(::kdl_config::KdlConfigError::incompatible_placement(
                            #struct_name,
                            #field_name,
                            "negative flags are not allowed in presence-only mode",
                        ));
                    }
                    let v: #value_ty = ::kdl_config::convert_value_checked(
                        &::kdl_config::KdlValue::Bool(flag_match.value),
                        #struct_name,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::AttrFlag,
                    )?;
                    #candidates_ident.push(v, #source_ident::Flag(flag_match));
                }
            }

            if #allow_value {
                for (child_index, #child_ident) in node.iter_children().enumerate() {
                    if #child_ident.name_str() != #kdl_key {
                        continue;
                    }
                    let __kdl_argc = ::kdl_config::helpers::arg_count(#child_ident);
                    if field_config.bool_mode == ::kdl_config::BoolMode::PresenceOnly {
                        if __kdl_argc == 0
                            && #child_ident.iter_children().next().is_none()
                            && !#child_ident.entries().iter().any(|e| e.name().is_some())
                        {
                            let v: #value_ty = ::kdl_config::convert_value_checked(
                                &::kdl_config::KdlValue::Bool(true),
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::Value,
                            )?;
                            #candidates_ident.push(v, #source_ident::Child(child_index));
                        } else {
                            return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                #struct_name,
                                #field_name,
                                "explicit values are not allowed in presence-only mode",
                            ));
                        }
                    } else if __kdl_argc == 0 {
                        if #is_bool
                            && field_config.bool_mode != ::kdl_config::BoolMode::ValueOnly
                            && #child_ident.iter_children().next().is_none()
                            && !#child_ident.entries().iter().any(|e| e.name().is_some())
                        {
                            let v: #value_ty = ::kdl_config::convert_value_checked(
                                &::kdl_config::KdlValue::Bool(true),
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::Value,
                            )?;
                            #candidates_ident.push(v, #source_ident::Child(child_index));
                        } else {
                            return Err(::kdl_config::KdlConfigError::missing_required(
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::Value,
                            ));
                        }
                    } else if __kdl_argc == 1 {
                        let #child_arg_ident = #child_ident.arg(0).unwrap();
                        let v = ::kdl_config::convert_value_checked::<#value_ty>(
                            #child_arg_ident,
                            #struct_name,
                            #field_name,
                            #kdl_key,
                            ::kdl_config::Placement::Value,
                        )?;
                        #candidates_ident.push(v, #source_ident::Child(child_index));
                    } else {
                        return Err(::kdl_config::KdlConfigError::too_many(
                            #struct_name,
                            #field_name,
                            #kdl_key,
                            ::kdl_config::Placement::Value,
                            __kdl_argc,
                        ));
                    }
                }
            }
        }
    };

    let scan_block = wrap_path_scan(field, struct_name, &field_name, kdl_key, scan_block);

    let field_offset_ident = format_ident!("__kdl_field_offset_{}", field_ident);
    quote! {
        #mark_usage
        let mut #field_offset_ident: ::core::option::Option<usize> = ::core::option::Option::None;
        let #field_ident: #ty = {
            #parent_claims
            #claims_shadow
            let field_config = ::kdl_config::resolve_field(&struct_config, #field_overrides);
            let custom_pos: ::core::option::Option<&str> = #custom_pos_expr;
            let custom_neg: ::core::option::Option<&str> = #custom_neg_expr;
            let pos_index = #pos_index_expr;
            let has_placement = #allow_attr_keyed || #allow_value || pos_index.is_some() || #allow_attr_positional_list || #allow_flags;

            enum #source_ident {
                AttrKeyed(usize),
                Arg(usize),
                Flag(::kdl_config::helpers::FlagMatch),
                Child(usize),
            }

            let mut __kdl_attr_count = 0usize;
            let mut #candidates_ident: ::kdl_config::helpers::ScalarAccumulator<#value_ty, #source_ident> =
                ::kdl_config::helpers::ScalarAccumulator::new(field_config.conflict);

            #scan_block

            let selected = #candidates_ident.finish(#struct_name, #field_name, #kdl_key)?;

            if let Some((val, source)) = selected {
                // Capture the span offset of the source entry for per-field validation errors.
                #field_offset_ident = match &source {
                    #source_ident::AttrKeyed(idx) => {
                        node.entries().get(*idx).map(|e| e.span().offset())
                    }
                    #source_ident::Arg(idx) => {
                        node.entries().get(*idx).map(|e| e.span().offset())
                    }
                    #source_ident::Flag(flag_match) => {
                        node.entries().get(flag_match.first_arg_index).map(|e| e.span().offset())
                    }
                    #source_ident::Child(idx) => {
                        node.iter_children().nth(*idx).map(|c| c.span().offset())
                    }
                };
                match source {
                    #source_ident::AttrKeyed(idx) => {
                        if __kdl_attr_count > 1 {
                            claims.claim_attr_on(node, #kdl_key);
                        } else {
                            claims.claim_entry(idx);
                        }
                    }
                    #source_ident::Arg(idx) => {
                        claims.claim_arg(idx);
                    }
                    #source_ident::Flag(flag_match) => {
                        flag_match.claim_all(&mut claims);
                    }
                    #source_ident::Child(idx) => {
                        claims.claim_child(idx);
                    }
                }
                #from_conversion
                let val = val;
                #finalize_value
            } else {
                #default_expr
            }
        };
    }
}
fn generate_value_vec_parser(
    field: &FieldInfo,
    struct_name: &str,
    field_overrides: &TokenStream,
    mark_usage: TokenStream,
) -> TokenStream {
    let field_ident = &field.ident;
    let field_name = field.ident.to_string();
    let kdl_key = &field.kdl_key;
    let ty = &field.ty;
    let is_option_vec = field.is_option_vec;
    let inner_vec_ty = if is_option_vec {
        field.inner_type().and_then(extract_inner_type).unwrap()
    } else {
        field.inner_type().unwrap()
    };
    let field_elem_ty = extract_inner_type(inner_vec_ty).unwrap_or(inner_vec_ty);
    // When from/try_from is set, parse elements as the intermediate type
    let elem_ty: &syn::Type = match &field.from_type {
        Some(ft) => ft,
        None => field_elem_ty,
    };
    let attr_value_ident = format_ident!("__kdl_attr_value_{}", field_ident);
    let arg_value_ident = format_ident!("__kdl_arg_value_{}", field_ident);
    let child_ident = format_ident!("__kdl_child_{}", field_ident);
    let child_arg_ident = format_ident!("__kdl_child_arg_{}", field_ident);
    let values_ident = format_ident!("__kdl_values_{}", field_ident);

    let allow_attr_keyed =
        field.placement.keyed || (field.placement.attr && field.placement.flag.is_none());
    let allow_attr_positional = field.placement.positional;
    let allow_attr_positional_list = field.placement.positional_list;
    let allow_value = field.placement.value;
    let pos_index_expr = match allow_attr_positional {
        Some(idx) => quote! { Some(#idx) },
        None => quote! { None },
    };

    let default_expr = generate_missing_expr(
        field,
        inner_vec_ty,
        struct_name,
        &field_name,
        kdl_key,
        true,
        quote! { ::kdl_config::Placement::Value },
    );
    let finalize_value = if is_option_vec {
        quote! { Some(val) }
    } else {
        quote! { val }
    };
    // Generate from/try_from conversion step for vec elements
    let vec_from_conversion = if field.from_type.is_some() {
        if field.from_is_try {
            quote! {
                let val: Vec<#field_elem_ty> = val.into_iter().map(|v| {
                    <#field_elem_ty>::try_from(v).map_err(|e| {
                        ::kdl_config::KdlConfigError::custom(#struct_name, ::std::string::ToString::to_string(&e))
                    })
                }).collect::<::core::result::Result<Vec<_>, _>>()?;
            }
        } else {
            quote! {
                let val: Vec<#field_elem_ty> = val.into_iter().map(<#field_elem_ty>::from).collect();
            }
        }
    } else {
        quote! {}
    };

    let parent_claims = path_parent_claims(field);
    let claims_shadow = path_claims_shadow(field);
    let scan_block = quote! {
        if !has_placement {
            match field_config.default_placement {
                ::kdl_config::DefaultPlacement::Exhaustive => {
                    for (__kdl_entry_idx, #attr_value_ident) in ::kdl_config::helpers::iter_attr_entries(node, #kdl_key) {
                        let v = ::kdl_config::convert_value_checked::<Vec<#elem_ty>>(#attr_value_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::AttrKeyed)?;
                        ::kdl_config::helpers::resolve_vec(field_config.conflict, &mut #field_ident, v, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::AttrKeyed)?;
                        claims.claim_entry(__kdl_entry_idx);
                    }
                    if let Some(idx) = pos_index {
                        if let Some(#arg_value_ident) = node.arg(idx) {
                            let v = ::kdl_config::convert_value_checked::<Vec<#elem_ty>>(#arg_value_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::AttrPositional)?;
                            ::kdl_config::helpers::resolve_vec(field_config.conflict, &mut #field_ident, v, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::AttrPositional)?;
                            claims.claim_arg(idx);
                        }
                    }
                    for (child_index, #child_ident) in node.iter_children().enumerate() {
                        if #child_ident.name_str() != #kdl_key {
                            continue;
                        }
                        let __kdl_argc = ::kdl_config::helpers::arg_count(#child_ident);
                        if __kdl_argc == 0 {
                            return Err(::kdl_config::KdlConfigError::missing_required(
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::Value,
                            ));
                        }
                        let mut #values_ident = Vec::with_capacity(__kdl_argc);
                        for #child_arg_ident in ::kdl_config::helpers::iter_args(#child_ident) {
                            #values_ident.push(::kdl_config::convert_value_checked::<#elem_ty>(#child_arg_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::Value)?);
                        }
                        ::kdl_config::helpers::resolve_vec(field_config.conflict, &mut #field_ident, #values_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::Value)?;
                        claims.claim_child(child_index);
                    }
                }
                ::kdl_config::DefaultPlacement::Attr => {
                    for (__kdl_entry_idx, #attr_value_ident) in ::kdl_config::helpers::iter_attr_entries(node, #kdl_key) {
                        let v = ::kdl_config::convert_value_checked::<Vec<#elem_ty>>(#attr_value_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::AttrKeyed)?;
                        ::kdl_config::helpers::resolve_vec(field_config.conflict, &mut #field_ident, v, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::AttrKeyed)?;
                        claims.claim_entry(__kdl_entry_idx);
                    }
                }
                ::kdl_config::DefaultPlacement::Value => {
                    for (child_index, #child_ident) in node.iter_children().enumerate() {
                        if #child_ident.name_str() != #kdl_key {
                            continue;
                        }
                        let __kdl_argc = ::kdl_config::helpers::arg_count(#child_ident);
                        if __kdl_argc == 0 {
                            return Err(::kdl_config::KdlConfigError::missing_required(
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                ::kdl_config::Placement::Value,
                            ));
                        }
                        let mut #values_ident = Vec::with_capacity(__kdl_argc);
                        for #child_arg_ident in ::kdl_config::helpers::iter_args(#child_ident) {
                            #values_ident.push(::kdl_config::convert_value_checked::<#elem_ty>(#child_arg_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::Value)?);
                        }
                        ::kdl_config::helpers::resolve_vec(field_config.conflict, &mut #field_ident, #values_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::Value)?;
                        claims.claim_child(child_index);
                    }
                }
                ::kdl_config::DefaultPlacement::Child => {
                    return Err(::kdl_config::KdlConfigError::incompatible_placement(
                        #struct_name,
                        #field_name,
                        "child placement is incompatible with scalar Vec values",
                    ));
                }
            }
        } else {
            if !#allow_attr_keyed {
                if ::kdl_config::helpers::has_attr(node, #kdl_key) {
                    return Err(::kdl_config::KdlConfigError::incompatible_placement(
                        #struct_name,
                        #field_name,
                        "keyed attribute placement is not allowed for this field",
                    ));
                }
            }

            if !#allow_value {
                if node.children_named(#kdl_key).next().is_some() {
                    return Err(::kdl_config::KdlConfigError::incompatible_placement(
                        #struct_name,
                        #field_name,
                        "value placement is not allowed for this field",
                    ));
                }
            }

            if #allow_attr_keyed {
                for (__kdl_entry_idx, #attr_value_ident) in ::kdl_config::helpers::iter_attr_entries(node, #kdl_key) {
                    let v = ::kdl_config::convert_value_checked::<Vec<#elem_ty>>(#attr_value_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::AttrKeyed)?;
                    ::kdl_config::helpers::resolve_vec(field_config.conflict, &mut #field_ident, v, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::AttrKeyed)?;
                    claims.claim_entry(__kdl_entry_idx);
                }
            }
            if let Some(idx) = pos_index {
                if let Some(#arg_value_ident) = node.arg(idx) {
                    let v = ::kdl_config::convert_value_checked::<Vec<#elem_ty>>(#arg_value_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::AttrPositional)?;
                    ::kdl_config::helpers::resolve_vec(field_config.conflict, &mut #field_ident, v, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::AttrPositional)?;
                    claims.claim_arg(idx);
                }
            }
            if #allow_attr_positional_list {
                let __kdl_argc = ::kdl_config::helpers::arg_count(node);
                if __kdl_argc > 0 {
                    let mut #values_ident = Vec::with_capacity(__kdl_argc);
                    for #arg_value_ident in ::kdl_config::helpers::iter_args(node) {
                        #values_ident.push(::kdl_config::convert_value_checked::<#elem_ty>(#arg_value_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::AttrPositional)?);
                    }
                    ::kdl_config::helpers::resolve_vec(field_config.conflict, &mut #field_ident, #values_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::AttrPositional)?;
                    for idx in 0..__kdl_argc {
                        claims.claim_arg(idx);
                    }
                }
            }
            if #allow_value {
                for (child_index, #child_ident) in node.iter_children().enumerate() {
                    if #child_ident.name_str() != #kdl_key {
                        continue;
                    }
                    let __kdl_argc = ::kdl_config::helpers::arg_count(#child_ident);
                    if __kdl_argc == 0 {
                        return Err(::kdl_config::KdlConfigError::missing_required(
                            #struct_name,
                            #field_name,
                            #kdl_key,
                            ::kdl_config::Placement::Value,
                        ));
                    }
                    let mut #values_ident = Vec::with_capacity(__kdl_argc);
                    for #child_arg_ident in ::kdl_config::helpers::iter_args(#child_ident) {
                        #values_ident.push(::kdl_config::convert_value_checked::<#elem_ty>(#child_arg_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::Value)?);
                    }
                    ::kdl_config::helpers::resolve_vec(field_config.conflict, &mut #field_ident, #values_ident, #struct_name, #field_name, #kdl_key, ::kdl_config::Placement::Value)?;
                    claims.claim_child(child_index);
                }
            }
        }
    };

    let scan_block = wrap_path_scan(field, struct_name, &field_name, kdl_key, scan_block);

    quote! {
        #mark_usage
        let #field_ident: #ty = {
            #parent_claims
            #claims_shadow
            let field_config = ::kdl_config::resolve_field(&struct_config, #field_overrides);
            let mut #field_ident: ::core::option::Option<Vec<#elem_ty>> = None;

            let pos_index = #pos_index_expr;
            let has_placement = #allow_attr_keyed || #allow_value || pos_index.is_some() || #allow_attr_positional_list;

            #scan_block

            let #field_ident: #ty = if let Some(val) = #field_ident {
                #vec_from_conversion
                #finalize_value
            } else {
                #default_expr
            };
            #field_ident
        };
    }
}

fn generate_node_parser(
    field: &FieldInfo,
    struct_name: &str,
    field_overrides: &TokenStream,
    mark_usage: TokenStream,
) -> TokenStream {
    let field_ident = &field.ident;
    let field_name = field.ident.to_string();
    let kdl_key = &field.kdl_key;
    let ty = &field.ty;
    let is_optional = field.is_optional;
    let value_ty = if field.is_optional {
        field.inner_type().unwrap()
    } else {
        ty
    };
    let tagged_child = field.tag_attr.is_some() || !field.hoist_attrs.is_empty();
    let child_ident = format_ident!("__kdl_child_{}", field_ident);
    let inject_node_ident = format_ident!("__kdl_inject_node_{}", field_ident);
    let inject_value_ident = format_ident!("__kdl_inject_value_{}", field_ident);
    let effective_node_ident = format_ident!("__kdl_effective_node_{}", field_ident);
    let parent_injected_ident = format_ident!("__kdl_parent_injected_{}", field_ident);
    let (inject_prep, decode_target) = if !tagged_child {
        if let Some(spec) = field.select.as_ref() {
            if let Some(inject) = spec.opts.inject.as_ref() {
                let inject_name = match inject {
                    InjectOpt::Implicit => "name".to_string(),
                    InjectOpt::Field(name) => name.clone(),
                };
                let consume = spec.opts.consume.unwrap_or(false);
                let inject_extract = selector_inject_extract(
                    &spec.selector,
                    struct_name,
                    &field_name,
                    &child_ident,
                    &inject_value_ident,
                    &inject_node_ident,
                    consume,
                );
                let inject_attr = quote! {
                    let mut entry = ::kdl_config::KdlEntry::new(#inject_value_ident);
                    entry.set_name(Some(#inject_name));
                    #inject_node_ident.entries_mut().push(entry);
                };
                (
                    quote! { #inject_extract #inject_attr },
                    quote! { &#inject_node_ident },
                )
            } else {
                (quote! {}, quote! { #child_ident })
            }
        } else {
            (quote! {}, quote! { #child_ident })
        }
    } else {
        (quote! {}, quote! { &#effective_node_ident })
    };
    let tagged_child_prep = if tagged_child {
        let tag_attr = field.tag_attr.as_ref().map(|value| quote! { #value });
        let hoist_attrs: Vec<TokenStream> = field
            .hoist_attrs
            .iter()
            .map(|value| quote! { #value })
            .collect();
        let inject_tag = if let Some(tag_attr) = tag_attr {
            quote! {
                if node.attr_values(#tag_attr).is_none() && #child_ident.attr_values(#tag_attr).is_some() {
                    return Err(::kdl_config::KdlConfigError {
                        struct_name: #struct_name.to_string(),
                        field_name: Some(#field_name.to_string()),
                        kdl_key: Some(#kdl_key.to_string()),
                        placement: ::kdl_config::Placement::Child,
                        required: false,
                        kind: ::kdl_config::ErrorKind::Custom(format!(
                            "child '{}' must not set selector attribute '{}'; write it on the parent node instead",
                            #kdl_key,
                            #tag_attr,
                        )),
                        node_path: None,
                        location: None,
                    });
                }
                if let Some(values) = node.attr_values(#tag_attr) {
                    #parent_injected_ident = true;
                    claims.claim_attr_on(node, #tag_attr);
                    if #effective_node_ident.attr_values(#tag_attr).is_some() {
                        return Err(::kdl_config::KdlConfigError {
                            struct_name: #struct_name.to_string(),
                            field_name: Some(#field_name.to_string()),
                            kdl_key: Some(#kdl_key.to_string()),
                            placement: ::kdl_config::Placement::Child,
                            required: false,
                            kind: ::kdl_config::ErrorKind::Custom(format!(
                                "parent attribute '{}' conflicts with the same attribute in child '{}'",
                                #tag_attr,
                                #kdl_key,
                            )),
                            node_path: None,
                            location: None,
                        });
                    }
                    for value in values {
                        let mut entry = ::kdl_config::KdlEntry::new(value.clone());
                        entry.set_name(Some(#tag_attr));
                        #effective_node_ident.entries_mut().push(entry);
                    }
                }
            }
        } else {
            quote! {}
        };
        let inject_hoisted = hoist_attrs.iter().map(|attr| {
            quote! {
                if let Some(values) = node.attr_values(#attr) {
                    #parent_injected_ident = true;
                    claims.claim_attr_on(node, #attr);
                    if #effective_node_ident.attr_values(#attr).is_some() {
                        return Err(::kdl_config::KdlConfigError {
                            struct_name: #struct_name.to_string(),
                            field_name: Some(#field_name.to_string()),
                            kdl_key: Some(#kdl_key.to_string()),
                            placement: ::kdl_config::Placement::Child,
                            required: false,
                            kind: ::kdl_config::ErrorKind::Custom(format!(
                                "parent attribute '{}' conflicts with the same attribute in child '{}'",
                                #attr,
                                #kdl_key,
                            )),
                            node_path: None,
                            location: None,
                        });
                    }
                    for value in values {
                        let mut entry = ::kdl_config::KdlEntry::new(value.clone());
                        entry.set_name(Some(#attr));
                        #effective_node_ident.entries_mut().push(entry);
                    }
                }
            }
        });
        quote! {
            let mut #effective_node_ident = #child_ident.clone();
            let mut #parent_injected_ident = false;
            #inject_tag
            #(#inject_hoisted)*
        }
    } else {
        quote! {}
    };
    let explicit_child_loop = if field.placement.children_any {
        quote! {
            let mut __kdl_siblings = ::kdl_config::helpers::SiblingIndexTracker::new();
            for (child_index, #child_ident) in node.iter_children().enumerate() {
                let __kdl_same_name_index = __kdl_siblings.next_index(#child_ident.name_str());
                if claims.is_child_claimed(child_index) {
                    continue;
                }
                let child_ctx = ctx.with_child(#child_ident.name_str(), __kdl_same_name_index);
                #tagged_child_prep
                #inject_prep
                let parsed = <#value_ty as ::kdl_config::KdlDecode>::decode(#decode_target, &child_ctx)
                    .map_err(|err| err.with_context(
                        child_ctx.source,
                        child_ctx.path.as_ref(),
                        Some(#child_ident.span().offset()),
                    ));
                let v = match parsed {
                    Ok(v) => v,
                    Err(err) => match err.kind {
                        ::kdl_config::ErrorKind::NodeNameMismatch { .. }
                        | ::kdl_config::ErrorKind::NoMatchingChoice { .. } => continue,
                        _ => return Err(err),
                    },
                };
                claims.claim_child(child_index);
                ::kdl_config::helpers::resolve_scalar(
                    field_config.conflict,
                    &mut #field_ident,
                    v,
                    #struct_name,
                    #field_name,
                    #kdl_key,
                    ::kdl_config::Placement::Child,
                )?;
            }
        }
    } else {
        if tagged_child {
            quote! {
                let mut __kdl_seen_matching_child = false;
                let mut __kdl_same_name_index = 0usize;
            for (child_index, #child_ident) in node.iter_children().enumerate() {
                if #child_ident.name_str() != #kdl_key {
                    continue;
                }
                __kdl_seen_matching_child = true;
                let child_ctx = ctx.with_child_static(#kdl_key, __kdl_same_name_index);
                __kdl_same_name_index += 1;
                #tagged_child_prep
                #inject_prep
                let v = <#value_ty as ::kdl_config::KdlDecode>::decode(#decode_target, &child_ctx)?;
                claims.claim_child(child_index);
                ::kdl_config::helpers::resolve_scalar(
                    field_config.conflict,
                    &mut #field_ident,
                    v,
                    #struct_name,
                    #field_name,
                    #kdl_key,
                    ::kdl_config::Placement::Child,
                )?;
            }
                if !__kdl_seen_matching_child {
                    let #child_ident = ::kdl_config::KdlNode::new(#kdl_key);
                    let child_ctx = ctx.with_child(#kdl_key, 0);
                    #tagged_child_prep
                    if #parent_injected_ident {
                        let v = <#value_ty as ::kdl_config::KdlDecode>::decode(#decode_target, &child_ctx)?;
                        ::kdl_config::helpers::resolve_scalar(
                            field_config.conflict,
                            &mut #field_ident,
                            v,
                            #struct_name,
                            #field_name,
                            #kdl_key,
                            ::kdl_config::Placement::Child,
                        )?;
                    }
                }
            }
        } else {
            quote! {
                let mut __kdl_same_name_index = 0usize;
                for (child_index, #child_ident) in node.iter_children().enumerate() {
                    if #child_ident.name_str() != #kdl_key {
                        continue;
                    }
                    let child_ctx = ctx.with_child_static(#kdl_key, __kdl_same_name_index);
                    __kdl_same_name_index += 1;
                    #inject_prep
                    let v = <#value_ty as ::kdl_config::KdlDecode>::decode(#decode_target, &child_ctx)?;
                    claims.claim_child(child_index);
                    ::kdl_config::helpers::resolve_scalar(
                        field_config.conflict,
                        &mut #field_ident,
                        v,
                        #struct_name,
                        #field_name,
                        #kdl_key,
                        ::kdl_config::Placement::Child,
                    )?;
                }
            }
        }
    };

    let default_expr = generate_missing_expr(
        field,
        value_ty,
        struct_name,
        &field_name,
        kdl_key,
        false,
        quote! { ::kdl_config::Placement::Child },
    );
    let finalize_value = if is_optional {
        quote! { Some(val) }
    } else {
        quote! { val }
    };

    let allow_child = field.placement.child
        || field.placement.children
        || field.placement.children_any
        || field.placement.value;

    let parent_claims = path_parent_claims(field);
    let claims_shadow = path_claims_shadow(field);
    let scan_block = quote! {
        if !has_placement {
            match field_config.default_placement {
                ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Child => {
                    let mut __kdl_siblings = ::kdl_config::helpers::SiblingIndexTracker::new();
                    for (child_index, #child_ident) in node.iter_children().enumerate() {
                        let __kdl_same_name_index = __kdl_siblings.next_index(#child_ident.name_str());
                        let child_ctx = ctx.with_child(#child_ident.name_str(), __kdl_same_name_index);
                        let parsed = <#value_ty as ::kdl_config::KdlDecode>::decode(#child_ident, &child_ctx)
                            .map_err(|err| err.with_context(child_ctx.source, child_ctx.path.as_ref(), Some(#child_ident.span().offset())));
                        let v = match parsed {
                            Ok(v) => v,
                            Err(err) => match err.kind {
                                ::kdl_config::ErrorKind::NodeNameMismatch { .. }
                                | ::kdl_config::ErrorKind::NoMatchingChoice { .. } => {
                                    continue;
                                }
                                _ => return Err(err),
                            },
                        };
                        claims.claim_child(child_index);
                        ::kdl_config::helpers::resolve_scalar(
                            field_config.conflict,
                            &mut #field_ident,
                            v,
                            #struct_name,
                            #field_name,
                            #kdl_key,
                            ::kdl_config::Placement::Child,
                        )?;
                    }
                }
                ::kdl_config::DefaultPlacement::Attr | ::kdl_config::DefaultPlacement::Value => {
                    return Err(::kdl_config::KdlConfigError::incompatible_placement(
                        #struct_name,
                        #field_name,
                        "attr/value placement is incompatible with nested node types",
                    ));
                }
            }
        } else {
            #explicit_child_loop
        }
    };

    let scan_block = wrap_path_scan(field, struct_name, &field_name, kdl_key, scan_block);

    quote! {
        #mark_usage
        let #field_ident: #ty = {
            #parent_claims
            #claims_shadow
            let field_config = ::kdl_config::resolve_field(&struct_config, #field_overrides);
            let mut #field_ident: ::core::option::Option<#value_ty> = None;

            let has_placement = #allow_child;

            #scan_block

            let #field_ident: #ty = if let Some(val) = #field_ident {
                #finalize_value
            } else {
                #default_expr
            };
            #field_ident
        };
    }
}

fn generate_flatten_parser(
    field: &FieldInfo,
    struct_name: &str,
    field_overrides: &TokenStream,
    mark_usage: TokenStream,
) -> TokenStream {
    let field_ident = &field.ident;
    let field_name = field.ident.to_string();
    let kdl_key = &field.kdl_key;
    let ty = &field.ty;
    let is_optional = field.is_optional;
    let value_ty = if field.is_optional {
        field.inner_type().unwrap()
    } else {
        ty
    };

    let default_expr = generate_missing_expr(
        field,
        value_ty,
        struct_name,
        &field_name,
        kdl_key,
        false,
        quote! { ::kdl_config::Placement::Unknown },
    );
    let finalize_value = if is_optional {
        quote! { Some(val) }
    } else {
        quote! { val }
    };

    quote! {
        #mark_usage
        let _field_config = ::kdl_config::resolve_field(&struct_config, #field_overrides);
        let parsed = ::kdl_config::helpers::parse_flatten::<#value_ty>(node, ctx);
        if struct_config.deny_unknown {
            claims.claim_all_attrs_on(node);
            for idx in 0..::kdl_config::helpers::arg_count(node) {
                claims.claim_arg(idx);
            }
            for (idx, _child) in node.iter_children().enumerate() {
                claims.claim_child(idx);
            }
        }
        let #field_ident: #ty = match parsed {
            Ok(val) => {
                #finalize_value
            }
            Err(err) => {
                if matches!(err.kind, ::kdl_config::ErrorKind::MissingRequired) {
                    #default_expr
                } else {
                    return Err(err);
                }
            }
        };
    }
}

fn generate_node_vec_parser(
    field: &FieldInfo,
    struct_name: &str,
    field_overrides: &TokenStream,
    mark_usage: TokenStream,
) -> TokenStream {
    let field_ident = &field.ident;
    let field_name = field.ident.to_string();
    let kdl_key = &field.kdl_key;
    let ty = &field.ty;
    let is_option_vec = field.is_option_vec;
    let inner_vec_ty = if is_option_vec {
        field.inner_type().and_then(extract_inner_type).unwrap()
    } else {
        field.inner_type().unwrap()
    };
    let elem_ty = extract_inner_type(inner_vec_ty).unwrap_or(inner_vec_ty);
    let child_ident = format_ident!("__kdl_child_{}", field_ident);
    let values_ident = format_ident!("__kdl_values_{}", field_ident);
    let inject_node_ident = format_ident!("__kdl_inject_node_{}", field_ident);
    let inject_value_ident = format_ident!("__kdl_inject_value_{}", field_ident);
    let (inject_prep, decode_target) = if let Some(spec) = field.select.as_ref() {
        if let Some(inject) = spec.opts.inject.as_ref() {
            let inject_name = match inject {
                InjectOpt::Implicit => "name".to_string(),
                InjectOpt::Field(name) => name.clone(),
            };
            let consume = spec.opts.consume.unwrap_or(false);
            let inject_extract = selector_inject_extract(
                &spec.selector,
                struct_name,
                &field_name,
                &child_ident,
                &inject_value_ident,
                &inject_node_ident,
                consume,
            );
            let inject_attr = quote! {
                let mut entry = ::kdl_config::KdlEntry::new(#inject_value_ident);
                entry.set_name(Some(#inject_name));
                #inject_node_ident.entries_mut().push(entry);
            };
            (
                quote! { #inject_extract #inject_attr },
                quote! { &#inject_node_ident },
            )
        } else {
            (quote! {}, quote! { #child_ident })
        }
    } else {
        (quote! {}, quote! { #child_ident })
    };
    let allow_child =
        field.placement.child || field.placement.children || field.placement.children_any;
    let children_any = field.placement.children_any;

    let default_expr = generate_missing_expr(
        field,
        inner_vec_ty,
        struct_name,
        &field_name,
        kdl_key,
        true,
        quote! { ::kdl_config::Placement::Children },
    );
    let finalize_value = if is_option_vec {
        quote! { Some(val) }
    } else {
        quote! { val }
    };

    let explicit_node_vec_loop = if children_any {
        quote! {
            let mut #values_ident = Vec::with_capacity(node.children().map_or(0, |c| c.nodes().len()));
            let mut __kdl_siblings = ::kdl_config::helpers::SiblingIndexTracker::new();
            for (child_index, #child_ident) in node.iter_children().enumerate() {
                let __kdl_same_name_index = __kdl_siblings.next_index(#child_ident.name_str());
                if claims.is_child_claimed(child_index) {
                    continue;
                }
                let child_ctx = ctx.with_child(#child_ident.name_str(), __kdl_same_name_index);
                #inject_prep
                let parsed = <#elem_ty as ::kdl_config::KdlDecode>::decode(#decode_target, &child_ctx)
                    .map_err(|err| err.with_context(
                        child_ctx.source,
                        child_ctx.path.as_ref(),
                        Some(#child_ident.span().offset()),
                    ));
                let v = match parsed {
                    Ok(v) => v,
                    Err(err) => match err.kind {
                        ::kdl_config::ErrorKind::NodeNameMismatch { .. }
                        | ::kdl_config::ErrorKind::NoMatchingChoice { .. } => continue,
                        _ => return Err(err),
                    },
                };
                claims.claim_child(child_index);
                #values_ident.push(v);
            }
            if !#values_ident.is_empty() {
                #field_ident = Some(#values_ident);
            }
        }
    } else {
        quote! {
            let mut #values_ident = Vec::with_capacity(node.children().map_or(0, |c| c.nodes().len()));
            let mut __kdl_same_name_index = 0usize;
            for (child_index, #child_ident) in node.iter_children().enumerate() {
                if #child_ident.name_str() != #kdl_key {
                    continue;
                }
                let __kdl_idx = __kdl_same_name_index;
                __kdl_same_name_index += 1;
                if claims.is_child_claimed(child_index) {
                    continue;
                }
                let child_ctx = ctx.with_child_static(#kdl_key, __kdl_idx);
                #inject_prep
                let v = <#elem_ty as ::kdl_config::KdlDecode>::decode(#decode_target, &child_ctx)
                    .map_err(|err| err.with_context(
                        child_ctx.source,
                        child_ctx.path.as_ref(),
                        Some(#child_ident.span().offset()),
                    ))?;
                claims.claim_child(child_index);
                #values_ident.push(v);
            }
            if !#values_ident.is_empty() {
                #field_ident = Some(#values_ident);
            }
        }
    };

    let parent_claims = path_parent_claims(field);
    let claims_shadow = path_claims_shadow(field);
    let scan_block = quote! {
        if !has_placement {
            match field_config.default_placement {
                ::kdl_config::DefaultPlacement::Exhaustive | ::kdl_config::DefaultPlacement::Child => {
                    let mut #values_ident: Vec<#elem_ty> = Vec::new();
                    let mut __kdl_siblings = ::kdl_config::helpers::SiblingIndexTracker::new();
                    for (child_index, #child_ident) in node.iter_children().enumerate() {
                        let __kdl_same_name_index = __kdl_siblings.next_index(#child_ident.name_str());
                        if claims.is_child_claimed(child_index) {
                            continue;
                        }
                        let child_ctx = ctx.with_child(#child_ident.name_str(), __kdl_same_name_index);
                        #inject_prep
                        let parsed = <#elem_ty as ::kdl_config::KdlDecode>::decode(#decode_target, &child_ctx)
                            .map_err(|err| err.with_context(child_ctx.source, child_ctx.path.as_ref(), Some(#child_ident.span().offset())));
                        let v = match parsed {
                            Ok(v) => v,
                            Err(err) => match err.kind {
                                ::kdl_config::ErrorKind::NodeNameMismatch { .. }
                                | ::kdl_config::ErrorKind::NoMatchingChoice { .. } => {
                                    continue;
                                }
                                _ => return Err(err),
                            },
                        };
                        claims.claim_child(child_index);
                        #values_ident.push(v);
                    }
                    if !#values_ident.is_empty() {
                        #field_ident = Some(#values_ident);
                    }
                }
                ::kdl_config::DefaultPlacement::Attr | ::kdl_config::DefaultPlacement::Value => {
                    return Err(::kdl_config::KdlConfigError::incompatible_placement(
                        #struct_name,
                        #field_name,
                        "attr/value placement is incompatible with nested node Vec",
                    ));
                }
            }
        } else {
            #explicit_node_vec_loop
        }
    };

    let scan_block = wrap_path_scan(field, struct_name, &field_name, kdl_key, scan_block);

    quote! {
        #mark_usage
        let #field_ident: #ty = {
            #parent_claims
            #claims_shadow
            let field_config = ::kdl_config::resolve_field(&struct_config, #field_overrides);
            let mut #field_ident: ::core::option::Option<Vec<#elem_ty>> = None;

            let has_placement = #allow_child;

            #scan_block

            let #field_ident: #ty = if let Some(val) = #field_ident {
                #finalize_value
            } else {
                #default_expr
            };
            #field_ident
        };
    }
}

fn selector_func_path(path: &str) -> TokenStream {
    path.parse().unwrap_or_else(|_| {
        let ident = syn::Ident::new(path, proc_macro2::Span::call_site());
        quote! { #ident }
    })
}

#[allow(clippy::too_many_arguments)]
fn registry_key_extract(
    selector: &SelectorAst,
    struct_name: &str,
    field_name: &str,
    kdl_key: &str,
    key_ty: &syn::Type,
    child_ident: &Ident,
    key_val_ident: &Ident,
    key_ident: &Ident,
    node_copy_ident: &Ident,
    consume: bool,
) -> TokenStream {
    match selector {
        SelectorAst::Arg(index) => {
            let idx = *index as usize;
            let consume_expr = if consume {
                quote! { #child_ident.without_arg(#idx) }
            } else {
                quote! { #child_ident.clone() }
            };
            quote! {
                let #key_val_ident = #child_ident.arg(#idx).ok_or_else(|| {
                    ::kdl_config::KdlConfigError::invalid_registry_key(
                        #struct_name,
                        #field_name,
                        #kdl_key,
                        "missing registry key",
                    )
                })?;
                let #key_ident = ::kdl_config::convert_value_checked::<#key_ty>(
                    #key_val_ident,
                    #struct_name,
                    #field_name,
                    #kdl_key,
                    ::kdl_config::Placement::Registry,
                )?;
                let mut #node_copy_ident = #consume_expr;
            }
        }
        SelectorAst::Attr(name) => {
            let consume_expr = if consume {
                quote! { #child_ident.without_attr(#name) }
            } else {
                quote! { #child_ident.clone() }
            };
            quote! {
                let #key_val_ident = #child_ident.attr_values(#name).ok_or_else(|| {
                    ::kdl_config::KdlConfigError::invalid_registry_key(
                        #struct_name,
                        #field_name,
                        #kdl_key,
                        "missing registry key",
                    )
                })?;
                if #key_val_ident.len() != 1 {
                    return Err(::kdl_config::KdlConfigError::invalid_registry_key(
                        #struct_name,
                        #field_name,
                        #kdl_key,
                        "registry key attribute must have a single value",
                    ));
                }
                let #key_ident = ::kdl_config::convert_value_checked::<#key_ty>(
                    &#key_val_ident[0],
                    #struct_name,
                    #field_name,
                    #kdl_key,
                    ::kdl_config::Placement::Registry,
                )?;
                let mut #node_copy_ident = #consume_expr;
            }
        }
        SelectorAst::Func(path) => {
            let key_fn = selector_func_path(path);
            quote! {
                let #key_ident = #key_fn(#child_ident)?;
                let mut #node_copy_ident = #child_ident.clone();
            }
        }
        SelectorAst::Any(selectors) => {
            let mut attempts = Vec::new();
            for selector in selectors {
                let attempt = match selector {
                    SelectorAst::Arg(index) => {
                        let idx = *index as usize;
                        let consume_expr = if consume {
                            quote! { #child_ident.without_arg(#idx) }
                        } else {
                            quote! { #child_ident.clone() }
                        };
                        quote! {
                            if #key_ident.is_none() {
                                if let Some(#key_val_ident) = #child_ident.arg(#idx) {
                                    let value = ::kdl_config::convert_value_checked::<#key_ty>(
                                        #key_val_ident,
                                        #struct_name,
                                        #field_name,
                                        #kdl_key,
                                        ::kdl_config::Placement::Registry,
                                    )?;
                                    #key_ident = Some(value);
                                    #node_copy_ident = Some(#consume_expr);
                                }
                            }
                        }
                    }
                    SelectorAst::Attr(name) => {
                        let consume_expr = if consume {
                            quote! { #child_ident.without_attr(#name) }
                        } else {
                            quote! { #child_ident.clone() }
                        };
                        quote! {
                            if #key_ident.is_none() {
                                if let Some(#key_val_ident) = #child_ident.attr_values(#name) {
                                    if #key_val_ident.len() != 1 {
                                        return Err(::kdl_config::KdlConfigError::invalid_registry_key(
                                            #struct_name,
                                            #field_name,
                                            #kdl_key,
                                            "registry key attribute must have a single value",
                                        ));
                                    }
                                    let value = ::kdl_config::convert_value_checked::<#key_ty>(
                                        &#key_val_ident[0],
                                        #struct_name,
                                        #field_name,
                                        #kdl_key,
                                        ::kdl_config::Placement::Registry,
                                    )?;
                                    #key_ident = Some(value);
                                    #node_copy_ident = Some(#consume_expr);
                                }
                            }
                        }
                    }
                    SelectorAst::Func(path) => {
                        let key_fn = selector_func_path(path);
                        quote! {
                            if #key_ident.is_none() {
                                let value = #key_fn(#child_ident)?;
                                #key_ident = Some(value);
                                #node_copy_ident = Some(#child_ident.clone());
                            }
                        }
                    }
                    SelectorAst::Name | SelectorAst::Any(_) => {
                        quote! {
                            return Err(::kdl_config::KdlConfigError::invalid_registry_key(
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                "unsupported selector in registry any(...)",
                            ));
                        }
                    }
                };
                attempts.push(attempt);
            }
            quote! {
                let mut #key_ident: ::core::option::Option<#key_ty> = None;
                let mut #node_copy_ident: ::core::option::Option<::kdl_config::KdlNode> = None;
                #(#attempts)*
                let #key_ident = #key_ident.ok_or_else(|| {
                    ::kdl_config::KdlConfigError::invalid_registry_key(
                        #struct_name,
                        #field_name,
                        #kdl_key,
                        "missing registry key",
                    )
                })?;
                let mut #node_copy_ident = #node_copy_ident.unwrap_or_else(|| #child_ident.clone());
            }
        }
        SelectorAst::Name => {
            quote! {
                return Err(::kdl_config::KdlConfigError::invalid_registry_key(
                    #struct_name,
                    #field_name,
                    #kdl_key,
                    "registry key cannot be derived from name()",
                ));
            }
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn children_map_key_extract(
    selector: &SelectorAst,
    struct_name: &str,
    field_name: &str,
    kdl_key: &str,
    key_ty: &syn::Type,
    child_ident: &Ident,
    key_val_ident: &Ident,
    key_ident: &Ident,
    node_copy_ident: &Ident,
    missing_arg_error: &TokenStream,
    missing_attr_error: &TokenStream,
    consume: bool,
) -> TokenStream {
    match selector {
        SelectorAst::Arg(index) => {
            let idx = *index as usize;
            let consume_expr = if consume {
                quote! { #child_ident.without_arg(#idx) }
            } else {
                quote! { #child_ident.clone() }
            };
            quote! {
                let #key_val_ident = #child_ident.arg(#idx).ok_or_else(|| {
                    #missing_arg_error
                })?;
                let #key_ident = ::kdl_config::convert_value_checked::<#key_ty>(
                    #key_val_ident,
                    #struct_name,
                    #field_name,
                    #kdl_key,
                    ::kdl_config::Placement::Children,
                )?;
                let mut #node_copy_ident = #consume_expr;
            }
        }
        SelectorAst::Attr(name) => {
            let consume_expr = if consume {
                quote! { #child_ident.without_attr(#name) }
            } else {
                quote! { #child_ident.clone() }
            };
            quote! {
                let #key_val_ident = #child_ident.attr_values(#name).ok_or_else(|| {
                    #missing_attr_error
                })?;
                if #key_val_ident.len() != 1 {
                    return Err(::kdl_config::KdlConfigError {
                        struct_name: #struct_name.to_string(),
                        field_name: Some(#field_name.to_string()),
                        kdl_key: Some(#kdl_key.to_string()),
                        placement: ::kdl_config::Placement::Children,
                        required: false,
                        kind: ::kdl_config::ErrorKind::Custom("map key attribute must have a single value".to_string()),
                        node_path: None,
                        location: None,
                    });
                }
                let #key_ident = ::kdl_config::convert_value_checked::<#key_ty>(
                    &#key_val_ident[0],
                    #struct_name,
                    #field_name,
                    #kdl_key,
                    ::kdl_config::Placement::Children,
                )?;
                let mut #node_copy_ident = #consume_expr;
            }
        }
        SelectorAst::Func(path) => {
            let key_fn = selector_func_path(path);
            quote! {
                let #key_ident = #key_fn(#child_ident)?;
                let mut #node_copy_ident = #child_ident.clone();
            }
        }
        SelectorAst::Any(selectors) => {
            let mut attempts = Vec::new();
            for selector in selectors {
                let attempt = match selector {
                    SelectorAst::Arg(index) => {
                        let idx = *index as usize;
                        let consume_expr = if consume {
                            quote! { #child_ident.without_arg(#idx) }
                        } else {
                            quote! { #child_ident.clone() }
                        };
                        quote! {
                            if #key_ident.is_none() {
                                if let Some(#key_val_ident) = #child_ident.arg(#idx) {
                                    let value = ::kdl_config::convert_value_checked::<#key_ty>(
                                        #key_val_ident,
                                        #struct_name,
                                        #field_name,
                                        #kdl_key,
                                        ::kdl_config::Placement::Children,
                                    )?;
                                    #key_ident = Some(value);
                                    #node_copy_ident = Some(#consume_expr);
                                }
                            }
                        }
                    }
                    SelectorAst::Attr(name) => {
                        let consume_expr = if consume {
                            quote! { #child_ident.without_attr(#name) }
                        } else {
                            quote! { #child_ident.clone() }
                        };
                        quote! {
                            if #key_ident.is_none() {
                                if let Some(#key_val_ident) = #child_ident.attr_values(#name) {
                                    if #key_val_ident.len() != 1 {
                                        return Err(::kdl_config::KdlConfigError {
                                            struct_name: #struct_name.to_string(),
                                            field_name: Some(#field_name.to_string()),
                                            kdl_key: Some(#kdl_key.to_string()),
                                            placement: ::kdl_config::Placement::Children,
                                            required: false,
                                            kind: ::kdl_config::ErrorKind::Custom("map key attribute must have a single value".to_string()),
                                            node_path: None,
                                            location: None,
                                        });
                                    }
                                    let value = ::kdl_config::convert_value_checked::<#key_ty>(
                                        &#key_val_ident[0],
                                        #struct_name,
                                        #field_name,
                                        #kdl_key,
                                        ::kdl_config::Placement::Children,
                                    )?;
                                    #key_ident = Some(value);
                                    #node_copy_ident = Some(#consume_expr);
                                }
                            }
                        }
                    }
                    SelectorAst::Func(path) => {
                        let key_fn = selector_func_path(path);
                        quote! {
                            if #key_ident.is_none() {
                                let value = #key_fn(#child_ident)?;
                                #key_ident = Some(value);
                                #node_copy_ident = Some(#child_ident.clone());
                            }
                        }
                    }
                    SelectorAst::Name | SelectorAst::Any(_) => {
                        quote! {
                            return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                #struct_name,
                                #field_name,
                                "unsupported selector in children_map any(...)",
                            ));
                        }
                    }
                };
                attempts.push(attempt);
            }
            quote! {
                let mut #key_ident: ::core::option::Option<#key_ty> = None;
                let mut #node_copy_ident: ::core::option::Option<::kdl_config::KdlNode> = None;
                #(#attempts)*
                let #key_ident = #key_ident.ok_or_else(|| {
                    #missing_arg_error
                })?;
                let mut #node_copy_ident = #node_copy_ident.unwrap_or_else(|| #child_ident.clone());
            }
        }
        SelectorAst::Name => {
            quote! {
                return Err(::kdl_config::KdlConfigError::incompatible_placement(
                    #struct_name,
                    #field_name,
                    "children_map key cannot be derived from name() in map_node mode",
                ));
            }
        }
    }
}

fn selector_inject_extract(
    selector: &SelectorAst,
    struct_name: &str,
    field_name: &str,
    child_ident: &Ident,
    value_ident: &Ident,
    node_copy_ident: &Ident,
    consume: bool,
) -> TokenStream {
    let missing_error = quote! {
        ::kdl_config::KdlConfigError::custom(
            #struct_name,
            format!("missing selector value for injected field '{}'", #field_name),
        )
    };

    let attr_value_error = quote! {
        ::kdl_config::KdlConfigError::custom(
            #struct_name,
            "selector attribute must have a single value",
        )
    };

    match selector {
        SelectorAst::Arg(index) => {
            let idx = *index as usize;
            let consume_expr = if consume {
                quote! { #node_copy_ident = #node_copy_ident.without_arg(#idx); }
            } else {
                quote! {}
            };
            quote! {
                let mut #node_copy_ident = #child_ident.clone();
                let #value_ident = #child_ident.arg(#idx).ok_or_else(|| {
                    #missing_error
                })?.clone();
                #consume_expr
            }
        }
        SelectorAst::Attr(name) => {
            let consume_expr = if consume {
                quote! { #node_copy_ident = #node_copy_ident.without_attr(#name); }
            } else {
                quote! {}
            };
            quote! {
                let mut #node_copy_ident = #child_ident.clone();
                let values = #child_ident.attr_values(#name).ok_or_else(|| {
                    #missing_error
                })?;
                if values.len() != 1 {
                    return Err(#attr_value_error);
                }
                let #value_ident = values[0].clone();
                #consume_expr
            }
        }
        SelectorAst::Name => {
            quote! {
                let mut #node_copy_ident = #child_ident.clone();
                let #value_ident = ::kdl_config::KdlValue::String(#child_ident.base_name().to_string());
            }
        }
        SelectorAst::Func(path) => {
            let key_fn = selector_func_path(path);
            quote! {
                let mut #node_copy_ident = #child_ident.clone();
                let value = #key_fn(#child_ident)?;
                let #value_ident: ::kdl_config::KdlValue = value.into();
            }
        }
        SelectorAst::Any(selectors) => {
            let mut attempts = Vec::new();
            for selector in selectors {
                let attempt = match selector {
                    SelectorAst::Arg(index) => {
                        let idx = *index as usize;
                        let consume_expr = if consume {
                            quote! { #child_ident.without_arg(#idx) }
                        } else {
                            quote! { #child_ident.clone() }
                        };
                        quote! {
                            if #value_ident.is_none() {
                                if let Some(val) = #child_ident.arg(#idx) {
                                    #value_ident = Some(val.clone());
                                    #node_copy_ident = Some(#consume_expr);
                                }
                            }
                        }
                    }
                    SelectorAst::Attr(name) => {
                        let consume_expr = if consume {
                            quote! { #child_ident.without_attr(#name) }
                        } else {
                            quote! { #child_ident.clone() }
                        };
                        quote! {
                            if #value_ident.is_none() {
                                if let Some(values) = #child_ident.attr_values(#name) {
                                    if values.len() != 1 {
                                        return Err(#attr_value_error);
                                    }
                                    #value_ident = Some(values[0].clone());
                                    #node_copy_ident = Some(#consume_expr);
                                }
                            }
                        }
                    }
                    SelectorAst::Name => {
                        quote! {
                            if #value_ident.is_none() {
                                #value_ident = Some(::kdl_config::KdlValue::String(#child_ident.base_name().to_string()));
                                #node_copy_ident = Some(#child_ident.clone());
                            }
                        }
                    }
                    SelectorAst::Func(path) => {
                        let key_fn = selector_func_path(path);
                        quote! {
                            if #value_ident.is_none() {
                                let value = #key_fn(#child_ident)?;
                                #value_ident = Some(value.into());
                                #node_copy_ident = Some(#child_ident.clone());
                            }
                        }
                    }
                    SelectorAst::Any(_) => {
                        quote! {
                            return Err(::kdl_config::KdlConfigError::custom(
                                #struct_name,
                                "unsupported selector in any(...) for injection",
                            ));
                        }
                    }
                };
                attempts.push(attempt);
            }
            quote! {
                let mut #value_ident: ::core::option::Option<::kdl_config::KdlValue> = None;
                let mut #node_copy_ident: ::core::option::Option<::kdl_config::KdlNode> = None;
                #(#attempts)*
                let #value_ident = #value_ident.ok_or_else(|| {
                    #missing_error
                })?;
                let #node_copy_ident = #node_copy_ident.unwrap_or_else(|| #child_ident.clone());
            }
        }
    }
}

fn generate_collection_parser(
    field: &FieldInfo,
    struct_name: &str,
    field_overrides: &TokenStream,
    mark_usage: TokenStream,
    collection: &crate::attrs::CollectionSpec,
) -> TokenStream {
    let field_ident = &field.ident;
    let field_name = field.ident.to_string();
    let kdl_key = &field.kdl_key;
    let ty = &field.ty;
    let child_ident = format_ident!("__kdl_child_{}", field_ident);
    let key_val_ident = format_ident!("__kdl_key_val_{}", field_ident);
    let key_ident = format_ident!("__kdl_key_{}", field_ident);
    let value_ident = format_ident!("__kdl_value_{}", field_ident);
    let node_copy_ident = format_ident!("__kdl_node_copy_{}", field_ident);
    let existing_idx_ident = format_ident!("__kdl_existing_idx_{}", field_ident);
    let required = field.required;
    let is_registry = matches!(collection.mode, CollectionMode::Registry { .. });

    let (collection_kind, key_ty_opt, val_ty) = if is_registry {
        if field.is_hashmap {
            let (key_ty, val_ty) = extract_hashmap_types(ty).expect("registry requires HashMap");
            (ChildrenMapKind::HashMap, Some(key_ty), val_ty)
        } else if field.is_btreemap {
            let (key_ty, val_ty) =
                crate::attrs::extract_btreemap_types(ty).expect("registry requires BTreeMap");
            (ChildrenMapKind::BTreeMap, Some(key_ty), val_ty)
        } else {
            let (key_ty, val_ty, is_option_vec) = crate::attrs::extract_registry_vec_types(ty)
                .expect("registry vec requires String, Identifier, or LenientIdentifier keys");
            let kind = if is_option_vec {
                ChildrenMapKind::OptionVec
            } else {
                ChildrenMapKind::Vec
            };
            (kind, Some(key_ty), val_ty)
        }
    } else {
        let (kind, key_ty, val_ty) = extract_children_map_types(ty)
            .expect("children_map requires HashMap, BTreeMap, or Vec<(K, V)>");
        (kind, Some(key_ty), val_ty)
    };
    let key_ty = key_ty_opt.expect("collection requires key type");

    let (container_name, map_node_name) = match &collection.mode {
        CollectionMode::Registry { container } => (Some(container.as_str()), None),
        CollectionMode::ChildrenMapNode { node } => (None, Some(node.as_str())),
        CollectionMode::ChildrenMapAll => (None, None),
    };
    let container = container_name
        .map(|s| quote! { #s })
        .unwrap_or_else(|| quote! { #kdl_key });
    let map_node = map_node_name.map(|s| quote! { #s });

    let missing_key = if is_registry {
        quote! { #container }
    } else if let Some(map_node) = map_node.as_ref() {
        quote! { #map_node }
    } else {
        quote! { #kdl_key }
    };
    let missing_placement = if is_registry {
        quote! { ::kdl_config::Placement::Registry }
    } else {
        quote! { ::kdl_config::Placement::Children }
    };

    let duplicate_error = if is_registry {
        quote! {
            return Err(::kdl_config::KdlConfigError::invalid_registry_key(
                #struct_name,
                #field_name,
                #kdl_key,
                "duplicate registry key",
            ));
        }
    } else {
        quote! {
            return Err(::kdl_config::KdlConfigError {
                struct_name: #struct_name.to_string(),
                field_name: Some(#field_name.to_string()),
                kdl_key: Some(#kdl_key.to_string()),
                placement: ::kdl_config::Placement::Children,
                required: false,
                kind: ::kdl_config::ErrorKind::Custom("duplicate map key".to_string()),
                node_path: None,
                location: None,
            });
        }
    };

    let missing_arg_error = quote! {
        ::kdl_config::KdlConfigError {
            struct_name: #struct_name.to_string(),
            field_name: Some(#field_name.to_string()),
            kdl_key: Some(#kdl_key.to_string()),
            placement: ::kdl_config::Placement::Children,
            required: false,
            kind: ::kdl_config::ErrorKind::Custom("missing map key argument".to_string()),
            node_path: None,
            location: None,
        }
    };
    let missing_attr_error = quote! {
        ::kdl_config::KdlConfigError {
            struct_name: #struct_name.to_string(),
            field_name: Some(#field_name.to_string()),
            kdl_key: Some(#kdl_key.to_string()),
            placement: ::kdl_config::Placement::Children,
            required: false,
            kind: ::kdl_config::ErrorKind::Custom("missing map key attribute".to_string()),
            node_path: None,
            location: None,
        }
    };

    let inject_name = collection.inject.as_ref().map(|inject| match inject {
        InjectOpt::Implicit => "name".to_string(),
        InjectOpt::Field(name) => name.clone(),
    });

    let consume = collection.consume;
    let selector = collection.selector.clone();
    let inject_selector = selector.clone();

    let inject_value_ident = format_ident!("__kdl_inject_value_{}", field_ident);
    let inject_extract = if inject_name.is_some() {
        selector_inject_extract(
            &inject_selector,
            struct_name,
            &field_name,
            &child_ident,
            &inject_value_ident,
            &node_copy_ident,
            consume,
        )
    } else {
        quote! {}
    };

    let key_from_inject = if inject_name.is_some() {
        if is_registry {
            quote! {
                let #key_ident = ::kdl_config::convert_value_checked::<#key_ty>(
                    &#inject_value_ident,
                    #struct_name,
                    #field_name,
                    #kdl_key,
                    ::kdl_config::Placement::Registry,
                )?;
            }
        } else {
            quote! {
                let #key_ident = ::kdl_config::convert_value_checked::<#key_ty>(
                    &#inject_value_ident,
                    #struct_name,
                    #field_name,
                    #kdl_key,
                    ::kdl_config::Placement::Children,
                )?;
            }
        }
    } else {
        quote! {}
    };

    let key_extract = if inject_name.is_some() {
        quote! { #inject_extract #key_from_inject }
    } else if is_registry {
        registry_key_extract(
            &selector,
            struct_name,
            &field_name,
            kdl_key,
            key_ty,
            &child_ident,
            &key_val_ident,
            &key_ident,
            &node_copy_ident,
            consume,
        )
    } else if map_node.is_some() {
        children_map_key_extract(
            &selector,
            struct_name,
            &field_name,
            kdl_key,
            key_ty,
            &child_ident,
            &key_val_ident,
            &key_ident,
            &node_copy_ident,
            &missing_arg_error,
            &missing_attr_error,
            consume,
        )
    } else {
        quote! {
            let #key_val_ident = ::kdl_config::KdlValue::String(#child_ident.name_str().to_string());
            let #key_ident = ::kdl_config::convert_value_checked::<#key_ty>(
                &#key_val_ident,
                #struct_name,
                #field_name,
                #kdl_key,
                ::kdl_config::Placement::Children,
            )?;
            let mut #node_copy_ident = #child_ident.clone();
        }
    };

    let inject_attr = if let Some(name) = inject_name.as_ref() {
        quote! {
            let mut entry = ::kdl_config::KdlEntry::new(#inject_value_ident);
            entry.set_name(Some(#name));
            #node_copy_ident.entries_mut().push(entry);
        }
    } else {
        quote! {}
    };

    let (field_init, map_insert, finalize_vec) = match collection_kind {
        ChildrenMapKind::HashMap | ChildrenMapKind::BTreeMap => {
            let map_new = if collection_kind == ChildrenMapKind::BTreeMap {
                quote! { ::std::collections::BTreeMap::new() }
            } else {
                quote! { ::std::collections::HashMap::new() }
            };
            let map_type_name = if collection_kind == ChildrenMapKind::BTreeMap {
                "BTreeMap"
            } else {
                "HashMap"
            };
            let field_init = quote! { let mut #field_ident: #ty = #map_new; };
            let map_insert = if is_registry {
                let append_err = format!(
                    "append conflict policy is not supported for {map_type_name} registry fields"
                );
                quote! {
                    match field_config.conflict {
                        ::kdl_config::ConflictPolicy::Error => {
                            if #field_ident.contains_key(&#key_ident) {
                                #duplicate_error
                            }
                            #field_ident.insert(#key_ident.clone(), #value_ident);
                        }
                        ::kdl_config::ConflictPolicy::First => {
                            #field_ident.entry(#key_ident.clone()).or_insert(#value_ident);
                        }
                        ::kdl_config::ConflictPolicy::Last => {
                            #field_ident.insert(#key_ident.clone(), #value_ident);
                        }
                        ::kdl_config::ConflictPolicy::Append => {
                            return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                #struct_name,
                                #field_name,
                                #append_err,
                            ));
                        }
                    }
                }
            } else {
                let append_err = format!(
                    "append conflict policy is not supported for children_map {map_type_name} fields"
                );
                quote! {
                    match field_config.conflict {
                        ::kdl_config::ConflictPolicy::Error => {
                            if #field_ident.contains_key(&#key_ident) {
                                #duplicate_error
                            }
                            #field_ident.insert(#key_ident, #value_ident);
                        }
                        ::kdl_config::ConflictPolicy::First => {
                            #field_ident.entry(#key_ident).or_insert(#value_ident);
                        }
                        ::kdl_config::ConflictPolicy::Last => {
                            #field_ident.insert(#key_ident, #value_ident);
                        }
                        ::kdl_config::ConflictPolicy::Append => {
                            return Err(::kdl_config::KdlConfigError::incompatible_placement(
                                #struct_name,
                                #field_name,
                                #append_err,
                            ));
                        }
                    }
                }
            };
            (field_init, map_insert, quote! {})
        }
        ChildrenMapKind::Vec => {
            let (field_init, map_insert) = if is_registry {
                (
                    quote! { let mut #field_ident: Vec<(#key_ty, #val_ty)> = Vec::new(); },
                    quote! {
                        match field_config.conflict {
                            ::kdl_config::ConflictPolicy::Error => {
                                if #field_ident.iter().any(|(key, _)| key == &#key_ident) {
                                    #duplicate_error
                                }
                                #field_ident.push((#key_ident.clone(), #value_ident));
                            }
                            ::kdl_config::ConflictPolicy::First => {
                                if !#field_ident.iter().any(|(key, _)| key == &#key_ident) {
                                    #field_ident.push((#key_ident.clone(), #value_ident));
                                }
                            }
                            ::kdl_config::ConflictPolicy::Last => {
                                if let Some(#existing_idx_ident) = #field_ident.iter().position(|(key, _)| key == &#key_ident) {
                                    #field_ident.remove(#existing_idx_ident);
                                }
                                #field_ident.push((#key_ident.clone(), #value_ident));
                            }
                            ::kdl_config::ConflictPolicy::Append => {
                                #field_ident.push((#key_ident.clone(), #value_ident));
                            }
                        }
                    },
                )
            } else {
                (
                    {
                        quote! { let mut #field_ident: Vec<(#key_ty, #val_ty)> = Vec::new(); }
                    },
                    quote! {
                        match field_config.conflict {
                            ::kdl_config::ConflictPolicy::Error => {
                                if #field_ident.iter().any(|(key, _)| key == &#key_ident) {
                                    #duplicate_error
                                }
                                #field_ident.push((#key_ident, #value_ident));
                            }
                            ::kdl_config::ConflictPolicy::First => {
                                if !#field_ident.iter().any(|(key, _)| key == &#key_ident) {
                                    #field_ident.push((#key_ident, #value_ident));
                                }
                            }
                            ::kdl_config::ConflictPolicy::Last => {
                                if let Some(#existing_idx_ident) = #field_ident.iter().position(|(key, _)| key == &#key_ident) {
                                    #field_ident.remove(#existing_idx_ident);
                                }
                                #field_ident.push((#key_ident, #value_ident));
                            }
                            ::kdl_config::ConflictPolicy::Append => {
                                #field_ident.push((#key_ident, #value_ident));
                            }
                        }
                    },
                )
            };
            (field_init, map_insert, quote! {})
        }
        ChildrenMapKind::OptionVec => {
            let (field_init, map_insert) = if is_registry {
                (
                    quote! { let mut #field_ident: Vec<(#key_ty, #val_ty)> = Vec::new(); },
                    quote! {
                        match field_config.conflict {
                            ::kdl_config::ConflictPolicy::Error => {
                                if #field_ident.iter().any(|(key, _)| key == &#key_ident) {
                                    #duplicate_error
                                }
                                #field_ident.push((#key_ident.clone(), #value_ident));
                            }
                            ::kdl_config::ConflictPolicy::First => {
                                if !#field_ident.iter().any(|(key, _)| key == &#key_ident) {
                                    #field_ident.push((#key_ident.clone(), #value_ident));
                                }
                            }
                            ::kdl_config::ConflictPolicy::Last => {
                                if let Some(#existing_idx_ident) = #field_ident.iter().position(|(key, _)| key == &#key_ident) {
                                    #field_ident.remove(#existing_idx_ident);
                                }
                                #field_ident.push((#key_ident.clone(), #value_ident));
                            }
                            ::kdl_config::ConflictPolicy::Append => {
                                #field_ident.push((#key_ident.clone(), #value_ident));
                            }
                        }
                    },
                )
            } else {
                (
                    {
                        quote! { let mut #field_ident: Vec<(#key_ty, #val_ty)> = Vec::new(); }
                    },
                    quote! {
                        match field_config.conflict {
                            ::kdl_config::ConflictPolicy::Error => {
                                if #field_ident.iter().any(|(key, _)| key == &#key_ident) {
                                    #duplicate_error
                                }
                                #field_ident.push((#key_ident, #value_ident));
                            }
                            ::kdl_config::ConflictPolicy::First => {
                                if !#field_ident.iter().any(|(key, _)| key == &#key_ident) {
                                    #field_ident.push((#key_ident, #value_ident));
                                }
                            }
                            ::kdl_config::ConflictPolicy::Last => {
                                if let Some(#existing_idx_ident) = #field_ident.iter().position(|(key, _)| key == &#key_ident) {
                                    #field_ident.remove(#existing_idx_ident);
                                }
                                #field_ident.push((#key_ident, #value_ident));
                            }
                            ::kdl_config::ConflictPolicy::Append => {
                                #field_ident.push((#key_ident, #value_ident));
                            }
                        }
                    },
                )
            };
            let finalize_vec = quote! {
                let #field_ident: #ty = if #field_ident.is_empty() { None } else { Some(#field_ident) };
            };
            (field_init, map_insert, finalize_vec)
        }
    };

    let filter = if is_registry {
        quote! {
            if #child_ident.name_str() != #container {
                continue;
            }
        }
    } else if let Some(map_node) = map_node.as_ref() {
        quote! {
            if #child_ident.name_str() != #map_node {
                continue;
            }
        }
    } else {
        quote! {}
    };

    let parent_claims = path_parent_claims(field);
    let claims_shadow = path_claims_shadow(field);
    let scan_block = quote! {
        let mut __kdl_siblings = ::kdl_config::helpers::SiblingIndexTracker::new();
        for (child_index, #child_ident) in node.iter_children().enumerate() {
            let __kdl_same_name_index = __kdl_siblings.next_index(#child_ident.name_str());
            #filter
            let child_ctx = ctx.with_child(#child_ident.name_str(), __kdl_same_name_index);
            #key_extract
            #inject_attr
            let #value_ident = <#val_ty as ::kdl_config::KdlDecode>::decode(&#node_copy_ident, &child_ctx)
                .map_err(|err| err.with_context(child_ctx.source, child_ctx.path.as_ref(), Some(#child_ident.span().offset())))?;
            #map_insert
            claims.claim_child(child_index);
        }
    };

    let scan_block = wrap_path_scan(field, struct_name, &field_name, kdl_key, scan_block);

    quote! {
        #mark_usage
        let #field_ident: #ty = {
            #parent_claims
            #claims_shadow
            let field_config = ::kdl_config::resolve_field(&struct_config, #field_overrides);
            #field_init

            #scan_block

            if #required && #field_ident.is_empty() {
                return Err(::kdl_config::KdlConfigError::missing_required(
                    #struct_name,
                    #field_name,
                    #missing_key,
                    #missing_placement,
                ));
            }

            #finalize_vec
            #field_ident
        };
    }
}

fn generate_missing_expr(
    field: &FieldInfo,
    ty: &syn::Type,
    struct_name: &str,
    field_name: &str,
    kdl_key: &str,
    is_vec: bool,
    missing_placement: TokenStream,
) -> TokenStream {
    if field.is_bool && !field.is_optional && field.default.is_none() && !field.required {
        return quote! { false };
    }

    if field.is_optional {
        if let Some(ref default_spec) = field.default {
            let inner = field.inner_type().unwrap();
            let default_expr = generate_default_expr(default_spec, inner);
            quote! { Some(#default_expr) }
        } else {
            quote! { None }
        }
    } else if let Some(ref default_spec) = field.default {
        generate_default_expr(default_spec, ty)
    } else if is_vec {
        let required = field.required;
        let empty_expr = if field.is_arena_slice {
            if field.is_arena_slice_mut {
                quote! { &mut [][..] }
            } else {
                quote! { &[][..] }
            }
        } else {
            quote! { ::std::vec::Vec::new() }
        };
        quote! {
            if #required {
                return Err(::kdl_config::KdlConfigError::missing_required(
                    #struct_name,
                    #field_name,
                    #kdl_key,
                    #missing_placement,
                ));
            }
            #empty_expr
        }
    } else {
        quote! {
            return Err(::kdl_config::KdlConfigError::missing_required(
                #struct_name,
                #field_name,
                #kdl_key,
                ::kdl_config::Placement::Unknown,
            ));
        }
    }
}

fn generate_default_expr(default_spec: &DefaultSpec, ty: &syn::Type) -> TokenStream {
    match default_spec {
        DefaultSpec::Derive => quote! { ::std::default::Default::default() },
        DefaultSpec::Function(path) => {
            let path_tokens: TokenStream = path.parse().unwrap_or_else(|_| {
                let ident = syn::Ident::new(path, proc_macro2::Span::call_site());
                quote! { #ident }
            });
            quote! { #path_tokens() }
        }
        DefaultSpec::Literal(lit) => generate_literal_default_expr(lit, ty),
    }
}

fn generate_literal_default_expr(lit: &DefaultLiteral, ty: &syn::Type) -> TokenStream {
    match lit {
        DefaultLiteral::Int(n) => {
            if is_numeric_type(ty) {
                quote! { #n as #ty }
            } else {
                quote! {
                    ::kdl_config::FromKdlValue::from_value(
                        &::kdl_config::KdlValue::Integer(#n)
                    ).expect(concat!("invalid default value for ", stringify!(#ty)))
                }
            }
        }
        DefaultLiteral::Float(f) => {
            if is_numeric_type(ty) {
                quote! { #f as #ty }
            } else {
                quote! {
                    ::kdl_config::FromKdlValue::from_value(
                        &::kdl_config::KdlValue::Float(#f)
                    ).expect(concat!("invalid default value for ", stringify!(#ty)))
                }
            }
        }
        DefaultLiteral::Bool(b) => {
            if is_bool_type(ty) {
                quote! { #b }
            } else {
                quote! {
                    ::kdl_config::FromKdlValue::from_value(
                        &::kdl_config::KdlValue::Bool(#b)
                    ).expect(concat!("invalid default value for ", stringify!(#ty)))
                }
            }
        }
        DefaultLiteral::String(s) => {
            if is_borrowed_str_type(ty) {
                if matches!(ty, syn::Type::Reference(_)) {
                    quote! { #s }
                } else {
                    quote! { ::std::borrow::Cow::Borrowed(#s) }
                }
            } else if matches!(
                ty,
                syn::Type::Path(tp) if tp.path.segments.last().is_some_and(|seg| seg.ident == "ArenaIdent")
            ) {
                quote! {
                    ::kdl_config::ArenaIdent::new(#s)
                        .expect(concat!("invalid default value for ", stringify!(#ty)))
                }
            } else if matches!(
                ty,
                syn::Type::Path(tp) if tp.path.segments.last().is_some_and(|seg| seg.ident == "ArenaLenientIdent")
            ) {
                quote! { ::kdl_config::ArenaLenientIdent::new(#s) }
            } else if matches!(
                ty,
                syn::Type::Path(tp) if tp.path.segments.last().is_some_and(|seg| seg.ident == "KdlStr")
            ) {
                quote! { ::kdl_config::KdlStr::from_str_slice(#s) }
            } else if is_string_type(ty) {
                quote! { ::std::string::String::from(#s) }
            } else {
                quote! {
                    ::kdl_config::FromKdlValue::from_value(
                        &::kdl_config::KdlValue::String(::std::string::String::from(#s))
                    ).expect(concat!("invalid default value for ", stringify!(#ty)))
                }
            }
        }
    }
}

// ---------------------------------------------------------------------------
// Validation codegen
// ---------------------------------------------------------------------------

/// Generate validation code for a single field (non-cross-field rules).
/// Cross-field validations are handled separately in `generate_cross_field_validations`.
fn generate_field_validation(
    field: &FieldInfo,
    struct_name: &str,
    kind: &FieldKind,
) -> TokenStream {
    let validations = &field.schema.validations;
    if validations.is_empty() {
        return quote! {};
    }

    // Separate validation rules by category
    let mut scalar_rules: Vec<&ValidationRule> = Vec::new();
    let mut count_rules: Vec<&ValidationRule> = Vec::new();
    let mut func_rules: Vec<&ValidationRule> = Vec::new();
    // Cross-field rules are skipped here; they run after all fields are decoded.

    for v in validations {
        match v {
            ValidationRule::Func(_) => func_rules.push(v),
            ValidationRule::MinItems(_) | ValidationRule::MaxItems(_) => count_rules.push(v),
            ValidationRule::LessThan(_)
            | ValidationRule::LessThanOrEqual(_)
            | ValidationRule::GreaterThan(_)
            | ValidationRule::GreaterThanOrEqual(_)
            | ValidationRule::EqualTo(_)
            | ValidationRule::NotEqualTo(_)
            | ValidationRule::ExistsIn(_)
            | ValidationRule::SubsetOf(_) => {
                // Cross-field — handled in generate_cross_field_validations
            }
            _ => scalar_rules.push(v),
        }
    }

    let field_ident = &field.ident;
    let field_name = field.ident.to_string();
    let kdl_key = &field.kdl_key;

    let validation_ty = if field.is_optional {
        field.inner_type().unwrap_or(&field.ty)
    } else {
        &field.ty
    };
    let has_numeric_rule = scalar_rules.iter().any(|rule| {
        matches!(
            rule,
            ValidationRule::Min(_)
                | ValidationRule::Max(_)
                | ValidationRule::Range(_, _)
                | ValidationRule::MultipleOf(_)
                | ValidationRule::Positive
                | ValidationRule::Negative
                | ValidationRule::NonNegative
                | ValidationRule::NonPositive
        )
    });
    let has_string_rule = scalar_rules.iter().any(|rule| {
        matches!(
            rule,
            ValidationRule::MinLen(_)
                | ValidationRule::MaxLen(_)
                | ValidationRule::Len(_, _)
                | ValidationRule::MinChars(_)
                | ValidationRule::MaxChars(_)
                | ValidationRule::Chars(_, _)
                | ValidationRule::Pattern(_)
                | ValidationRule::NonEmpty
                | ValidationRule::Ascii
                | ValidationRule::Alphanumeric
        )
    });
    if is_numeric_type(validation_ty) && has_string_rule {
        return quote! {
            compile_error!("string validation rules cannot be applied to a numeric field");
        };
    }
    if is_string_type(validation_ty) && has_numeric_rule {
        return quote! {
            compile_error!("numeric validation rules cannot be applied to a string field");
        };
    }
    if is_bool_type(validation_ty) && !scalar_rules.is_empty() {
        return quote! {
            compile_error!("scalar validation rules cannot be applied to a bool field");
        };
    }

    let mut blocks = Vec::new();

    // Scalar validations (numeric range, string length, etc.)
    if !scalar_rules.is_empty() {
        let validation_exprs: Vec<TokenStream> =
            scalar_rules.iter().map(|v| quote! { #v }).collect();
        blocks.push(quote! {
            ::kdl_config::run_field_validations(
                &#field_ident,
                &[#(#validation_exprs),*],
                #struct_name,
                #field_name,
                #kdl_key,
                &mut __kdl_validation_errors,
            );
        });
    }

    // Count validations (MinItems/MaxItems for vecs and collections)
    if !count_rules.is_empty() {
        match kind {
            FieldKind::ValueVec | FieldKind::NodeVec | FieldKind::Collection => {
                let validation_exprs: Vec<TokenStream> =
                    count_rules.iter().map(|v| quote! { #v }).collect();
                blocks.push(quote! {
                    ::kdl_config::run_count_validations(
                        &#field_ident,
                        &[#(#validation_exprs),*],
                        #struct_name,
                        #field_name,
                        #kdl_key,
                        &mut __kdl_validation_errors,
                    );
                });
            }
            _ => {
                // MinItems/MaxItems on a scalar field is a compile-time error
                blocks.push(
                    quote! { compile_error!("min_items/max_items validation is only valid for Vec/collection fields"); },
                );
            }
        }
    }

    // Func validations
    for v in &func_rules {
        if let ValidationRule::Func(path_str) = v {
            match syn::parse_str::<syn::Path>(path_str) {
                Ok(func_path) => {
                    if field.is_optional {
                        blocks.push(quote! {
                            if let Some(__kdl_validation_value) = &#field_ident {
                                ::kdl_config::run_func_validation(
                                    __kdl_validation_value,
                                    #func_path,
                                    #struct_name,
                                    #field_name,
                                    #kdl_key,
                                    &mut __kdl_validation_errors,
                                );
                            }
                        });
                    } else {
                        blocks.push(quote! {
                            ::kdl_config::run_func_validation(
                                &#field_ident,
                                #func_path,
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                &mut __kdl_validation_errors,
                            );
                        });
                    }
                }
                Err(e) => {
                    let msg = format!("invalid function path in validate(func(...)): {e}");
                    blocks.push(quote! { compile_error!(#msg); });
                }
            }
        }
    }

    if blocks.is_empty() {
        return quote! {};
    }

    // Wrap the validation calls to stamp per-field location on any new errors.
    // The __kdl_field_offset_{field} variable is set by the scalar parser when a
    // source entry is known. For non-scalar fields it defaults to None, meaning
    // the node-level offset from with_context applies as the fallback.
    let field_offset_ident = format_ident!("__kdl_field_offset_{}", field_ident);
    quote! {
        {
            let __pre_count = __kdl_validation_errors.len();
            #(#blocks)*
            // Stamp per-field source location on newly added validation errors.
            if let ::core::option::Option::Some(offset) = #field_offset_ident {
                if let ::core::option::Option::Some(source) = ctx.source {
                    for err in &mut __kdl_validation_errors[__pre_count..] {
                        if err.location.is_none() {
                            err.location = ::core::option::Option::Some(source.location(offset));
                        }
                    }
                }
            }
        }
    }
}

/// Generate struct-level validation calls (func validators on the fully constructed value).
fn generate_struct_validations(struct_attrs: &StructAttrs, struct_name: &str) -> TokenStream {
    let mut blocks = Vec::new();

    for v in &struct_attrs.validations {
        if let ValidationRule::Func(path_str) = v {
            match syn::parse_str::<syn::Path>(path_str) {
                Ok(func_path) => {
                    blocks.push(quote! {
                        if let Err(msg) = #func_path(&__kdl_value) {
                            return Err(::kdl_config::KdlConfigError::custom(#struct_name, msg));
                        }
                    });
                }
                Err(e) => {
                    let msg =
                        format!("invalid function path in struct-level validate(func(...)): {e}");
                    blocks.push(quote! { compile_error!(#msg); });
                }
            }
        }
    }

    if blocks.is_empty() {
        quote! {}
    } else {
        quote! { #(#blocks)* }
    }
}

fn generate_post_decode_hook(struct_attrs: &StructAttrs, struct_name: &str) -> TokenStream {
    let Some(path_str) = struct_attrs.post_decode.as_ref() else {
        return quote! {};
    };

    let func_path: syn::Path = match syn::parse_str(path_str) {
        Ok(p) => p,
        Err(e) => {
            let msg = format!("invalid function path in post_decode hook: {e}");
            return quote! { compile_error!(#msg); };
        }
    };

    quote! {
        if let Err(msg) = #func_path(&mut __kdl_value) {
            return Err(::kdl_config::KdlConfigError::custom(#struct_name, msg));
        }
    }
}

/// Generate cross-field validation code that runs after all fields are decoded.
fn generate_cross_field_validations(fields: &[FieldInfo], struct_name: &str) -> TokenStream {
    let mut blocks = Vec::new();

    for field in fields {
        let validations = &field.schema.validations;
        let field_ident = &field.ident;
        let field_name = field.ident.to_string();
        let kdl_key = &field.kdl_key;

        for v in validations {
            let other_field_name = match v {
                ValidationRule::LessThan(f)
                | ValidationRule::LessThanOrEqual(f)
                | ValidationRule::GreaterThan(f)
                | ValidationRule::GreaterThanOrEqual(f)
                | ValidationRule::EqualTo(f)
                | ValidationRule::NotEqualTo(f)
                | ValidationRule::ExistsIn(f)
                | ValidationRule::SubsetOf(f) => f,
                _ => continue,
            };

            // Find the other field by matching kdl_key or field ident name
            let other_ident_field = fields
                .iter()
                .find(|f| f.kdl_key == *other_field_name || f.ident == other_field_name.as_str());

            let validation_expr: TokenStream = quote! { #v };

            if let Some(other_field) = other_ident_field {
                let other_ident = &other_field.ident;
                let this_optional = field.is_optional;
                let other_optional = other_field.is_optional;

                let call = match v {
                    ValidationRule::ExistsIn(_) => {
                        quote! {
                            ::kdl_config::run_exists_in_validation(
                                __kdl_cross_this,
                                __kdl_cross_other,
                                #other_field_name,
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                &mut __kdl_validation_errors,
                            );
                        }
                    }
                    ValidationRule::SubsetOf(_) => {
                        quote! {
                            ::kdl_config::run_subset_of_validation(
                                __kdl_cross_this,
                                __kdl_cross_other,
                                #other_field_name,
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                &mut __kdl_validation_errors,
                            );
                        }
                    }
                    _ => {
                        let this_ty = if this_optional {
                            field.inner_type().unwrap_or(&field.ty)
                        } else {
                            &field.ty
                        };
                        let other_ty = if other_optional {
                            other_field.inner_type().unwrap_or(&other_field.ty)
                        } else {
                            &other_field.ty
                        };
                        if quote! { #this_ty }.to_string() != quote! { #other_ty }.to_string() {
                            let message = format!(
                                "cross-field numeric validation requires matching field types; '{}' and '{}' differ",
                                field_name, other_field_name
                            );
                            blocks.push(quote! { compile_error!(#message); });
                            continue;
                        }
                        quote! {
                            ::kdl_config::run_typed_cross_field_validation(
                                __kdl_cross_this,
                                __kdl_cross_other,
                                &#validation_expr,
                                #other_field_name,
                                #struct_name,
                                #field_name,
                                #kdl_key,
                                &mut __kdl_validation_errors,
                            );
                        }
                    }
                };

                let block = match (this_optional, other_optional) {
                    (false, false) => quote! {
                        let __kdl_cross_this = &#field_ident;
                        let __kdl_cross_other = &#other_ident;
                        #call
                    },
                    (true, false) => quote! {
                        if let Some(__kdl_cross_this) = &#field_ident {
                            let __kdl_cross_other = &#other_ident;
                            #call
                        }
                    },
                    (false, true) => quote! {
                        if let Some(__kdl_cross_other) = &#other_ident {
                            let __kdl_cross_this = &#field_ident;
                            #call
                        }
                    },
                    (true, true) => quote! {
                        if let (Some(__kdl_cross_this), Some(__kdl_cross_other)) = (&#field_ident, &#other_ident) {
                            #call
                        }
                    },
                };
                blocks.push(block);
            } else {
                let msg = format!(
                    "cross-field validation references unknown field '{}'",
                    other_field_name
                );
                blocks.push(quote! { compile_error!(#msg); });
            }
        }
    }

    if blocks.is_empty() {
        quote! {}
    } else {
        quote! { #(#blocks)* }
    }
}

fn snake_to_upper_camel(ident: &Ident) -> String {
    let raw = ident.to_string();
    let name = raw.strip_prefix("r#").unwrap_or(&raw);
    name.split('_')
        .filter(|s| !s.is_empty())
        .map(|s| {
            let mut chars = s.chars();
            match chars.next() {
                Some(c) => {
                    let mut out = c.to_uppercase().to_string();
                    out.push_str(chars.as_str());
                    out
                }
                None => String::new(),
            }
        })
        .collect()
}
