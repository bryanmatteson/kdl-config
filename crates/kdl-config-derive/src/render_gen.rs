use proc_macro2::TokenStream;
use quote::quote;
use syn::Ident;

use crate::attrs::{
    BoolMode, CollectionMode, DefaultPlacement, FieldInfo, FieldKind, FieldOrder, FlagStyle,
    RenderPlacement, StructAttrs, field_kind, is_borrowed_str_type,
};

fn str_ref_expr_for_ty(ty: &syn::Type, ref_expr: &TokenStream) -> Option<TokenStream> {
    if matches!(ty, syn::Type::Reference(_)) && is_borrowed_str_type(ty) {
        return Some(quote! { *(#ref_expr) });
    }
    if let syn::Type::Path(tp) = ty
        && let Some(seg) = tp.path.segments.last()
    {
        match seg.ident.to_string().as_str() {
            "String" | "KdlStr" => return Some(quote! { (#ref_expr).as_str() }),
            "Cow" => return Some(quote! { ::core::convert::AsRef::<str>::as_ref(#ref_expr) }),
            _ => {}
        }
    }
    None
}

fn is_known_to_arena_value_ty(ty: &syn::Type) -> bool {
    if is_borrowed_str_type(ty) {
        return true;
    }
    if let syn::Type::Path(tp) = ty
        && let Some(seg) = tp.path.segments.last()
    {
        return matches!(
            seg.ident.to_string().as_str(),
            "String"
                | "KdlStr"
                | "Identifier"
                | "LenientIdentifier"
                | "ArenaIdent"
                | "ArenaLenientIdent"
                | "ArenaValue"
                | "Value"
                | "PathBuf"
                | "Duration"
                | "PositiveCount"
                | "Weight"
                | "bool"
                | "i8"
                | "i16"
                | "i32"
                | "i64"
                | "i128"
                | "isize"
                | "u8"
                | "u16"
                | "u32"
                | "u64"
                | "usize"
                | "f32"
                | "f64"
        );
    }
    false
}

fn arena_value_from_ref_expr(field: &FieldInfo, ref_expr: TokenStream) -> TokenStream {
    if field.from_type.is_none() {
        if field.identifier
            && let Some(elem_ty) = scalar_elem_type(field)
            && let Some(str_expr) = str_ref_expr_for_ty(elem_ty, &ref_expr)
        {
            return quote! {
                ::kdl_config::ArenaValue::LenientIdentifier(
                    ::kdl_config::ArenaLenientIdent::new(arena.alloc_str(#str_expr))
                )
            };
        }
        if let Some(elem_ty) = scalar_elem_type(field)
            && is_known_to_arena_value_ty(elem_ty)
        {
            return quote! { ::kdl_config::ToArenaValue::to_arena_value(#ref_expr, arena) };
        }
    }
    let val_expr = value_from_ref_expr(field, ref_expr);
    quote! { ::kdl_config::ArenaValue::from_owned_in(&#val_expr, arena) }
}

/// Generate a `Value::from(...)` expression from a borrowed value reference,
/// avoiding temporary `String::clone()` allocations for `String` fields.
fn value_from_ref_expr(field: &FieldInfo, ref_expr: TokenStream) -> TokenStream {
    if field.from_type.is_none() {
        let elem_ty = if field.is_optional || field.is_vec || field.is_option_vec {
            let inner = field.inner_type().unwrap_or(&field.ty);
            if field.is_option_vec {
                crate::attrs::extract_inner_type(inner).unwrap_or(inner)
            } else {
                inner
            }
        } else {
            &field.ty
        };
        if let Some(str_expr) = str_ref_expr_for_ty(elem_ty, &ref_expr) {
            if field.identifier {
                return quote! {
                    ::kdl_config::Value::from(::kdl_config::LenientIdentifier::new(#str_expr))
                };
            }
            return quote! { ::kdl_config::Value::from(#str_expr) };
        }
    }
    value_from_expr(field, quote! { (#ref_expr).clone() })
}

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

pub(crate) struct FieldAccessor {
    pub(crate) value: TokenStream,
    pub(crate) reference: TokenStream,
    pub(crate) bool_value: TokenStream,
}

impl FieldAccessor {
    pub(crate) fn for_self(field: &FieldInfo) -> Self {
        let ident = &field.ident;
        Self {
            value: quote! { self.#ident },
            reference: quote! { &self.#ident },
            bool_value: quote! { self.#ident },
        }
    }

    pub(crate) fn binding(field: &FieldInfo) -> Self {
        let ident = &field.ident;
        Self {
            value: quote! { #ident },
            reference: quote! { #ident },
            bool_value: quote! { *#ident },
        }
    }
}

pub fn generate_render_impl(
    struct_name: &Ident,
    lifetime: Option<&syn::Lifetime>,
    struct_attrs: &StructAttrs,
    fields: &[FieldInfo],
) -> TokenStream {
    let (impl_generics, ty_generics) = match lifetime {
        Some(lt) => (quote! { <#lt> }, quote! { <#lt> }),
        None => (quote! {}, quote! {}),
    };

    if let Some(streaming) = try_generate_streaming_render(struct_attrs, fields) {
        let render_fn_body = streaming.render_fn_body;
        let render_node_fn_body = streaming.render_node_fn_body;
        let render_node_in_fn_body = streaming.render_node_in_fn_body;
        let render_size_hint_fn = streaming.render_size_hint_fn;
        let document_body_fn = streaming.document_body_fn;
        return quote! {
            impl #impl_generics ::kdl_config::KdlRender for #struct_name #ty_generics {
                fn render<W: ::std::fmt::Write>(&self, w: &mut W, name: &str, indent: usize) -> ::std::fmt::Result {
                    #render_fn_body
                }

                fn render_node(&self, name: &str) -> ::kdl_config::Node {
                    #render_node_fn_body
                }

                fn render_node_in<'__kdl_a>(
                    &self,
                    arena: &'__kdl_a ::kdl_config::KdlArena,
                    name: &'__kdl_a str,
                ) -> ::kdl_config::ArenaNode<'__kdl_a> {
                    #render_node_in_fn_body
                }

                #render_size_hint_fn
                #document_body_fn
            }
        };
    }

    let render_node_body = render_node_body_with_accessor(
        struct_attrs,
        fields,
        quote! { name.to_string() },
        None,
        FieldAccessor::for_self,
    );
    let render_node_body = if struct_attrs.bare_identifiers {
        quote! {
            ::kdl_config::with_bare_identifiers(|| { #render_node_body })
        }
    } else {
        render_node_body
    };

    let render_body = render_body_with_accessor(
        struct_attrs,
        fields,
        quote! { name.to_string() },
        None,
        FieldAccessor::for_self,
    );
    let render_body = if struct_attrs.bare_identifiers {
        quote! {
            ::kdl_config::with_bare_identifiers(|| #render_body)
        }
    } else {
        render_body
    };

    quote! {
        impl #impl_generics ::kdl_config::KdlRender for #struct_name #ty_generics {
            fn render<W: ::std::fmt::Write>(&self, w: &mut W, name: &str, indent: usize) -> ::std::fmt::Result {
                let rendered = #render_body;
                if indent == 0 {
                    w.write_str(&rendered)?;
                } else {
                    for (line_idx, line) in rendered.lines().enumerate() {
                        if line_idx > 0 {
                            w.write_char('\n')?;
                        }
                        ::kdl_config::write_indent(w, indent)?;
                        w.write_str(line)?;
                    }
                }
                Ok(())
            }

            fn render_node(&self, name: &str) -> ::kdl_config::Node {
                #render_node_body
            }
        }
    }
}

struct StreamingRender {
    render_fn_body: TokenStream,
    render_node_fn_body: TokenStream,
    render_node_in_fn_body: TokenStream,
    render_size_hint_fn: TokenStream,
    document_body_fn: TokenStream,
}

fn type_last_segment_is(ty: &syn::Type, name: &str) -> bool {
    matches!(
        ty,
        syn::Type::Path(syn::TypePath { path, .. })
            if path.segments.last().is_some_and(|seg| seg.ident == name)
    )
}

fn scalar_elem_type(field: &FieldInfo) -> Option<&syn::Type> {
    if field.is_option_vec {
        let vec_ty = crate::attrs::extract_inner_type(&field.ty)?;
        crate::attrs::extract_inner_type(vec_ty)
    } else if field.is_vec || field.is_optional {
        crate::attrs::extract_inner_type(&field.ty)
    } else {
        Some(&field.ty)
    }
}

fn render_condition_opt(field: &FieldInfo, accessor: &FieldAccessor) -> Option<TokenStream> {
    if let Some(ref predicate) = field.skip_serializing_if {
        let path: TokenStream = predicate.parse().unwrap_or_else(|_| {
            let ident = syn::Ident::new(predicate, proc_macro2::Span::call_site());
            quote! { #ident }
        });
        let reference = &accessor.reference;
        return Some(quote! { !(#path(#reference)) });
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
        None
    } else {
        Some(quote! { #(#checks)&&* })
    }
}

fn wrap_cond(cond: Option<TokenStream>, body: TokenStream) -> TokenStream {
    if let Some(cond) = cond {
        quote! {
            if #cond {
                #body
            }
        }
    } else {
        body
    }
}

fn emit_streaming_arg(field: &FieldInfo, val_ref: TokenStream) -> TokenStream {
    if field.from_type.is_none() {
        if let Some(elem_ty) = scalar_elem_type(field) {
            if let Some(str_expr) = str_ref_expr_for_ty(elem_ty, &val_ref) {
                if field.identifier {
                    return quote! {
                        w.write_char(' ')?;
                        ::kdl_config::write_kdl_lenient_str(w, #str_expr)?;
                    };
                }
                return quote! {
                    w.write_char(' ')?;
                    ::kdl_config::write_kdl_string(w, #str_expr)?;
                };
            }
            if type_last_segment_is(elem_ty, "Identifier") {
                return quote! {
                    w.write_char(' ')?;
                    w.write_str(::kdl_config::Identifier::as_str(#val_ref))?;
                };
            }
            if type_last_segment_is(elem_ty, "LenientIdentifier") {
                return quote! {
                    w.write_char(' ')?;
                    ::kdl_config::write_kdl_lenient_str(w, ::kdl_config::LenientIdentifier::as_str(#val_ref))?;
                };
            }
            if type_last_segment_is(elem_ty, "ArenaIdent") {
                return quote! {
                    w.write_char(' ')?;
                    w.write_str(::kdl_config::ArenaIdent::as_str(#val_ref))?;
                };
            }
            if type_last_segment_is(elem_ty, "ArenaLenientIdent") {
                return quote! {
                    w.write_char(' ')?;
                    ::kdl_config::write_kdl_lenient_str(w, ::kdl_config::ArenaLenientIdent::as_str(#val_ref))?;
                };
            }
        }
        if field.identifier {
            return quote! {
                w.write_char(' ')?;
                ::kdl_config::write_kdl_lenient_str(w, #val_ref)?;
            };
        }
    }
    let val_expr = value_from_expr(field, quote! { (#val_ref).clone() });
    quote! {
        ::kdl_config::write_kdl_positional_value(w, &#val_expr)?;
    }
}

fn emit_streaming_keyed(field: &FieldInfo, val_ref: TokenStream) -> TokenStream {
    let key = &field.kdl_key;
    if field.from_type.is_none() {
        if let Some(elem_ty) = scalar_elem_type(field) {
            if let Some(str_expr) = str_ref_expr_for_ty(elem_ty, &val_ref) {
                if field.identifier {
                    return quote! {
                        ::kdl_config::write_kdl_keyed_lenient_str(w, #key, #str_expr)?;
                    };
                }
                return quote! {
                    ::kdl_config::write_kdl_keyed_string(w, #key, #str_expr)?;
                };
            }
            if type_last_segment_is(elem_ty, "Identifier") {
                return quote! {
                    ::kdl_config::write_kdl_keyed_raw(w, #key, ::kdl_config::Identifier::as_str(#val_ref))?;
                };
            }
            if type_last_segment_is(elem_ty, "LenientIdentifier") {
                return quote! {
                    ::kdl_config::write_kdl_keyed_lenient_str(w, #key, ::kdl_config::LenientIdentifier::as_str(#val_ref))?;
                };
            }
            if type_last_segment_is(elem_ty, "ArenaIdent") {
                return quote! {
                    ::kdl_config::write_kdl_keyed_raw(w, #key, ::kdl_config::ArenaIdent::as_str(#val_ref))?;
                };
            }
            if type_last_segment_is(elem_ty, "ArenaLenientIdent") {
                return quote! {
                    ::kdl_config::write_kdl_keyed_lenient_str(w, #key, ::kdl_config::ArenaLenientIdent::as_str(#val_ref))?;
                };
            }
        }
        if field.identifier {
            return quote! {
                ::kdl_config::write_kdl_keyed_lenient_str(w, #key, #val_ref)?;
            };
        }
    }
    let val_expr = value_from_expr(field, quote! { (#val_ref).clone() });
    quote! {
        ::kdl_config::write_kdl_keyed_atom(w, #key, &#val_expr)?;
    }
}

enum StreamingChildKind {
    Value,
    Child,
    Children,
}

fn try_generate_streaming_render(
    struct_attrs: &StructAttrs,
    fields: &[FieldInfo],
) -> Option<StreamingRender> {
    let mut positionals: Vec<(usize, usize, &FieldInfo)> = Vec::new();
    let mut keyed: Vec<(usize, &FieldInfo, bool)> = Vec::new(); // (decl_idx, field, is_bool_value_only)
    let mut flags: Vec<(usize, &FieldInfo, BoolMode)> = Vec::new();
    let mut value_children: Vec<(usize, &FieldInfo)> = Vec::new();
    let mut node_children: Vec<(usize, &FieldInfo, StreamingChildKind)> = Vec::new();
    let mut rest_attrs_fields: Vec<&FieldInfo> = Vec::new();
    let mut rest_children_fields: Vec<&FieldInfo> = Vec::new();
    let mut has_modifier_field = false;

    for (decl_idx, field) in fields.iter().enumerate() {
        if field.is_skipped {
            continue;
        }
        if field.is_modifier {
            has_modifier_field = true;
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
        if field.flatten
            || field.collection.is_some()
            || field.tag_attr.is_some()
            || !field.hoist_attrs.is_empty()
        {
            return None;
        }

        let kind = field_kind(field);
        match render_placement_for(struct_attrs, field, kind) {
            RenderPlacement::Attr => {
                if field.placement.positional_list {
                    return None;
                } else if let Some(pos_idx) = field.placement.positional {
                    positionals.push((pos_idx, decl_idx, field));
                } else if field.placement.flag.is_some() || field.is_bool {
                    let bool_mode = field.bool_mode.unwrap_or(
                        struct_attrs
                            .default_bool
                            .unwrap_or(BoolMode::PresenceAndValue),
                    );
                    if matches!(bool_mode, BoolMode::ValueOnly) {
                        keyed.push((decl_idx, field, true));
                    } else {
                        flags.push((decl_idx, field, bool_mode));
                    }
                } else if field.is_vec || field.is_option_vec {
                    return None;
                } else {
                    keyed.push((decl_idx, field, false));
                }
            }
            RenderPlacement::Value => {
                if is_presence_only_bool(field, struct_attrs) {
                    flags.push((decl_idx, field, BoolMode::PresenceOnly));
                } else {
                    value_children.push((decl_idx, field));
                }
            }
            RenderPlacement::Child => {
                node_children.push((decl_idx, field, StreamingChildKind::Child));
            }
            RenderPlacement::Children => {
                node_children.push((decl_idx, field, StreamingChildKind::Children));
            }
            RenderPlacement::Registry => return None,
        }
    }

    // Lexicographical flag ordering depends on runtime bool values ("foo" vs "no-foo").
    if struct_attrs.field_order == FieldOrder::Lexicographical && flags.len() > 1 {
        return None;
    }

    positionals.sort_by_key(|(pos_idx, decl_idx, _)| (*pos_idx, *decl_idx));
    if struct_attrs.field_order != FieldOrder::Declaration {
        keyed.sort_by(|(a_idx, a, _), (b_idx, b, _)| {
            a.kdl_key.cmp(&b.kdl_key).then(a_idx.cmp(b_idx))
        });
    }

    let modifier_expr = modifier_expr_for(fields, FieldAccessor::for_self);

    let pos_stmts: Vec<TokenStream> = positionals
        .iter()
        .map(|(_, _, field)| {
            let access = FieldAccessor::for_self(field);
            let ident = &field.ident;
            let cond = render_condition_opt(field, &access);
            let body = if field.is_optional {
                let emit = emit_streaming_arg(field, quote! { __kdl_val });
                quote! {
                    if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                        #emit
                    }
                }
            } else {
                emit_streaming_arg(field, quote! { &self.#ident })
            };
            wrap_cond(cond, body)
        })
        .collect();

    let keyed_stmts: Vec<TokenStream> = keyed
        .iter()
        .map(|(_, field, is_bool_value_only)| {
            let access = FieldAccessor::for_self(field);
            let ident = &field.ident;
            let key = &field.kdl_key;
            let cond = render_condition_opt(field, &access);
            let body = if *is_bool_value_only {
                if field.is_optional {
                    quote! {
                        if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                            ::kdl_config::write_kdl_keyed_raw(
                                w,
                                #key,
                                if *__kdl_val { "#true" } else { "#false" },
                            )?;
                        }
                    }
                } else {
                    quote! {
                        ::kdl_config::write_kdl_keyed_raw(
                            w,
                            #key,
                            if self.#ident { "#true" } else { "#false" },
                        )?;
                    }
                }
            } else if field.is_optional {
                let emit = emit_streaming_keyed(field, quote! { __kdl_val });
                quote! {
                    if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                        #emit
                    }
                }
            } else {
                emit_streaming_keyed(field, quote! { &self.#ident })
            };
            wrap_cond(cond, body)
        })
        .collect();

    let rest_attr_stmts: Vec<TokenStream> = rest_attrs_fields
        .iter()
        .map(|field| {
            let ident = &field.ident;
            if field.is_arena_rest_attrs {
                quote! {
                    ::kdl_config::fast_dom::write_rest_attrs_slice(w, self.#ident)?;
                }
            } else {
                quote! {
                    for (__kdl_key, __kdl_val) in &self.#ident {
                        ::kdl_config::write_kdl_keyed_value(w, __kdl_key, __kdl_val)?;
                    }
                }
            }
        })
        .collect();

    let flag_stmts: Vec<TokenStream> = flags
        .iter()
        .map(|(_, field, bool_mode)| {
            let access = FieldAccessor::for_self(field);
            let ident = &field.ident;
            let key = &field.kdl_key;
            let cond = render_condition_opt(field, &access);
            let flag_style = field
                .flag_style
                .unwrap_or(struct_attrs.default_flag_style.unwrap_or(FlagStyle::Both));
            let (pos_flag, neg_flag) = match &field.placement.flag {
                Some((Some(pos), Some(neg))) => (pos.clone(), neg.clone()),
                _ => match flag_style {
                    FlagStyle::ValueNo | FlagStyle::Both => {
                        (key.to_string(), format!("no-{}", key))
                    }
                    FlagStyle::WithWithout => {
                        (format!("with-{}", key), format!("without-{}", key))
                    }
                },
            };

            let body = match bool_mode {
                BoolMode::PresenceOnly => {
                    if field.is_optional {
                        quote! {
                            if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                if *__kdl_val {
                                    ::kdl_config::write_kdl_flag(w, #pos_flag)?;
                                }
                            }
                        }
                    } else {
                        quote! {
                            if self.#ident {
                                ::kdl_config::write_kdl_flag(w, #pos_flag)?;
                            }
                        }
                    }
                }
                BoolMode::PresenceAndValue => {
                    if field.is_optional {
                        quote! {
                            if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                ::kdl_config::write_kdl_flag(
                                    w,
                                    if *__kdl_val { #pos_flag } else { #neg_flag },
                                )?;
                            }
                        }
                    } else {
                        quote! {
                            ::kdl_config::write_kdl_flag(
                                w,
                                if self.#ident { #pos_flag } else { #neg_flag },
                            )?;
                        }
                    }
                }
                BoolMode::ValueOnly => unreachable!("ValueOnly bools are emitted in keyed_stmts"),
            };
            wrap_cond(cond, body)
        })
        .collect();

    // Order children at compile time to match `finish_rendered_children`.
    let mut ordered_children: Vec<(usize, &FieldInfo, StreamingChildKind)> = Vec::new();
    match struct_attrs.field_order {
        FieldOrder::Canonical => {
            let mut vals = value_children;
            vals.sort_by(|(a_idx, a), (b_idx, b)| {
                a.kdl_key.cmp(&b.kdl_key).then(a_idx.cmp(b_idx))
            });
            for (idx, field) in vals {
                ordered_children.push((idx, field, StreamingChildKind::Value));
            }
            let mut nodes = node_children;
            nodes.sort_by(|(a_idx, a, _), (b_idx, b, _)| {
                a.kdl_key.cmp(&b.kdl_key).then(a_idx.cmp(b_idx))
            });
            ordered_children.extend(nodes);
        }
        FieldOrder::Declaration => {
            for (idx, field) in value_children {
                ordered_children.push((idx, field, StreamingChildKind::Value));
            }
            ordered_children.extend(node_children);
            ordered_children.sort_by_key(|(idx, _, _)| *idx);
        }
        FieldOrder::Lexicographical => {
            for (idx, field) in value_children {
                ordered_children.push((idx, field, StreamingChildKind::Value));
            }
            ordered_children.extend(node_children);
            ordered_children.sort_by(|(a_idx, a, _), (b_idx, b, _)| {
                a.kdl_key.cmp(&b.kdl_key).then(a_idx.cmp(b_idx))
            });
        }
    }

    let emit_children_at = |child_indent: TokenStream| -> Vec<TokenStream> {
        ordered_children
            .iter()
            .map(|(_, field, kind)| {
                let access = FieldAccessor::for_self(field);
                let ident = &field.ident;
                let key = &field.kdl_key;
                let cond = render_condition_opt(field, &access);
                let body = match kind {
                    StreamingChildKind::Value => {
                        if field.is_option_vec {
                            let emit_arg = emit_streaming_arg(field, quote! { __kdl_val });
                            quote! {
                                if let ::core::option::Option::Some(__kdl_vals) = &self.#ident {
                                    if !__kdl_vals.is_empty() {
                                        ::kdl_config::write_kdl_value_child_header(w, #key, #child_indent)?;
                                        for __kdl_val in __kdl_vals {
                                            #emit_arg
                                        }
                                        w.write_char('\n')?;
                                    }
                                }
                            }
                        } else if field.is_vec {
                            let emit_arg = emit_streaming_arg(field, quote! { __kdl_val });
                            quote! {
                                if !self.#ident.is_empty() {
                                    ::kdl_config::write_kdl_value_child_header(w, #key, #child_indent)?;
                                    for __kdl_val in &self.#ident {
                                        #emit_arg
                                    }
                                    w.write_char('\n')?;
                                }
                            }
                        } else if field.is_bool {
                            if field.is_optional {
                                quote! {
                                    if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                        ::kdl_config::write_kdl_value_child_header(w, #key, #child_indent)?;
                                        w.write_str(if *__kdl_val { " #true\n" } else { " #false\n" })?;
                                    }
                                }
                            } else {
                                quote! {
                                    ::kdl_config::write_kdl_value_child_header(w, #key, #child_indent)?;
                                    w.write_str(if self.#ident { " #true\n" } else { " #false\n" })?;
                                }
                            }
                        } else if field.is_optional {
                            let emit_arg = emit_streaming_arg(field, quote! { __kdl_val });
                            quote! {
                                if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                    ::kdl_config::write_kdl_value_child_header(w, #key, #child_indent)?;
                                    #emit_arg
                                    w.write_char('\n')?;
                                }
                            }
                        } else {
                            let emit_arg = emit_streaming_arg(field, quote! { &self.#ident });
                            quote! {
                                ::kdl_config::write_kdl_value_child_header(w, #key, #child_indent)?;
                                #emit_arg
                                w.write_char('\n')?;
                            }
                        }
                    }
                    StreamingChildKind::Child => {
                        if field.is_optional {
                            quote! {
                                if let ::core::option::Option::Some(__kdl_child) = &self.#ident {
                                    ::kdl_config::KdlRender::render(__kdl_child, w, #key, #child_indent)?;
                                    w.write_char('\n')?;
                                }
                            }
                        } else {
                            quote! {
                                ::kdl_config::KdlRender::render(&self.#ident, w, #key, #child_indent)?;
                                w.write_char('\n')?;
                            }
                        }
                    }
                    StreamingChildKind::Children => {
                        if field.is_option_vec {
                            quote! {
                                if let ::core::option::Option::Some(__kdl_children) = &self.#ident {
                                    for __kdl_child in __kdl_children.iter() {
                                        ::kdl_config::KdlRender::render(__kdl_child, w, #key, #child_indent)?;
                                        w.write_char('\n')?;
                                    }
                                }
                            }
                        } else {
                            quote! {
                                for __kdl_child in self.#ident.iter() {
                                    ::kdl_config::KdlRender::render(__kdl_child, w, #key, #child_indent)?;
                                    w.write_char('\n')?;
                                }
                            }
                        }
                    }
                };
                wrap_cond(cond, body)
            })
            .collect()
    };

    let children_block = if ordered_children.is_empty() && rest_children_fields.is_empty() {
        quote! {}
    } else {
        let mut has_unconditional_child = false;
        let mut presence_checks: Vec<TokenStream> = Vec::new();
        for (_, field, kind) in &ordered_children {
            let access = FieldAccessor::for_self(field);
            let ident = &field.ident;
            let cond = render_condition_opt(field, &access);
            let inner_check: Option<TokenStream> = match kind {
                StreamingChildKind::Value | StreamingChildKind::Children => {
                    if field.is_option_vec {
                        Some(quote! { self.#ident.as_ref().is_some_and(|__v| !__v.is_empty()) })
                    } else if field.is_vec {
                        Some(quote! { !self.#ident.is_empty() })
                    } else if field.is_optional {
                        Some(quote! { self.#ident.is_some() })
                    } else {
                        None
                    }
                }
                StreamingChildKind::Child => {
                    if field.is_optional {
                        Some(quote! { self.#ident.is_some() })
                    } else {
                        None
                    }
                }
            };
            match (cond, inner_check) {
                (None, None) => {
                    has_unconditional_child = true;
                    break;
                }
                (Some(c), None) => presence_checks.push(quote! { (#c) }),
                (None, Some(ic)) => presence_checks.push(ic),
                (Some(c), Some(ic)) => presence_checks.push(quote! { ((#c) && (#ic)) }),
            }
        }
        if !has_unconditional_child {
            for field in &rest_children_fields {
                let ident = &field.ident;
                presence_checks.push(quote! { !self.#ident.is_empty() });
            }
        }

        let child_stmts = emit_children_at(quote! { indent + 1 });
        let rest_child_stmts: Vec<TokenStream> = rest_children_fields
            .iter()
            .map(|field| {
                let ident = &field.ident;
                if field.is_arena_rest_children {
                    quote! {
                        for __kdl_child in self.#ident.iter() {
                            ::kdl_config::KdlRender::render(__kdl_child, w, __kdl_child.name, indent + 1)?;
                            w.write_char('\n')?;
                        }
                    }
                } else {
                    quote! {
                        for __kdl_child in &self.#ident {
                            ::kdl_config::write_captured_node_indented(w, __kdl_child, indent + 1)?;
                            w.write_char('\n')?;
                        }
                    }
                }
            })
            .collect();

        if has_unconditional_child {
            quote! {
                w.write_str(" {\n")?;
                #(#child_stmts)*
                #(#rest_child_stmts)*
                ::kdl_config::write_indent(w, indent)?;
                w.write_char('}')?;
            }
        } else {
            quote! {
                if #(#presence_checks)||* {
                    w.write_str(" {\n")?;
                    #(#child_stmts)*
                    #(#rest_child_stmts)*
                    ::kdl_config::write_indent(w, indent)?;
                    w.write_char('}')?;
                }
            }
        }
    };

    let render_core = quote! {
        ::kdl_config::write_indent(w, indent)?;
        ::kdl_config::write_node_header(w, name, #modifier_expr)?;
        #(#pos_stmts)*
        #(#keyed_stmts)*
        #(#rest_attr_stmts)*
        #(#flag_stmts)*
        #children_block
        Ok(())
    };

    let render_fn_body = if struct_attrs.bare_identifiers {
        quote! {
            ::kdl_config::with_bare_identifiers(|| { #render_core })
        }
    } else {
        render_core
    };

    // Document-root structs (children only, no header entries or rest_children) can stream
    // `to_kdl_document` directly into `w` without building any `Node` IR.
    let document_body_fn = if !has_modifier_field
        && positionals.is_empty()
        && keyed.is_empty()
        && flags.is_empty()
        && rest_attrs_fields.is_empty()
        && rest_children_fields.is_empty()
    {
        let doc_child_stmts = emit_children_at(quote! { 0 });
        let doc_core = quote! {
            #(#doc_child_stmts)*
            Ok(())
        };
        let doc_stream = if struct_attrs.bare_identifiers {
            quote! {
                ::kdl_config::with_bare_identifiers(|| { #doc_core })
            }
        } else {
            doc_core
        };
        quote! {
            fn render_document_body<W: ::std::fmt::Write>(
                &self,
                w: &mut W,
                name: &str,
                config: &::kdl_config::ParseConfig,
            ) -> ::std::fmt::Result {
                if !::kdl_config::uses_legacy_fragment_keywords(config) {
                    #doc_stream
                } else {
                    let root = ::kdl_config::KdlRender::render_node(self, name);
                    ::kdl_config::write_document_children_with_config(w, &root, config)
                }
            }
        }
    } else {
        quote! {}
    };

    // Direct compile-time-ordered `render_node` (no temporary Vecs, pre-sized Node, static attr keys).
    let field_order_tok = runtime_field_order(struct_attrs.field_order);
    let args_cap = positionals.len();
    let attrs_cap = keyed.len();
    let flags_cap_terms: Vec<TokenStream> = flags
        .iter()
        .map(|(_, field, bool_mode)| {
            let ident = &field.ident;
            let access = FieldAccessor::for_self(field);
            let active = match bool_mode {
                BoolMode::PresenceOnly => {
                    if field.is_optional {
                        quote! { self.#ident == ::core::option::Option::Some(true) }
                    } else {
                        quote! { self.#ident }
                    }
                }
                BoolMode::PresenceAndValue => {
                    if field.is_optional {
                        quote! { self.#ident.is_some() }
                    } else {
                        quote! { true }
                    }
                }
                BoolMode::ValueOnly => quote! { false },
            };
            if let Some(cond) = render_condition_opt(field, &access) {
                quote! { ::core::primitive::usize::from((#cond) && (#active)) }
            } else {
                quote! { ::core::primitive::usize::from(#active) }
            }
        })
        .collect();
    let flags_cap = if flags_cap_terms.is_empty() {
        quote! { 0usize }
    } else {
        quote! { #(#flags_cap_terms)+* }
    };

    let mut children_cap_terms: Vec<TokenStream> = Vec::new();
    let mut fixed_children_cap = 0usize;
    for (_, field, kind) in &ordered_children {
        let ident = &field.ident;
        match kind {
            StreamingChildKind::Children => {
                if field.is_option_vec {
                    children_cap_terms.push(quote! { self.#ident.as_ref().map_or(0, |v| v.len()) });
                } else {
                    children_cap_terms.push(quote! { self.#ident.len() });
                }
            }
            StreamingChildKind::Value | StreamingChildKind::Child => {
                fixed_children_cap += 1;
            }
        }
    }
    for field in &rest_children_fields {
        let ident = &field.ident;
        children_cap_terms.push(quote! { self.#ident.len() });
    }
    let children_cap_expr = if children_cap_terms.is_empty() {
        quote! { #fixed_children_cap }
    } else if fixed_children_cap == 0 {
        quote! { #(#children_cap_terms)+* }
    } else {
        quote! { #fixed_children_cap + #(#children_cap_terms)+* }
    };

    let node_pos_stmts: Vec<TokenStream> = positionals
        .iter()
        .map(|(_, _, field)| {
            let access = FieldAccessor::for_self(field);
            let ident = &field.ident;
            let cond = render_condition_opt(field, &access);
            let body = if field.is_optional {
                let val_expr = value_from_ref_expr(field, quote! { __kdl_val });
                quote! {
                    if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                        node.add_arg(#val_expr);
                    }
                }
            } else {
                let val_expr = value_from_ref_expr(field, quote! { (&self.#ident) });
                quote! {
                    node.add_arg(#val_expr);
                }
            };
            wrap_cond(cond, body)
        })
        .collect();

    let node_keyed_stmts: Vec<TokenStream> = keyed
        .iter()
        .map(|(_, field, is_bool_value_only)| {
            let access = FieldAccessor::for_self(field);
            let ident = &field.ident;
            let key = &field.kdl_key;
            let cond = render_condition_opt(field, &access);
            let body = if *is_bool_value_only {
                if field.is_optional {
                    quote! {
                        if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                            node.set_attr_static(#key, ::kdl_config::Value::Bool(*__kdl_val));
                        }
                    }
                } else {
                    quote! {
                        node.set_attr_static(#key, ::kdl_config::Value::Bool(self.#ident));
                    }
                }
            } else if field.is_optional {
                let val_expr = value_from_ref_expr(field, quote! { __kdl_val });
                quote! {
                    if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                        node.set_attr_static(#key, #val_expr);
                    }
                }
            } else {
                let val_expr = value_from_ref_expr(field, quote! { (&self.#ident) });
                quote! {
                    node.set_attr_static(#key, #val_expr);
                }
            };
            wrap_cond(cond, body)
        })
        .collect();

    let node_rest_attr_stmts: Vec<TokenStream> = rest_attrs_fields
        .iter()
        .map(|field| {
            let ident = &field.ident;
            if field.is_arena_rest_attrs {
                quote! {
                    for (__kdl_key, __kdl_val) in self.#ident.iter() {
                        node.add_extra_attr(*__kdl_key, __kdl_val.to_owned_value());
                    }
                }
            } else {
                quote! {
                    for (__kdl_key, __kdl_val) in &self.#ident {
                        node.add_extra_attr(__kdl_key.as_str(), __kdl_val.clone());
                    }
                }
            }
        })
        .collect();

    let node_flag_stmts: Vec<TokenStream> = flags
        .iter()
        .map(|(_, field, bool_mode)| {
            let access = FieldAccessor::for_self(field);
            let ident = &field.ident;
            let key = &field.kdl_key;
            let cond = render_condition_opt(field, &access);
            let flag_style = field
                .flag_style
                .unwrap_or(struct_attrs.default_flag_style.unwrap_or(FlagStyle::Both));
            let (pos_flag, neg_flag) = match &field.placement.flag {
                Some((Some(pos), Some(neg))) => (pos.clone(), neg.clone()),
                _ => match flag_style {
                    FlagStyle::ValueNo | FlagStyle::Both => {
                        (key.to_string(), format!("no-{}", key))
                    }
                    FlagStyle::WithWithout => {
                        (format!("with-{}", key), format!("without-{}", key))
                    }
                },
            };
            let body = match bool_mode {
                BoolMode::PresenceOnly => {
                    if field.is_optional {
                        quote! {
                            if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                if *__kdl_val {
                                    node.add_flag(#pos_flag);
                                }
                            }
                        }
                    } else {
                        quote! {
                            if self.#ident {
                                node.add_flag(#pos_flag);
                            }
                        }
                    }
                }
                BoolMode::PresenceAndValue => {
                    if field.is_optional {
                        quote! {
                            if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                node.add_flag(if *__kdl_val { #pos_flag } else { #neg_flag });
                            }
                        }
                    } else {
                        quote! {
                            node.add_flag(if self.#ident { #pos_flag } else { #neg_flag });
                        }
                    }
                }
                BoolMode::ValueOnly => unreachable!(),
            };
            wrap_cond(cond, body)
        })
        .collect();

    let node_child_stmts: Vec<TokenStream> = ordered_children
        .iter()
        .map(|(_, field, kind)| {
            let access = FieldAccessor::for_self(field);
            let ident = &field.ident;
            let key = &field.kdl_key;
            let cond = render_condition_opt(field, &access);
            let body = match kind {
                StreamingChildKind::Value => {
                    if field.is_option_vec {
                        let val_expr = value_from_expr(field, quote! { __kdl_val.clone() });
                        quote! {
                            if let ::core::option::Option::Some(__kdl_vals) = &self.#ident {
                                if !__kdl_vals.is_empty() {
                                    let mut __vn = ::kdl_config::Node::with_capacities(
                                        #key,
                                        ::kdl_config::Modifier::Inherit,
                                        ::kdl_config::FieldOrder::Canonical,
                                        __kdl_vals.len(),
                                        0,
                                        0,
                                        0,
                                    );
                                    for __kdl_val in __kdl_vals {
                                        __vn.add_arg(#val_expr);
                                    }
                                    node.add_child(__vn);
                                }
                            }
                        }
                    } else if field.is_vec {
                        let val_expr = value_from_expr(field, quote! { __kdl_val.clone() });
                        quote! {
                            if !self.#ident.is_empty() {
                                let mut __vn = ::kdl_config::Node::with_capacities(
                                    #key,
                                    ::kdl_config::Modifier::Inherit,
                                    ::kdl_config::FieldOrder::Canonical,
                                    self.#ident.len(),
                                    0,
                                    0,
                                    0,
                                );
                                for __kdl_val in &self.#ident {
                                    __vn.add_arg(#val_expr);
                                }
                                node.add_child(__vn);
                            }
                        }
                    } else if field.is_bool {
                        if field.is_optional {
                            quote! {
                                if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                    let mut __vn = ::kdl_config::Node::with_capacities(
                                        #key,
                                        ::kdl_config::Modifier::Inherit,
                                        ::kdl_config::FieldOrder::Canonical,
                                        1,
                                        0,
                                        0,
                                        0,
                                    );
                                    __vn.add_arg(::kdl_config::Value::Bool(*__kdl_val));
                                    node.add_child(__vn);
                                }
                            }
                        } else {
                            quote! {
                                let mut __vn = ::kdl_config::Node::with_capacities(
                                    #key,
                                    ::kdl_config::Modifier::Inherit,
                                    ::kdl_config::FieldOrder::Canonical,
                                    1,
                                    0,
                                    0,
                                    0,
                                );
                                __vn.add_arg(::kdl_config::Value::Bool(self.#ident));
                                node.add_child(__vn);
                            }
                        }
                    } else if field.is_optional {
                        let val_expr = value_from_ref_expr(field, quote! { __kdl_val });
                        quote! {
                            if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                let mut __vn = ::kdl_config::Node::with_capacities(
                                    #key,
                                    ::kdl_config::Modifier::Inherit,
                                    ::kdl_config::FieldOrder::Canonical,
                                    1,
                                    0,
                                    0,
                                    0,
                                );
                                __vn.add_arg(#val_expr);
                                node.add_child(__vn);
                            }
                        }
                    } else {
                        let val_expr = value_from_ref_expr(field, quote! { (&self.#ident) });
                        quote! {
                            let mut __vn = ::kdl_config::Node::with_capacities(
                                #key,
                                ::kdl_config::Modifier::Inherit,
                                ::kdl_config::FieldOrder::Canonical,
                                1,
                                0,
                                0,
                                0,
                            );
                            __vn.add_arg(#val_expr);
                            node.add_child(__vn);
                        }
                    }
                }
                StreamingChildKind::Child => {
                    if field.is_optional {
                        quote! {
                            if let ::core::option::Option::Some(__kdl_child) = &self.#ident {
                                node.add_child(::kdl_config::KdlRender::render_node(__kdl_child, #key));
                            }
                        }
                    } else {
                        quote! {
                            node.add_child(::kdl_config::KdlRender::render_node(&self.#ident, #key));
                        }
                    }
                }
                StreamingChildKind::Children => {
                    if field.is_option_vec {
                        quote! {
                            if let ::core::option::Option::Some(__kdl_children) = &self.#ident {
                                for __kdl_child in __kdl_children.iter() {
                                    node.add_child(::kdl_config::KdlRender::render_node(__kdl_child, #key));
                                }
                            }
                        }
                    } else {
                        quote! {
                            for __kdl_child in self.#ident.iter() {
                                node.add_child(::kdl_config::KdlRender::render_node(__kdl_child, #key));
                            }
                        }
                    }
                }
            };
            wrap_cond(cond, body)
        })
        .collect();

    let node_rest_child_stmts: Vec<TokenStream> = rest_children_fields
        .iter()
        .map(|field| {
            let ident = &field.ident;
            if field.is_arena_rest_children {
                quote! {
                    for __kdl_child in self.#ident.iter() {
                        node.add_child(::kdl_config::KdlRender::render_node(__kdl_child, __kdl_child.name));
                    }
                }
            } else {
                quote! {
                    for __kdl_child in &self.#ident {
                        node.add_child(::kdl_config::node_from_kdl_node(__kdl_child));
                    }
                }
            }
        })
        .collect();

    let render_node_core = quote! {
        let mut node = ::kdl_config::Node::with_capacities(
            name,
            #modifier_expr,
            #field_order_tok,
            #args_cap,
            #attrs_cap,
            #flags_cap,
            #children_cap_expr,
        );
        #(#node_pos_stmts)*
        #(#node_keyed_stmts)*
        #(#node_rest_attr_stmts)*
        #(#node_flag_stmts)*
        #(#node_child_stmts)*
        #(#node_rest_child_stmts)*
        node
    };

    let render_node_fn_body = if struct_attrs.bare_identifiers {
        quote! {
            ::kdl_config::with_bare_identifiers(|| { #render_node_core })
        }
    } else {
        render_node_core
    };

    // Fast output size hint so `to_kdl` / `to_kdl_document` allocate once with ~0 reallocs.
    let value_child_count = ordered_children
        .iter()
        .filter(|(_, _, kind)| matches!(kind, StreamingChildKind::Value))
        .count();
    let base_hint: usize = 24
        + positionals.len() * 16
        + keyed.len() * 22
        + flags.len() * 10
        + value_child_count * 28;
    let mut hint_terms: Vec<TokenStream> = Vec::new();
    for (_, field, kind) in &ordered_children {
        let ident = &field.ident;
        match kind {
            StreamingChildKind::Child => {
                if field.is_optional {
                    hint_terms.push(quote! {
                        self.#ident.as_ref().map_or(0, |c| ::kdl_config::KdlRender::render_size_hint(c) + 12)
                    });
                } else {
                    hint_terms.push(quote! {
                        ::kdl_config::KdlRender::render_size_hint(&self.#ident) + 12
                    });
                }
            }
            StreamingChildKind::Children => {
                if field.is_option_vec {
                    hint_terms.push(quote! {
                        self.#ident.as_ref().map_or(0, |v| {
                            v.iter().map(|c| ::kdl_config::KdlRender::render_size_hint(c) + 12).sum::<usize>()
                        })
                    });
                } else {
                    hint_terms.push(quote! {
                        self.#ident.iter().map(|c| ::kdl_config::KdlRender::render_size_hint(c) + 12).sum::<usize>()
                    });
                }
            }
            StreamingChildKind::Value => {}
        }
    }
    for field in &rest_attrs_fields {
        let ident = &field.ident;
        hint_terms.push(quote! { self.#ident.len() * 24 });
    }
    for field in &rest_children_fields {
        let ident = &field.ident;
        hint_terms.push(quote! { self.#ident.len() * 48 });
    }
    let hint_expr = if hint_terms.is_empty() {
        quote! { #base_hint }
    } else {
        quote! { #base_hint + #(#hint_terms)+* }
    };
    let render_size_hint_fn = quote! {
        #[inline]
        fn render_size_hint(&self) -> usize {
            #hint_expr
        }
    };

    // Zero-heap-alloc arena IR rendering (`KdlRenderIn::render_node_in`).
    let arena_args_expr = if positionals.is_empty() {
        quote! { &[][..] }
    } else {
        let stmts: Vec<TokenStream> = positionals
            .iter()
            .map(|(_, _, field)| {
                let access = FieldAccessor::for_self(field);
                let ident = &field.ident;
                let cond = render_condition_opt(field, &access);
                let body = if field.is_optional {
                    let val_expr = arena_value_from_ref_expr(field, quote! { __kdl_val });
                    quote! {
                        if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                            __col.push(arena, #val_expr);
                        }
                    }
                } else {
                    let val_expr = arena_value_from_ref_expr(field, quote! { (&self.#ident) });
                    quote! {
                        __col.push(arena, #val_expr);
                    }
                };
                wrap_cond(cond, body)
            })
            .collect();
        quote! {{
            let mut __col: ::kdl_config::ArenaCollector<'__kdl_a, ::kdl_config::ArenaValue<'__kdl_a>> =
                ::kdl_config::ArenaCollector::new();
            #(#stmts)*
            __col.finish(arena)
        }}
    };

    let arena_attrs_expr = if keyed.is_empty() {
        quote! { &[][..] }
    } else {
        let stmts: Vec<TokenStream> = keyed
            .iter()
            .map(|(_, field, is_bool_value_only)| {
                let access = FieldAccessor::for_self(field);
                let ident = &field.ident;
                let key = &field.kdl_key;
                let cond = render_condition_opt(field, &access);
                let body = if *is_bool_value_only {
                    if field.is_optional {
                        quote! {
                            if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                __col.push(arena, (#key, ::kdl_config::ArenaValue::Bool(*__kdl_val)));
                            }
                        }
                    } else {
                        quote! {
                            __col.push(arena, (#key, ::kdl_config::ArenaValue::Bool(self.#ident)));
                        }
                    }
                } else if field.is_optional {
                    let val_expr = arena_value_from_ref_expr(field, quote! { __kdl_val });
                    quote! {
                        if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                            __col.push(arena, (#key, #val_expr));
                        }
                    }
                } else {
                    let val_expr = arena_value_from_ref_expr(field, quote! { (&self.#ident) });
                    quote! {
                        __col.push(arena, (#key, #val_expr));
                    }
                };
                wrap_cond(cond, body)
            })
            .collect();
        quote! {{
            let mut __col: ::kdl_config::ArenaCollector<'__kdl_a, (&'__kdl_a str, ::kdl_config::ArenaValue<'__kdl_a>)> =
                ::kdl_config::ArenaCollector::new();
            #(#stmts)*
            __col.finish(arena)
        }}
    };

    let arena_extra_attrs_expr = if rest_attrs_fields.is_empty() {
        quote! { &[][..] }
    } else {
        let stmts: Vec<TokenStream> = rest_attrs_fields
            .iter()
            .map(|field| {
                let ident = &field.ident;
                if field.is_arena_rest_attrs {
                    quote! {
                        for (__kdl_key, __kdl_val) in self.#ident.iter() {
                            __col.push(
                                arena,
                                (
                                    arena.alloc_str(*__kdl_key),
                                    ::kdl_config::ToArenaValue::to_arena_value(__kdl_val, arena),
                                ),
                            );
                        }
                    }
                } else {
                    quote! {
                        for (__kdl_key, __kdl_val) in &self.#ident {
                            __col.push(
                                arena,
                                (
                                    arena.alloc_str(__kdl_key.as_str()),
                                    ::kdl_config::ArenaValue::from_owned_in(__kdl_val, arena),
                                ),
                            );
                        }
                    }
                }
            })
            .collect();
        quote! {{
            let mut __col: ::kdl_config::ArenaCollector<'__kdl_a, (&'__kdl_a str, ::kdl_config::ArenaValue<'__kdl_a>)> =
                ::kdl_config::ArenaCollector::new();
            #(#stmts)*
            __col.finish(arena)
        }}
    };

    let arena_flags_expr = if flags.is_empty() {
        quote! { &[][..] }
    } else {
        let stmts: Vec<TokenStream> = flags
            .iter()
            .map(|(_, field, bool_mode)| {
                let access = FieldAccessor::for_self(field);
                let ident = &field.ident;
                let key = &field.kdl_key;
                let cond = render_condition_opt(field, &access);
                let flag_style = field
                    .flag_style
                    .unwrap_or(struct_attrs.default_flag_style.unwrap_or(FlagStyle::Both));
                let (pos_flag, neg_flag) = match &field.placement.flag {
                    Some((Some(pos), Some(neg))) => (pos.clone(), neg.clone()),
                    _ => match flag_style {
                        FlagStyle::ValueNo | FlagStyle::Both => {
                            (key.to_string(), format!("no-{}", key))
                        }
                        FlagStyle::WithWithout => {
                            (format!("with-{}", key), format!("without-{}", key))
                        }
                    },
                };
                let body = match bool_mode {
                    BoolMode::PresenceOnly => {
                        if field.is_optional {
                            quote! {
                                if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                    if *__kdl_val {
                                        __col.push(arena, #pos_flag);
                                    }
                                }
                            }
                        } else {
                            quote! {
                                if self.#ident {
                                    __col.push(arena, #pos_flag);
                                }
                            }
                        }
                    }
                    BoolMode::PresenceAndValue => {
                        if field.is_optional {
                            quote! {
                                if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                    __col.push(arena, if *__kdl_val { #pos_flag } else { #neg_flag });
                                }
                            }
                        } else {
                            quote! {
                                __col.push(arena, if self.#ident { #pos_flag } else { #neg_flag });
                            }
                        }
                    }
                    BoolMode::ValueOnly => unreachable!(),
                };
                wrap_cond(cond, body)
            })
            .collect();
        quote! {{
            let mut __col: ::kdl_config::ArenaCollector<'__kdl_a, &'__kdl_a str> =
                ::kdl_config::ArenaCollector::new();
            #(#stmts)*
            __col.finish(arena)
        }}
    };

    let arena_children_expr = if ordered_children.is_empty() && rest_children_fields.is_empty() {
        quote! { &[][..] }
    } else {
        let stmts: Vec<TokenStream> = ordered_children
            .iter()
            .map(|(_, field, kind)| {
                let access = FieldAccessor::for_self(field);
                let ident = &field.ident;
                let key = &field.kdl_key;
                let cond = render_condition_opt(field, &access);
                let body = match kind {
                    StreamingChildKind::Value => {
                        if field.is_option_vec {
                            let val_expr = arena_value_from_ref_expr(field, quote! { __kdl_val });
                            quote! {
                                if let ::core::option::Option::Some(__kdl_vals) = &self.#ident {
                                    if !__kdl_vals.is_empty() {
                                        let mut __vargs = ::kdl_config::ArenaCollector::new();
                                        __vargs.reserve_in(arena, __kdl_vals.len());
                                        for __kdl_val in __kdl_vals.iter() {
                                            __vargs.push(arena, #val_expr);
                                        }
                                        let mut __vn = ::kdl_config::ArenaNode::named(#key);
                                        __vn.args = __vargs.finish(arena);
                                        __children.push(arena, __vn);
                                    }
                                }
                            }
                        } else if field.is_vec {
                            let val_expr = arena_value_from_ref_expr(field, quote! { __kdl_val });
                            quote! {
                                if !self.#ident.is_empty() {
                                    let mut __vargs = ::kdl_config::ArenaCollector::new();
                                    __vargs.reserve_in(arena, self.#ident.len());
                                    for __kdl_val in self.#ident.iter() {
                                        __vargs.push(arena, #val_expr);
                                    }
                                    let mut __vn = ::kdl_config::ArenaNode::named(#key);
                                    __vn.args = __vargs.finish(arena);
                                    __children.push(arena, __vn);
                                }
                            }
                        } else if field.is_bool {
                            if field.is_optional {
                                quote! {
                                    if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                        let mut __vn = ::kdl_config::ArenaNode::named(#key);
                                        __vn.args = arena.alloc_slice_copy(&[::kdl_config::ArenaValue::Bool(*__kdl_val)]);
                                        __children.push(arena, __vn);
                                    }
                                }
                            } else {
                                quote! {
                                    let mut __vn = ::kdl_config::ArenaNode::named(#key);
                                    __vn.args = arena.alloc_slice_copy(&[::kdl_config::ArenaValue::Bool(self.#ident)]);
                                    __children.push(arena, __vn);
                                }
                            }
                        } else if field.is_optional {
                            let val_expr = arena_value_from_ref_expr(field, quote! { __kdl_val });
                            quote! {
                                if let ::core::option::Option::Some(__kdl_val) = &self.#ident {
                                    let mut __vn = ::kdl_config::ArenaNode::named(#key);
                                    __vn.args = arena.alloc_slice_copy(&[#val_expr]);
                                    __children.push(arena, __vn);
                                }
                            }
                        } else {
                            let val_expr = arena_value_from_ref_expr(field, quote! { (&self.#ident) });
                            quote! {
                                let mut __vn = ::kdl_config::ArenaNode::named(#key);
                                __vn.args = arena.alloc_slice_copy(&[#val_expr]);
                                __children.push(arena, __vn);
                            }
                        }
                    }
                    StreamingChildKind::Child => {
                        if field.is_optional {
                            quote! {
                                if let ::core::option::Option::Some(__kdl_child) = &self.#ident {
                                    __children.push(arena, ::kdl_config::KdlRender::render_node_in(__kdl_child, arena, #key));
                                }
                            }
                        } else {
                            quote! {
                                __children.push(arena, ::kdl_config::KdlRender::render_node_in(&self.#ident, arena, #key));
                            }
                        }
                    }
                    StreamingChildKind::Children => {
                        if field.is_option_vec {
                            quote! {
                                if let ::core::option::Option::Some(__kdl_children) = &self.#ident {
                                    for __kdl_child in __kdl_children.iter() {
                                        __children.push(arena, ::kdl_config::KdlRender::render_node_in(__kdl_child, arena, #key));
                                    }
                                }
                            }
                        } else {
                            quote! {
                                for __kdl_child in self.#ident.iter() {
                                    __children.push(arena, ::kdl_config::KdlRender::render_node_in(__kdl_child, arena, #key));
                                }
                            }
                        }
                    }
                };
                wrap_cond(cond, body)
            })
            .collect();
        let rest_child_stmts: Vec<TokenStream> = rest_children_fields
            .iter()
            .map(|field| {
                let ident = &field.ident;
                if field.is_arena_rest_children {
                    quote! {
                        for __kdl_child in self.#ident.iter() {
                            __children.push(arena, ::kdl_config::KdlRender::render_node_in(__kdl_child, arena, arena.alloc_str(__kdl_child.name)));
                        }
                    }
                } else {
                    quote! {
                        for __kdl_child in self.#ident.iter() {
                            let __owned = ::kdl_config::node_from_kdl_node(__kdl_child);
                            __children.push(arena, ::kdl_config::ArenaNode::from_owned_in(&__owned, arena));
                        }
                    }
                }
            })
            .collect();
        quote! {{
            let mut __children: ::kdl_config::ArenaCollector<'__kdl_a, ::kdl_config::ArenaNode<'__kdl_a>> =
                ::kdl_config::ArenaCollector::new();
            __children.reserve_in(arena, #children_cap_expr);
            #(#stmts)*
            #(#rest_child_stmts)*
            __children.finish(arena)
        }}
    };

    let bare_idents_bool = struct_attrs.bare_identifiers;
    let render_node_in_fn_body = quote! {
        let _ = arena;
        ::kdl_config::ArenaNode {
            name,
            modifier: #modifier_expr,
            args: #arena_args_expr,
            attrs: #arena_attrs_expr,
            extra_attrs: #arena_extra_attrs_expr,
            flags: #arena_flags_expr,
            children: #arena_children_expr,
            field_order: #field_order_tok,
            bare_identifiers: #bare_idents_bool,
        }
    };

    Some(StreamingRender {
        render_fn_body,
        render_node_fn_body,
        render_node_in_fn_body,
        render_size_hint_fn,
        document_body_fn,
    })
}

pub(crate) fn render_body_with_accessor(
    struct_attrs: &StructAttrs,
    fields: &[FieldInfo],
    name_expr: TokenStream,
    modifier_expr: Option<TokenStream>,
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let ordered_render = render_fields_in_order(struct_attrs, fields, accessor);
    let modifier_expr = modifier_expr.unwrap_or_else(|| modifier_expr_for(fields, accessor));
    let field_order = runtime_field_order(struct_attrs.field_order);
    let finish_children = finish_rendered_children(struct_attrs.field_order);
    let rest_attrs = fields.iter().filter(|field| field.rest_attrs).map(|field| {
        let reference = accessor(field).reference;
        quote! {
            for (key, value) in #reference {
                renderer.extra_keyed(key, value);
            }
        }
    });
    let rest_children = fields
        .iter()
        .filter(|field| field.rest_children)
        .map(|field| {
            let reference = accessor(field).reference;
            quote! {
                for child in #reference {
                    renderer.child(::kdl_config::render_captured_node(child));
                }
            }
        });

    quote! {
        {
            let mut renderer = ::kdl_config::NodeRenderer::new(#name_expr, #modifier_expr);
            renderer.with_field_order(#field_order);

            let mut value_nodes: ::std::vec::Vec<(String, usize, String)> = ::std::vec::Vec::new();
            let mut child_nodes: ::std::vec::Vec<(String, usize, String)> = ::std::vec::Vec::new();
            let mut idx: usize = 0;

            #ordered_render
            #(#rest_attrs)*

            #finish_children
            #(#rest_children)*

            renderer.render()
        }
    }
}

pub(crate) fn render_node_body_with_accessor(
    struct_attrs: &StructAttrs,
    fields: &[FieldInfo],
    name_expr: TokenStream,
    modifier_expr: Option<TokenStream>,
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let ordered_render = render_fields_in_order_node(struct_attrs, fields, accessor);
    let modifier_expr = modifier_expr.unwrap_or_else(|| modifier_expr_for(fields, accessor));
    let field_order = runtime_field_order(struct_attrs.field_order);
    let finish_children = finish_node_children(struct_attrs.field_order);
    let sort_flags = if struct_attrs.field_order == FieldOrder::Lexicographical {
        quote! { flag_args.sort(); }
    } else {
        quote! {}
    };
    let rest_attrs = fields.iter().filter(|field| field.rest_attrs).map(|field| {
        let reference = accessor(field).reference;
        quote! {
            for (key, value) in #reference {
                node.add_extra_attr(key.clone(), value.clone());
            }
        }
    });
    let rest_children = fields
        .iter()
        .filter(|field| field.rest_children)
        .map(|field| {
            let reference = accessor(field).reference;
            quote! {
                for child in #reference {
                    node.add_child(::kdl_config::node_from_kdl_node(child));
                }
            }
        });

    quote! {
        let mut node = ::kdl_config::Node::named(#name_expr);
        node.modifier = #modifier_expr;
        node.set_field_order(#field_order);

        let mut positional_args: ::std::vec::Vec<(usize, ::kdl_config::Value, ::core::option::Option<String>)> = ::std::vec::Vec::new();
        let mut flag_args: ::std::vec::Vec<String> = ::std::vec::Vec::new();
        let mut value_nodes: ::std::vec::Vec<(String, usize, ::kdl_config::Node)> = ::std::vec::Vec::new();
        let mut child_nodes: ::std::vec::Vec<(String, usize, ::kdl_config::Node)> = ::std::vec::Vec::new();
        let mut idx: usize = 0;

        #ordered_render
        #(#rest_attrs)*

        positional_args.sort_by_key(|(idx, _, _)| *idx);
        for (_, value, repr) in positional_args {
            node.add_arg_with_repr(value, repr);
        }

        #sort_flags
        for flag in flag_args {
            node.add_flag(flag);
        }

        #finish_children
        #(#rest_children)*

        node
    }
}

fn runtime_field_order(field_order: FieldOrder) -> TokenStream {
    match field_order {
        FieldOrder::Canonical => quote! { ::kdl_config::FieldOrder::Canonical },
        FieldOrder::Declaration => quote! { ::kdl_config::FieldOrder::Declaration },
        FieldOrder::Lexicographical => quote! { ::kdl_config::FieldOrder::Lexicographical },
    }
}

fn finish_rendered_children(field_order: FieldOrder) -> TokenStream {
    match field_order {
        FieldOrder::Canonical => quote! {
            value_nodes.sort_by(|(a_name, a_idx, _), (b_name, b_idx, _)| {
                a_name.cmp(b_name).then(a_idx.cmp(b_idx))
            });
            for (_, _, rendered) in value_nodes {
                renderer.child(rendered);
            }

            child_nodes.sort_by(|(a_name, a_idx, _), (b_name, b_idx, _)| {
                a_name.cmp(b_name).then(a_idx.cmp(b_idx))
            });
            for (_, _, rendered) in child_nodes {
                renderer.child(rendered);
            }
        },
        FieldOrder::Declaration => quote! {
            value_nodes.append(&mut child_nodes);
            value_nodes.sort_by_key(|(_, idx, _)| *idx);
            for (_, _, rendered) in value_nodes {
                renderer.child(rendered);
            }
        },
        FieldOrder::Lexicographical => quote! {
            value_nodes.append(&mut child_nodes);
            value_nodes.sort_by(|(a_name, a_idx, _), (b_name, b_idx, _)| {
                a_name.cmp(b_name).then(a_idx.cmp(b_idx))
            });
            for (_, _, rendered) in value_nodes {
                renderer.child(rendered);
            }
        },
    }
}

fn finish_node_children(field_order: FieldOrder) -> TokenStream {
    match field_order {
        FieldOrder::Canonical => quote! {
            value_nodes.sort_by(|(a_name, a_idx, _), (b_name, b_idx, _)| {
                a_name.cmp(b_name).then(a_idx.cmp(b_idx))
            });
            child_nodes.sort_by(|(a_name, a_idx, _), (b_name, b_idx, _)| {
                a_name.cmp(b_name).then(a_idx.cmp(b_idx))
            });
            for (_, _, child) in value_nodes {
                node.add_child(child);
            }
            for (_, _, child) in child_nodes {
                node.add_child(child);
            }
        },
        FieldOrder::Declaration => quote! {
            value_nodes.append(&mut child_nodes);
            value_nodes.sort_by_key(|(_, idx, _)| *idx);
            for (_, _, child) in value_nodes {
                node.add_child(child);
            }
        },
        FieldOrder::Lexicographical => quote! {
            value_nodes.append(&mut child_nodes);
            value_nodes.sort_by(|(a_name, a_idx, _), (b_name, b_idx, _)| {
                a_name.cmp(b_name).then(a_idx.cmp(b_idx))
            });
            for (_, _, child) in value_nodes {
                node.add_child(child);
            }
        },
    }
}

fn render_fields_in_order(
    struct_attrs: &StructAttrs,
    fields: &[FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();

    for field in fields {
        if field.is_modifier || field.is_skipped || field.rest_attrs || field.rest_children {
            continue;
        }

        let render = render_field_in_order(struct_attrs, field, accessor);
        items.push(render);
    }

    quote! { #(#items)* }
}

fn render_fields_in_order_node(
    struct_attrs: &StructAttrs,
    fields: &[FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();

    for field in fields {
        if field.is_modifier || field.is_skipped || field.rest_attrs || field.rest_children {
            continue;
        }

        let render = render_field_in_order_node(struct_attrs, field, accessor);
        items.push(render);
    }

    quote! { #(#items)* }
}

fn render_field_in_order(
    struct_attrs: &StructAttrs,
    field: &FieldInfo,
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    if field.flatten {
        return render_flatten_fields(&[field], accessor);
    }

    if let Some(collection) = field.collection.as_ref()
        && matches!(
            collection.mode,
            CollectionMode::ChildrenMapAll | CollectionMode::ChildrenMapNode { .. }
        )
    {
        return render_children_map_fields(&[field], accessor);
    }

    let kind = field_kind(field);
    match render_placement_for(struct_attrs, field, kind) {
        RenderPlacement::Attr => {
            if field.placement.positional_list {
                render_positional_list_fields(&[field], accessor)
            } else if field.placement.positional.is_some() {
                render_positional_fields(&[field], accessor)
            } else if field.placement.flag.is_some() || field.is_bool {
                render_flag_fields(&[field], struct_attrs, accessor)
            } else {
                render_keyed_fields(&[field], accessor)
            }
        }
        RenderPlacement::Value => {
            if is_presence_only_bool(field, struct_attrs) {
                render_flag_fields(&[field], struct_attrs, accessor)
            } else {
                render_value_fields(&[field], struct_attrs, accessor)
            }
        }
        RenderPlacement::Child => render_child_fields(&[field], accessor),
        RenderPlacement::Children => render_children_fields(&[field], accessor),
        RenderPlacement::Registry => render_registry_fields(&[field], accessor),
    }
}

fn render_field_in_order_node(
    struct_attrs: &StructAttrs,
    field: &FieldInfo,
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    if field.flatten {
        return render_flatten_fields_node(&[field], accessor);
    }

    if let Some(collection) = field.collection.as_ref()
        && matches!(
            collection.mode,
            CollectionMode::ChildrenMapAll | CollectionMode::ChildrenMapNode { .. }
        )
    {
        return render_children_map_fields_node(&[field], accessor);
    }

    let kind = field_kind(field);
    match render_placement_for(struct_attrs, field, kind) {
        RenderPlacement::Attr => {
            if field.placement.positional_list {
                render_positional_list_fields_node(&[field], accessor)
            } else if field.placement.positional.is_some() {
                render_positional_fields_node(&[field], accessor)
            } else if field.placement.flag.is_some() || field.is_bool {
                render_flag_fields_node(&[field], struct_attrs, accessor)
            } else {
                render_keyed_fields_node(&[field], accessor)
            }
        }
        RenderPlacement::Value => {
            if is_presence_only_bool(field, struct_attrs) {
                render_flag_fields_node(&[field], struct_attrs, accessor)
            } else {
                render_value_fields_node(&[field], struct_attrs, accessor)
            }
        }
        RenderPlacement::Child => render_child_fields_node(&[field], accessor),
        RenderPlacement::Children => render_children_fields_node(&[field], accessor),
        RenderPlacement::Registry => render_registry_fields_node(&[field], accessor),
    }
}

fn is_presence_only_bool(field: &FieldInfo, struct_attrs: &StructAttrs) -> bool {
    field.is_bool
        && matches!(
            field.bool_mode.as_ref().unwrap_or(
                &struct_attrs
                    .default_bool
                    .unwrap_or(BoolMode::PresenceAndValue)
            ),
            BoolMode::PresenceOnly
        )
}

/// Determine the render placement for a field.
///
/// This intentionally differs from `update_gen::render_placement_for` for
/// collections. Rendering dispatches on `CollectionMode` (`Registry` versus
/// `ChildrenMap` to `Children`) to produce its output shape, while updates use
/// registry semantics to patch every collection mode.
fn render_placement_for(
    struct_attrs: &StructAttrs,
    field: &FieldInfo,
    kind: FieldKind,
) -> RenderPlacement {
    if let Some(render) = field.render {
        return render;
    }

    if let Some(collection) = field.collection.as_ref() {
        return match collection.mode {
            CollectionMode::Registry { .. } => RenderPlacement::Registry,
            CollectionMode::ChildrenMapAll | CollectionMode::ChildrenMapNode { .. } => {
                RenderPlacement::Children
            }
        };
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
    // For scalar fields with both attr and value, prefer attr for compact rendering
    // For Vec fields, prefer value to avoid repeated attrs with same key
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
        // For scalar values, always render as attrs for compact inline format
        // The default_placement primarily affects parsing, not rendering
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

fn modifier_expr_for(
    fields: &[FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    if let Some(field) = fields
        .iter()
        .find(|field| field.is_modifier && !field.is_skipped)
    {
        let access = accessor(field);
        if field.is_optional {
            let reference = &access.reference;
            quote! { (#reference).as_ref().cloned().unwrap_or(::kdl_config::Modifier::Inherit) }
        } else {
            let value = &access.value;
            quote! { #value }
        }
    } else {
        quote! { ::kdl_config::Modifier::Inherit }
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

fn render_positional_fields(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let idx = field.placement.positional.expect("positional field");
        let cond = render_condition(field, &access);

        let render_body = if field.is_optional {
            let reference = &access.reference;
            let val_expr = value_from_expr(field, quote! { value.clone() });
            quote! {
                if let Some(value) = #reference {
                    renderer.positional_raw(#idx, ::kdl_config::render_value(&#val_expr));
                }
            }
        } else {
            let value = &access.value;
            let val_expr = value_from_expr(field, quote! { #value.clone() });
            quote! {
                renderer.positional_raw(#idx, ::kdl_config::render_value(&#val_expr));
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_positional_list_fields(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let cond = render_condition(field, &access);

        let render_body = if field.is_option_vec {
            let reference = &access.reference;
            let val_expr = value_from_expr(field, quote! { value.clone() });
            quote! {
                if let Some(values) = #reference {
                    for (idx, value) in values.iter().enumerate() {
                        renderer.positional_raw(idx, ::kdl_config::render_value(&#val_expr));
                    }
                }
            }
        } else {
            let reference = &access.reference;
            let val_expr = value_from_expr(field, quote! { value.clone() });
            quote! {
                for (idx, value) in (#reference).iter().enumerate() {
                    renderer.positional_raw(idx, ::kdl_config::render_value(&#val_expr));
                }
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_keyed_fields(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let key = &field.kdl_key;
        let cond = render_condition(field, &access);

        let val_expr = value_from_expr(field, quote! { value.clone() });
        let render_body = if field.is_vec || field.is_option_vec {
            if field.is_option_vec {
                let reference = &access.reference;
                quote! {
                    if let Some(values) = #reference {
                        for value in values {
                            renderer.keyed_raw(#key, ::kdl_config::render_value(&#val_expr));
                        }
                    }
                }
            } else {
                let reference = &access.reference;
                quote! {
                    for value in #reference {
                        renderer.keyed_raw(#key, ::kdl_config::render_value(&#val_expr));
                    }
                }
            }
        } else if field.is_optional {
            let reference = &access.reference;
            quote! {
                if let Some(value) = #reference {
                    renderer.keyed_raw(#key, ::kdl_config::render_value(&#val_expr));
                }
            }
        } else {
            let value = &access.value;
            let owned_val_expr = value_from_expr(field, quote! { #value.clone() });
            quote! {
                renderer.keyed_raw(#key, ::kdl_config::render_value(&#owned_val_expr));
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_flag_fields(
    fields: &[&FieldInfo],
    struct_attrs: &StructAttrs,
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let key = &field.kdl_key;
        let cond = render_condition(field, &access);

        let bool_mode = field.bool_mode.unwrap_or(
            struct_attrs
                .default_bool
                .unwrap_or(BoolMode::PresenceAndValue),
        );
        let bool_mode_tokens = bool_mode_tokens(bool_mode);
        let flag_style = field
            .flag_style
            .unwrap_or(struct_attrs.default_flag_style.unwrap_or(FlagStyle::Both));

        let (pos_flag, neg_flag) = match &field.placement.flag {
            Some((Some(pos), Some(neg))) => (pos.clone(), neg.clone()),
            _ => match flag_style {
                FlagStyle::ValueNo | FlagStyle::Both => (key.to_string(), format!("no-{}", key)),
                FlagStyle::WithWithout => (format!("with-{}", key), format!("without-{}", key)),
            },
        };

        let pos_flag_lit = pos_flag;
        let neg_flag_lit = neg_flag;

        let render_body = if field.is_optional {
            let reference = &access.reference;
            quote! {
                if let Some(value) = #reference {
                    match #bool_mode_tokens {
                        ::kdl_config::BoolMode::ValueOnly => {
                            renderer.keyed_raw(#key, ::kdl_config::render_value(&::kdl_config::Value::Bool(*value)));
                        }
                        ::kdl_config::BoolMode::PresenceOnly => {
                            if *value {
                                renderer.flag(#pos_flag_lit);
                            }
                        }
                        ::kdl_config::BoolMode::PresenceAndValue => {
                            if *value {
                                renderer.flag(#pos_flag_lit);
                            } else {
                                renderer.flag(#neg_flag_lit);
                            }
                        }
                    }
                }
            }
        } else {
            let bool_value = &access.bool_value;
            quote! {
                match #bool_mode_tokens {
                    ::kdl_config::BoolMode::ValueOnly => {
                        renderer.keyed_raw(#key, ::kdl_config::render_value(&::kdl_config::Value::Bool(#bool_value)));
                    }
                    ::kdl_config::BoolMode::PresenceOnly => {
                        if #bool_value {
                            renderer.flag(#pos_flag_lit);
                        }
                    }
                    ::kdl_config::BoolMode::PresenceAndValue => {
                        if #bool_value {
                            renderer.flag(#pos_flag_lit);
                        } else {
                            renderer.flag(#neg_flag_lit);
                        }
                    }
                }
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_value_fields(
    fields: &[&FieldInfo],
    struct_attrs: &StructAttrs,
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let key = &field.kdl_key;
        let cond = render_condition(field, &access);

        let bool_mode = field.bool_mode.unwrap_or(
            struct_attrs
                .default_bool
                .unwrap_or(BoolMode::PresenceAndValue),
        );
        let bool_mode_tokens = bool_mode_tokens(bool_mode);

        let render_body = if field.is_vec || field.is_option_vec {
            let map_fn = if field.identifier {
                quote! {
                    |v| ::kdl_config::Value::from(::kdl_config::LenientIdentifier::new(v))
                }
            } else if let Some(from_ty) = &field.from_type {
                quote! { |v| ::kdl_config::Value::from(<#from_ty>::from(v)) }
            } else {
                quote! { ::kdl_config::Value::from }
            };
            if field.is_option_vec {
                let reference = &access.reference;
                quote! {
                    if let Some(values) = #reference {
                        if !values.is_empty() {
                            let rendered = ::kdl_config::render_value_node(#key, &values.iter().cloned().map(#map_fn).collect::<::std::vec::Vec<_>>());
                            value_nodes.push((#key.to_string(), idx, rendered));
                            idx += 1;
                        }
                    }
                }
            } else {
                let reference = &access.reference;
                quote! {
                    if !(#reference).is_empty() {
                        let rendered = ::kdl_config::render_value_node(#key, &(#reference).iter().cloned().map(#map_fn).collect::<::std::vec::Vec<_>>());
                        value_nodes.push((#key.to_string(), idx, rendered));
                        idx += 1;
                    }
                }
            }
        } else if field.is_bool {
            if field.is_optional {
                let reference = &access.reference;
                quote! {
                    if let Some(value) = #reference {
                        match #bool_mode_tokens {
                            ::kdl_config::BoolMode::PresenceOnly => {
                                if *value {
                                    let rendered = ::kdl_config::render_node_name(#key);
                                    value_nodes.push((#key.to_string(), idx, rendered));
                                    idx += 1;
                                }
                            }
                            _ => {
                                let rendered = ::kdl_config::render_value_node_scalar(#key, &::kdl_config::Value::Bool(*value));
                                value_nodes.push((#key.to_string(), idx, rendered));
                                idx += 1;
                            }
                        }
                    }
                }
            } else {
                let bool_value = &access.bool_value;
                quote! {
                    match #bool_mode_tokens {
                        ::kdl_config::BoolMode::PresenceOnly => {
                            if #bool_value {
                                let rendered = ::kdl_config::render_node_name(#key);
                                value_nodes.push((#key.to_string(), idx, rendered));
                                idx += 1;
                            }
                        }
                        _ => {
                            let rendered = ::kdl_config::render_value_node_scalar(#key, &::kdl_config::Value::Bool(#bool_value));
                            value_nodes.push((#key.to_string(), idx, rendered));
                            idx += 1;
                        }
                    }
                }
            }
        } else if field.is_optional {
            let reference = &access.reference;
            let val_expr = value_from_expr(field, quote! { value.clone() });
            quote! {
                if let Some(value) = #reference {
                    let rendered = ::kdl_config::render_value_node_scalar(#key, &#val_expr);
                    value_nodes.push((#key.to_string(), idx, rendered));
                    idx += 1;
                }
            }
        } else {
            let value = &access.value;
            let val_expr = value_from_expr(field, quote! { #value.clone() });
            quote! {
                let rendered = ::kdl_config::render_value_node_scalar(#key, &#val_expr);
                value_nodes.push((#key.to_string(), idx, rendered));
                idx += 1;
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_child_fields(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let key = &field.kdl_key;
        let cond = render_condition(field, &access);
        let tagged_child = field.tag_attr.is_some() || !field.hoist_attrs.is_empty();

        let render_body = if tagged_child {
            let tag_attr = field.tag_attr.as_ref().map(|value| quote! { #value });
            let hoist_attrs: Vec<TokenStream> = field
                .hoist_attrs
                .iter()
                .map(|value| quote! { #value })
                .collect();
            let hoist_render = hoist_attrs.iter().map(|attr| {
                quote! {
                    if child.has_attr(#attr) {
                        let values: ::std::vec::Vec<::kdl_config::Value> = child.attr_values(#attr).cloned().collect();
                        let key_repr = child.attr_repr(#attr).map(|repr| repr.to_string());
                        for value in values {
                            renderer.keyed_raw_with_repr(
                                #attr,
                                key_repr.as_deref(),
                                ::kdl_config::render_value(&value),
                            );
                        }
                        child = child.without_attr(#attr);
                    }
                }
            });
            let tag_render = if let Some(tag_attr) = tag_attr {
                quote! {
                    if child.has_attr(#tag_attr) {
                        let values: ::std::vec::Vec<::kdl_config::Value> = child.attr_values(#tag_attr).cloned().collect();
                        let key_repr = child.attr_repr(#tag_attr).map(|repr| repr.to_string());
                        for value in values {
                            renderer.keyed_raw_with_repr(
                                #tag_attr,
                                key_repr.as_deref(),
                                ::kdl_config::render_value(&value),
                            );
                        }
                        child = child.without_attr(#tag_attr);
                    }
                }
            } else {
                quote! {}
            };
            if field.is_optional {
                let reference = &access.reference;
                quote! {
                    if let Some(value) = #reference {
                        let mut child = ::kdl_config::KdlRender::render_node(value, #key);
                        #tag_render
                        #(#hoist_render)*
                        if !child.args().is_empty()
                            || !child.attrs().is_empty()
                            || !child.children().is_empty()
                        {
                            let rendered = ::kdl_config::render_node(&child);
                            child_nodes.push((#key.to_string(), idx, rendered));
                            idx += 1;
                        }
                    }
                }
            } else {
                let value = &access.value;
                quote! {
                    let mut child = ::kdl_config::KdlRender::render_node(&#value, #key);
                    #tag_render
                    #(#hoist_render)*
                    if !child.args().is_empty()
                        || !child.attrs().is_empty()
                        || !child.children().is_empty()
                    {
                        let rendered = ::kdl_config::render_node(&child);
                        child_nodes.push((#key.to_string(), idx, rendered));
                        idx += 1;
                    }
                }
            }
        } else if field.is_optional {
            let reference = &access.reference;
            quote! {
                if let Some(value) = #reference {
                    let rendered = ::kdl_config::to_kdl(value, #key);
                    child_nodes.push((#key.to_string(), idx, rendered));
                    idx += 1;
                }
            }
        } else {
            let reference = &access.reference;
            quote! {
                let rendered = ::kdl_config::to_kdl(#reference, #key);
                child_nodes.push((#key.to_string(), idx, rendered));
                idx += 1;
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_children_fields(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let key = &field.kdl_key;
        let cond = render_condition(field, &access);

        let render_body = if field.is_option_vec {
            let reference = &access.reference;
            quote! {
                if let Some(values) = #reference {
                    for child in values {
                        let rendered = ::kdl_config::to_kdl(child, #key);
                        child_nodes.push((#key.to_string(), idx, rendered));
                        idx += 1;
                    }
                }
            }
        } else {
            let reference = &access.reference;
            quote! {
                for child in #reference {
                    let rendered = ::kdl_config::to_kdl(child, #key);
                    child_nodes.push((#key.to_string(), idx, rendered));
                    idx += 1;
                }
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_registry_fields(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let container = field
            .collection
            .as_ref()
            .and_then(|spec| match &spec.mode {
                CollectionMode::Registry { container } => Some(container.clone()),
                _ => None,
            })
            .unwrap_or_else(|| field.kdl_key.clone());
        let cond = render_condition(field, &access);
        let reference = &access.reference;
        let registry_vec = crate::attrs::extract_registry_vec_value(&field.ty);

        if let Some((_val_ty, is_option_vec)) = registry_vec {
            if is_option_vec {
                items.push(quote! {
                    if #cond {
                        if let Some(entries) = #reference {
                            for (name, value) in entries {
                                let mut rendered = ::kdl_config::to_kdl(value, #container);
                                let key_rendered = ::kdl_config::render_value(
                                    &::kdl_config::Value::from((*name).clone()),
                                );
                                rendered = ::kdl_config::insert_arg(&rendered, &key_rendered);
                                child_nodes.push((#container.to_string(), idx, rendered));
                                idx += 1;
                            }
                        }
                    }
                });
            } else {
                items.push(quote! {
                    if #cond {
                        for (name, value) in #reference {
                            let mut rendered = ::kdl_config::to_kdl(value, #container);
                            let key_rendered = ::kdl_config::render_value(
                                &::kdl_config::Value::from((*name).clone()),
                            );
                            rendered = ::kdl_config::insert_arg(&rendered, &key_rendered);
                            child_nodes.push((#container.to_string(), idx, rendered));
                            idx += 1;
                        }
                    }
                });
            }
        } else {
            items.push(quote! {
                if #cond {
                    let mut entries = (#reference)
                        .iter()
                        .map(|(name, value)| {
                            let rendered = ::kdl_config::render_value(
                                &::kdl_config::Value::from((*name).clone()),
                            );
                            (rendered, value)
                        })
                        .collect::<::std::vec::Vec<_>>();
                    entries.sort_by(|a, b| a.0.cmp(&b.0));
                    for (key_rendered, value) in entries {
                        let mut rendered = ::kdl_config::to_kdl(value, #container);
                        rendered = ::kdl_config::insert_arg(&rendered, &key_rendered);
                        child_nodes.push((#container.to_string(), idx, rendered));
                        idx += 1;
                    }
                }
            });
        }
    }
    quote! { #(#items)* }
}

fn render_children_map_fields(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let cond = render_condition(field, &access);
        let reference = &access.reference;
        let map_node = field.map_node.clone();
        let map_kind = field.children_map_kind.expect("children_map field kind");

        match (map_node, map_kind) {
            (Some(map_node), crate::attrs::ChildrenMapKind::HashMap) => {
                items.push(quote! {
                    if #cond {
                        let mut entries: ::std::vec::Vec<(String, &_, &_)> = (#reference)
                            .iter()
                            .map(|(name, value)| {
                                let rendered = ::kdl_config::render_value(
                                    &::kdl_config::Value::from((*name).clone()),
                                );
                                (rendered, name, value)
                            })
                            .collect();
                        entries.sort_by(|a, b| a.0.cmp(&b.0));
                        for (rendered_key, _name, value) in entries {
                            let mut rendered = ::kdl_config::to_kdl(value, #map_node);
                            rendered = ::kdl_config::insert_arg(&rendered, &rendered_key);
                            child_nodes.push((#map_node.to_string(), idx, rendered));
                            idx += 1;
                        }
                    }
                });
            }
            (Some(map_node), crate::attrs::ChildrenMapKind::BTreeMap) => {
                items.push(quote! {
                    if #cond {
                        for (name, value) in #reference {
                            let rendered_key = ::kdl_config::render_value(
                                &::kdl_config::Value::from((*name).clone()),
                            );
                            let mut rendered = ::kdl_config::to_kdl(value, #map_node);
                            rendered = ::kdl_config::insert_arg(&rendered, &rendered_key);
                            child_nodes.push((#map_node.to_string(), idx, rendered));
                            idx += 1;
                        }
                    }
                });
            }
            (Some(map_node), crate::attrs::ChildrenMapKind::Vec) => {
                items.push(quote! {
                    if #cond {
                        for (name, value) in #reference {
                            let rendered_key = ::kdl_config::render_value(
                                &::kdl_config::Value::from((*name).clone()),
                            );
                            let mut rendered = ::kdl_config::to_kdl(value, #map_node);
                            rendered = ::kdl_config::insert_arg(&rendered, &rendered_key);
                            child_nodes.push((#map_node.to_string(), idx, rendered));
                            idx += 1;
                        }
                    }
                });
            }
            (Some(map_node), crate::attrs::ChildrenMapKind::OptionVec) => {
                items.push(quote! {
                    if #cond {
                        if let Some(entries) = #reference {
                            for (name, value) in entries {
                                let rendered_key = ::kdl_config::render_value(
                                    &::kdl_config::Value::from((*name).clone()),
                                );
                                let mut rendered = ::kdl_config::to_kdl(value, #map_node);
                                rendered = ::kdl_config::insert_arg(&rendered, &rendered_key);
                                child_nodes.push((#map_node.to_string(), idx, rendered));
                                idx += 1;
                            }
                        }
                    }
                });
            }
            (None, crate::attrs::ChildrenMapKind::HashMap) => {
                items.push(quote! {
                    if #cond {
                        let mut entries: ::std::vec::Vec<(String, &_, &_)> = (#reference)
                            .iter()
                            .map(|(name, value)| (name.to_string(), name, value))
                            .collect();
                        entries.sort_by(|a, b| a.0.cmp(&b.0));
                        for (rendered_key, _name, value) in entries {
                            let rendered = ::kdl_config::to_kdl(value, &rendered_key);
                            child_nodes.push((rendered_key, idx, rendered));
                            idx += 1;
                        }
                    }
                });
            }
            (None, crate::attrs::ChildrenMapKind::BTreeMap) => {
                items.push(quote! {
                    if #cond {
                        for (name, value) in #reference {
                            let rendered_key = name.to_string();
                            let rendered = ::kdl_config::to_kdl(value, &rendered_key);
                            child_nodes.push((rendered_key, idx, rendered));
                            idx += 1;
                        }
                    }
                });
            }
            (None, crate::attrs::ChildrenMapKind::Vec) => {
                items.push(quote! {
                    if #cond {
                        for (name, value) in #reference {
                            let rendered_key = name.to_string();
                            let rendered = ::kdl_config::to_kdl(value, &rendered_key);
                            child_nodes.push((rendered_key, idx, rendered));
                            idx += 1;
                        }
                    }
                });
            }
            (None, crate::attrs::ChildrenMapKind::OptionVec) => {
                items.push(quote! {
                    if #cond {
                        if let Some(entries) = #reference {
                            for (name, value) in entries {
                                let rendered_key = name.to_string();
                                let rendered = ::kdl_config::to_kdl(value, &rendered_key);
                                child_nodes.push((rendered_key, idx, rendered));
                                idx += 1;
                            }
                        }
                    }
                });
            }
        }
    }
    quote! { #(#items)* }
}

fn render_flatten_fields(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let key = &field.kdl_key;
        let cond = render_condition(field, &access);
        let render_body = if field.is_optional {
            let reference = &access.reference;
            quote! {
                if let Some(value) = #reference {
                    let flattened = ::kdl_config::render_flatten(value, #key);
                    let pos_offset = renderer.next_positional_index();
                    for (offset, arg) in flattened.args().iter().enumerate() {
                        let idx = pos_offset + offset;
                        if let Some(repr) = flattened.arg_repr(offset) {
                            renderer.positional_raw(idx, repr.to_string());
                        } else {
                            renderer.positional(idx, arg);
                        }
                    }
                    for (attr_key, value) in flattened.ordered_attrs() {
                        let key_repr = flattened.attr_repr(attr_key);
                        let rendered = ::kdl_config::render_value(value);
                        renderer.keyed_raw_with_repr(attr_key, key_repr, rendered);
                    }
                    for child in flattened.children() {
                        let rendered = ::kdl_config::render_node(child);
                        child_nodes.push((child.name.to_string(), idx, rendered));
                        idx += 1;
                    }
                }
            }
        } else {
            let reference = &access.reference;
            quote! {
                let flattened = ::kdl_config::render_flatten(#reference, #key);
                let pos_offset = renderer.next_positional_index();
                for (offset, arg) in flattened.args().iter().enumerate() {
                    let idx = pos_offset + offset;
                    if let Some(repr) = flattened.arg_repr(offset) {
                        renderer.positional_raw(idx, repr.to_string());
                    } else {
                        renderer.positional(idx, arg);
                    }
                }
                for (attr_key, value) in flattened.ordered_attrs() {
                    let key_repr = flattened.attr_repr(attr_key);
                    let rendered = ::kdl_config::render_value(value);
                    renderer.keyed_raw_with_repr(attr_key, key_repr, rendered);
                }
                for child in flattened.children() {
                    let rendered = ::kdl_config::render_node(child);
                    child_nodes.push((child.name.to_string(), idx, rendered));
                    idx += 1;
                }
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_positional_fields_node(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let cond = render_condition(field, &access);
        let index = field.placement.positional.expect("positional index");

        let render_body = if field.is_optional {
            let reference = &access.reference;
            let val_expr = value_from_expr(field, quote! { value.clone() });
            quote! {
                if let Some(value) = #reference {
                    positional_args.push((#index, #val_expr, None));
                }
            }
        } else {
            let value = &access.value;
            let val_expr = value_from_expr(field, quote! { #value.clone() });
            quote! {
                positional_args.push((#index, #val_expr, None));
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_positional_list_fields_node(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let cond = render_condition(field, &access);
        let val_expr = value_from_expr(field, quote! { value.clone() });

        let render_body = if field.is_option_vec {
            let reference = &access.reference;
            quote! {
                if let Some(values) = #reference {
                    for (idx, value) in values.iter().enumerate() {
                        positional_args.push((idx, #val_expr, None));
                    }
                }
            }
        } else {
            let reference = &access.reference;
            quote! {
                for (idx, value) in (#reference).iter().enumerate() {
                    positional_args.push((idx, #val_expr, None));
                }
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_keyed_fields_node(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let key = &field.kdl_key;
        let cond = render_condition(field, &access);
        let val_expr = value_from_expr(field, quote! { value.clone() });

        let render_body = if field.is_vec || field.is_option_vec {
            if field.is_option_vec {
                let reference = &access.reference;
                quote! {
                    if let Some(values) = #reference {
                        for value in values {
                            node.set_attr(#key, #val_expr);
                        }
                    }
                }
            } else {
                let reference = &access.reference;
                quote! {
                    for value in #reference {
                        node.set_attr(#key, #val_expr);
                    }
                }
            }
        } else if field.is_optional {
            let reference = &access.reference;
            quote! {
                if let Some(value) = #reference {
                    node.set_attr(#key, #val_expr);
                }
            }
        } else {
            let value = &access.value;
            let owned_val_expr = value_from_expr(field, quote! { #value.clone() });
            quote! {
                node.set_attr(#key, #owned_val_expr);
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_flag_fields_node(
    fields: &[&FieldInfo],
    struct_attrs: &StructAttrs,
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let key = &field.kdl_key;
        let cond = render_condition(field, &access);

        let bool_mode = field.bool_mode.unwrap_or(
            struct_attrs
                .default_bool
                .unwrap_or(BoolMode::PresenceAndValue),
        );
        let bool_mode_tokens = bool_mode_tokens(bool_mode);
        let flag_style = field
            .flag_style
            .unwrap_or(struct_attrs.default_flag_style.unwrap_or(FlagStyle::Both));

        let (pos_flag, neg_flag) = match &field.placement.flag {
            Some((Some(pos), Some(neg))) => (pos.clone(), neg.clone()),
            _ => match flag_style {
                FlagStyle::ValueNo | FlagStyle::Both => (key.to_string(), format!("no-{}", key)),
                FlagStyle::WithWithout => (format!("with-{}", key), format!("without-{}", key)),
            },
        };

        let pos_flag_lit = pos_flag;
        let neg_flag_lit = neg_flag;

        let render_body = if field.is_optional {
            let reference = &access.reference;
            quote! {
                if let Some(value) = #reference {
                    match #bool_mode_tokens {
                        ::kdl_config::BoolMode::ValueOnly => {
                            node.set_attr(#key, ::kdl_config::Value::Bool(*value));
                        }
                        ::kdl_config::BoolMode::PresenceOnly => {
                            if *value {
                                flag_args.push(#pos_flag_lit.to_string());
                            }
                        }
                        ::kdl_config::BoolMode::PresenceAndValue => {
                            if *value {
                                flag_args.push(#pos_flag_lit.to_string());
                            } else {
                                flag_args.push(#neg_flag_lit.to_string());
                            }
                        }
                    }
                }
            }
        } else {
            let bool_value = &access.bool_value;
            quote! {
                match #bool_mode_tokens {
                    ::kdl_config::BoolMode::ValueOnly => {
                        node.set_attr(#key, ::kdl_config::Value::Bool(#bool_value));
                    }
                    ::kdl_config::BoolMode::PresenceOnly => {
                        if #bool_value {
                            flag_args.push(#pos_flag_lit.to_string());
                        }
                    }
                    ::kdl_config::BoolMode::PresenceAndValue => {
                        if #bool_value {
                            flag_args.push(#pos_flag_lit.to_string());
                        } else {
                            flag_args.push(#neg_flag_lit.to_string());
                        }
                    }
                }
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_value_fields_node(
    fields: &[&FieldInfo],
    struct_attrs: &StructAttrs,
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let key = &field.kdl_key;
        let cond = render_condition(field, &access);

        let bool_mode = field.bool_mode.unwrap_or(
            struct_attrs
                .default_bool
                .unwrap_or(BoolMode::PresenceAndValue),
        );
        let bool_mode_tokens = bool_mode_tokens(bool_mode);

        let render_body = if field.is_vec || field.is_option_vec {
            let map_fn = if field.identifier {
                quote! {
                    |v| ::kdl_config::Value::from(::kdl_config::LenientIdentifier::new(v))
                }
            } else if let Some(from_ty) = &field.from_type {
                quote! { |v| ::kdl_config::Value::from(<#from_ty>::from(v)) }
            } else {
                quote! { ::kdl_config::Value::from }
            };
            if field.is_option_vec {
                let reference = &access.reference;
                quote! {
                    if let Some(values) = #reference {
                        if !values.is_empty() {
                            let node_values = values.iter().cloned().map(#map_fn).collect::<::std::vec::Vec<_>>();
                            let node = ::kdl_config::value_node(#key, &node_values);
                            value_nodes.push((#key.to_string(), idx, node));
                            idx += 1;
                        }
                    }
                }
            } else {
                let reference = &access.reference;
                quote! {
                    if !(#reference).is_empty() {
                        let node_values = (#reference).iter().cloned().map(#map_fn).collect::<::std::vec::Vec<_>>();
                        let node = ::kdl_config::value_node(#key, &node_values);
                        value_nodes.push((#key.to_string(), idx, node));
                        idx += 1;
                    }
                }
            }
        } else if field.is_bool {
            if field.is_optional {
                let reference = &access.reference;
                quote! {
                    if let Some(value) = #reference {
                        match #bool_mode_tokens {
                            ::kdl_config::BoolMode::PresenceOnly => {
                                if *value {
                                    let node = ::kdl_config::Node::named(#key);
                                    value_nodes.push((#key.to_string(), idx, node));
                                    idx += 1;
                                }
                            }
                            _ => {
                                let node = ::kdl_config::value_node(#key, &[::kdl_config::Value::Bool(*value)]);
                                value_nodes.push((#key.to_string(), idx, node));
                                idx += 1;
                            }
                        }
                    }
                }
            } else {
                let bool_value = &access.bool_value;
                quote! {
                    match #bool_mode_tokens {
                        ::kdl_config::BoolMode::PresenceOnly => {
                            if #bool_value {
                                let node = ::kdl_config::Node::named(#key);
                                value_nodes.push((#key.to_string(), idx, node));
                                idx += 1;
                            }
                        }
                        _ => {
                            let node = ::kdl_config::value_node(#key, &[::kdl_config::Value::Bool(#bool_value)]);
                            value_nodes.push((#key.to_string(), idx, node));
                            idx += 1;
                        }
                    }
                }
            }
        } else if field.is_optional {
            let reference = &access.reference;
            let val_expr = value_from_expr(field, quote! { value.clone() });
            quote! {
                if let Some(value) = #reference {
                    let node = ::kdl_config::value_node(#key, &[#val_expr]);
                    value_nodes.push((#key.to_string(), idx, node));
                    idx += 1;
                }
            }
        } else {
            let value = &access.value;
            let val_expr = value_from_expr(field, quote! { #value.clone() });
            quote! {
                let node = ::kdl_config::value_node(#key, &[#val_expr]);
                value_nodes.push((#key.to_string(), idx, node));
                idx += 1;
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_child_fields_node(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let key = &field.kdl_key;
        let cond = render_condition(field, &access);
        let tagged_child = field.tag_attr.is_some() || !field.hoist_attrs.is_empty();

        let render_body = if tagged_child {
            let tag_attr = field.tag_attr.as_ref().map(|value| quote! { #value });
            let hoist_attrs: Vec<TokenStream> = field
                .hoist_attrs
                .iter()
                .map(|value| quote! { #value })
                .collect();
            let hoist_render = hoist_attrs.iter().map(|attr| {
                quote! {
                    if child.has_attr(#attr) {
                        let values: ::std::vec::Vec<::kdl_config::Value> = child.attr_values(#attr).cloned().collect();
                        if let Some(key_repr) = child.attr_repr(#attr).map(|repr| repr.to_string()) {
                            node.set_attr_repr(#attr, key_repr);
                        }
                        for value in values {
                            node.set_attr(#attr, value);
                        }
                        child = child.without_attr(#attr);
                    }
                }
            });
            let tag_render = if let Some(tag_attr) = tag_attr {
                quote! {
                    if child.has_attr(#tag_attr) {
                        let values: ::std::vec::Vec<::kdl_config::Value> = child.attr_values(#tag_attr).cloned().collect();
                        if let Some(key_repr) = child.attr_repr(#tag_attr).map(|repr| repr.to_string()) {
                            node.set_attr_repr(#tag_attr, key_repr);
                        }
                        for value in values {
                            node.set_attr(#tag_attr, value);
                        }
                        child = child.without_attr(#tag_attr);
                    }
                }
            } else {
                quote! {}
            };
            if field.is_optional {
                let reference = &access.reference;
                quote! {
                    if let Some(value) = #reference {
                        let mut child = ::kdl_config::KdlRender::render_node(value, #key);
                        #tag_render
                        #(#hoist_render)*
                        if !child.args().is_empty()
                            || !child.attrs().is_empty()
                            || !child.children().is_empty()
                        {
                            child_nodes.push((#key.to_string(), idx, child));
                            idx += 1;
                        }
                    }
                }
            } else {
                let value = &access.value;
                quote! {
                    let mut child = ::kdl_config::KdlRender::render_node(&#value, #key);
                    #tag_render
                    #(#hoist_render)*
                    if !child.args().is_empty()
                        || !child.attrs().is_empty()
                        || !child.children().is_empty()
                    {
                        child_nodes.push((#key.to_string(), idx, child));
                        idx += 1;
                    }
                }
            }
        } else if field.is_optional {
            let reference = &access.reference;
            quote! {
                if let Some(value) = #reference {
                    let node = ::kdl_config::KdlRender::render_node(value, #key);
                    child_nodes.push((#key.to_string(), idx, node));
                    idx += 1;
                }
            }
        } else {
            let value = &access.value;
            quote! {
                let node = ::kdl_config::KdlRender::render_node(&#value, #key);
                child_nodes.push((#key.to_string(), idx, node));
                idx += 1;
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_children_fields_node(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let key = &field.kdl_key;
        let cond = render_condition(field, &access);

        let render_body = if field.is_option_vec {
            let reference = &access.reference;
            quote! {
                if let Some(values) = #reference {
                    for child in values {
                        let node = ::kdl_config::KdlRender::render_node(child, #key);
                        child_nodes.push((#key.to_string(), idx, node));
                        idx += 1;
                    }
                }
            }
        } else {
            let reference = &access.reference;
            quote! {
                for child in #reference {
                    let node = ::kdl_config::KdlRender::render_node(child, #key);
                    child_nodes.push((#key.to_string(), idx, node));
                    idx += 1;
                }
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn render_registry_fields_node(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let container = field
            .collection
            .as_ref()
            .and_then(|spec| match &spec.mode {
                CollectionMode::Registry { container } => Some(container.clone()),
                _ => None,
            })
            .unwrap_or_else(|| field.kdl_key.clone());
        let cond = render_condition(field, &access);
        let reference = &access.reference;
        let registry_vec = crate::attrs::extract_registry_vec_value(&field.ty);

        if let Some((_val_ty, is_option_vec)) = registry_vec {
            if is_option_vec {
                items.push(quote! {
                    if #cond {
                        if let Some(entries) = #reference {
                            for (name, value) in entries {
                                let mut child = value.render_node(#container);
                                let key_value = ::kdl_config::Value::from((*name).clone());
                                let key_repr = ::kdl_config::render_value(&key_value);
                                child.insert_arg_with_repr(0, key_value, Some(key_repr));
                                child_nodes.push((#container.to_string(), idx, child));
                                idx += 1;
                            }
                        }
                    }
                });
            } else {
                items.push(quote! {
                    if #cond {
                        for (name, value) in #reference {
                            let mut child = value.render_node(#container);
                            let key_value = ::kdl_config::Value::from((*name).clone());
                            let key_repr = ::kdl_config::render_value(&key_value);
                            child.insert_arg_with_repr(0, key_value, Some(key_repr));
                            child_nodes.push((#container.to_string(), idx, child));
                            idx += 1;
                        }
                    }
                });
            }
        } else {
            items.push(quote! {
                if #cond {
                    let mut entries = (#reference)
                        .iter()
                        .map(|(name, value)| {
                            let key_value = ::kdl_config::Value::from((*name).clone());
                            let key_repr = ::kdl_config::render_value(&key_value);
                            (key_repr, key_value, value)
                        })
                        .collect::<::std::vec::Vec<_>>();
                    entries.sort_by(|a, b| a.0.cmp(&b.0));
                    for (key_repr, key_value, value) in entries {
                        let mut child = value.render_node(#container);
                        child.insert_arg_with_repr(0, key_value, Some(key_repr));
                        child_nodes.push((#container.to_string(), idx, child));
                        idx += 1;
                    }
                }
            });
        }
    }
    quote! { #(#items)* }
}

fn render_children_map_fields_node(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let cond = render_condition(field, &access);
        let reference = &access.reference;
        let map_node = field.map_node.clone();
        let map_kind = field.children_map_kind.expect("children_map field kind");

        match (map_node, map_kind) {
            (Some(map_node), crate::attrs::ChildrenMapKind::HashMap) => {
                items.push(quote! {
                    if #cond {
                        let mut entries: ::std::vec::Vec<(String, &_, &_)> = (#reference)
                            .iter()
                            .map(|(name, value)| {
                                let rendered = ::kdl_config::render_value(
                                    &::kdl_config::Value::from((*name).clone()),
                                );
                                (rendered, name, value)
                            })
                            .collect();
                        entries.sort_by(|a, b| a.0.cmp(&b.0));
                        for (rendered_key, name, value) in entries {
                            let mut child = value.render_node(#map_node);
                            child.insert_arg_with_repr(
                                0,
                                ::kdl_config::Value::from((*name).clone()),
                                Some(rendered_key),
                            );
                            child_nodes.push((#map_node.to_string(), idx, child));
                            idx += 1;
                        }
                    }
                });
            }
            (Some(map_node), crate::attrs::ChildrenMapKind::BTreeMap) => {
                items.push(quote! {
                    if #cond {
                        for (name, value) in #reference {
                            let rendered_key = ::kdl_config::render_value(
                                &::kdl_config::Value::from((*name).clone()),
                            );
                            let mut child = value.render_node(#map_node);
                            child.insert_arg_with_repr(
                                0,
                                ::kdl_config::Value::from((*name).clone()),
                                Some(rendered_key),
                            );
                            child_nodes.push((#map_node.to_string(), idx, child));
                            idx += 1;
                        }
                    }
                });
            }
            (Some(map_node), crate::attrs::ChildrenMapKind::Vec) => {
                items.push(quote! {
                    if #cond {
                        for (name, value) in #reference {
                            let rendered_key = ::kdl_config::render_value(
                                &::kdl_config::Value::from((*name).clone()),
                            );
                            let mut child = value.render_node(#map_node);
                            child.insert_arg_with_repr(
                                0,
                                ::kdl_config::Value::from((*name).clone()),
                                Some(rendered_key),
                            );
                            child_nodes.push((#map_node.to_string(), idx, child));
                            idx += 1;
                        }
                    }
                });
            }
            (Some(map_node), crate::attrs::ChildrenMapKind::OptionVec) => {
                items.push(quote! {
                    if #cond {
                        if let Some(entries) = #reference {
                            for (name, value) in entries {
                                let rendered_key = ::kdl_config::render_value(
                                    &::kdl_config::Value::from((*name).clone()),
                                );
                                let mut child = value.render_node(#map_node);
                                child.insert_arg_with_repr(
                                    0,
                                    ::kdl_config::Value::from((*name).clone()),
                                    Some(rendered_key),
                                );
                                child_nodes.push((#map_node.to_string(), idx, child));
                                idx += 1;
                            }
                        }
                    }
                });
            }
            (None, crate::attrs::ChildrenMapKind::HashMap) => {
                items.push(quote! {
                    if #cond {
                        let mut entries: ::std::vec::Vec<(String, &_, &_)> = (#reference)
                            .iter()
                            .map(|(name, value)| (name.to_string(), name, value))
                            .collect();
                        entries.sort_by(|a, b| a.0.cmp(&b.0));
                        for (rendered_key, _name, value) in entries {
                            let child = value.render_node(&rendered_key);
                            child_nodes.push((rendered_key, idx, child));
                            idx += 1;
                        }
                    }
                });
            }
            (None, crate::attrs::ChildrenMapKind::BTreeMap) => {
                items.push(quote! {
                    if #cond {
                        for (name, value) in #reference {
                            let rendered_key = name.to_string();
                            let child = value.render_node(&rendered_key);
                            child_nodes.push((rendered_key, idx, child));
                            idx += 1;
                        }
                    }
                });
            }
            (None, crate::attrs::ChildrenMapKind::Vec) => {
                items.push(quote! {
                    if #cond {
                        for (name, value) in #reference {
                            let rendered_key = name.to_string();
                            let child = value.render_node(&rendered_key);
                            child_nodes.push((rendered_key, idx, child));
                            idx += 1;
                        }
                    }
                });
            }
            (None, crate::attrs::ChildrenMapKind::OptionVec) => {
                items.push(quote! {
                    if #cond {
                        if let Some(entries) = #reference {
                            for (name, value) in entries {
                                let rendered_key = name.to_string();
                                let child = value.render_node(&rendered_key);
                                child_nodes.push((rendered_key, idx, child));
                                idx += 1;
                            }
                        }
                    }
                });
            }
        }
    }
    quote! { #(#items)* }
}

fn render_flatten_fields_node(
    fields: &[&FieldInfo],
    accessor: fn(&FieldInfo) -> FieldAccessor,
) -> TokenStream {
    let mut items = Vec::new();
    for field in fields {
        let access = accessor(field);
        let key = &field.kdl_key;
        let cond = render_condition(field, &access);
        let render_body = if field.is_optional {
            let reference = &access.reference;
            quote! {
                if let Some(value) = #reference {
                    let flattened = ::kdl_config::render_flatten(value, #key);
                    let pos_offset = positional_args
                        .iter()
                        .map(|(idx, _, _)| *idx)
                        .max()
                        .map(|idx| idx + 1)
                        .unwrap_or(0);
                    for (offset, arg) in flattened.args().iter().enumerate() {
                        let idx = pos_offset + offset;
                        let repr = flattened.arg_repr(offset).map(|repr| repr.to_string());
                        positional_args.push((idx, arg.clone(), repr));
                    }
                    for (attr_key, value) in flattened.ordered_attrs() {
                        let key_repr = flattened.attr_repr(attr_key).map(|repr| repr.to_string());
                        if let Some(key_repr) = key_repr {
                            node.set_attr_repr(attr_key, key_repr);
                        }
                        node.set_attr(attr_key, value.clone());
                    }
                    for child in flattened.children() {
                        child_nodes.push((child.name.to_string(), idx, child.clone()));
                        idx += 1;
                    }
                }
            }
        } else {
            let reference = &access.reference;
            quote! {
                let flattened = ::kdl_config::render_flatten(#reference, #key);
                let pos_offset = positional_args
                    .iter()
                    .map(|(idx, _, _)| *idx)
                    .max()
                    .map(|idx| idx + 1)
                    .unwrap_or(0);
                for (offset, arg) in flattened.args().iter().enumerate() {
                    let idx = pos_offset + offset;
                    let repr = flattened.arg_repr(offset).map(|repr| repr.to_string());
                    positional_args.push((idx, arg.clone(), repr));
                }
                for (attr_key, value) in flattened.ordered_attrs() {
                    let key_repr = flattened.attr_repr(attr_key).map(|repr| repr.to_string());
                    if let Some(key_repr) = key_repr {
                        node.set_attr_repr(attr_key, key_repr);
                    }
                    node.set_attr(attr_key, value.clone());
                }
                for child in flattened.children() {
                    child_nodes.push((child.name.to_string(), idx, child.clone()));
                    idx += 1;
                }
            }
        };

        items.push(quote! {
            if #cond {
                #render_body
            }
        });
    }
    quote! { #(#items)* }
}

fn bool_mode_tokens(mode: BoolMode) -> TokenStream {
    match mode {
        BoolMode::PresenceAndValue => quote! { ::kdl_config::BoolMode::PresenceAndValue },
        BoolMode::ValueOnly => quote! { ::kdl_config::BoolMode::ValueOnly },
        BoolMode::PresenceOnly => quote! { ::kdl_config::BoolMode::PresenceOnly },
    }
}
