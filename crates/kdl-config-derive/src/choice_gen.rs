use proc_macro2::TokenStream;
use quote::quote;
use syn::spanned::Spanned;
use syn::{Attribute, Data, DeriveInput, Fields, Type};

use crate::attrs::{RenameStrategy, serde_rename_all_from_attrs, serde_rename_from_attrs};

#[derive(Debug, Default)]
struct ChoiceEnumAttrs {
    rename_all: RenameStrategy,
    rename_all_explicit: bool,
    fragments: Option<bool>,
}

#[derive(Debug, Default)]
struct ChoiceVariantAttrs {
    name: Option<String>,
    fallback: bool,
}

enum VariantKind {
    Newtype(Box<syn::Type>),
    Unit,
    Fallback(FallbackStorage),
}

enum FallbackStorage {
    Direct,
    Boxed,
}

struct ChoiceVariantInfo {
    ident: syn::Ident,
    kdl_name: String,
    kind: VariantKind,
}

pub fn generate_kdl_choice_impl(
    input: &DeriveInput,
    include_schema: bool,
) -> syn::Result<TokenStream> {
    let enum_name = &input.ident;
    let enum_name_str = enum_name.to_string();
    let lifetime = input.generics.lifetimes().next().map(|l| &l.lifetime);
    let (impl_generics, ty_generics) = match lifetime {
        Some(lt) => (quote! { <#lt> }, quote! { <#lt> }),
        None => (quote! {}, quote! {}),
    };

    let data_enum = match &input.data {
        Data::Enum(e) => e,
        _ => {
            return Err(syn::Error::new_spanned(
                input,
                "KdlChoice only supports enums",
            ));
        }
    };

    let enum_attrs = parse_choice_enum_attrs(&input.attrs)?;
    let expand_fragments = enum_attrs.fragments.unwrap_or(true);

    let mut variants: Vec<ChoiceVariantInfo> = Vec::new();
    let mut has_fallback = false;

    for variant in &data_enum.variants {
        let variant_attrs = parse_choice_variant_attrs(variant)?;
        if variant_attrs.fallback && has_fallback {
            return Err(syn::Error::new_spanned(
                variant,
                "KdlChoice supports at most one #[kdl(fallback)] variant",
            ));
        }
        if variant_attrs.fallback && variant_attrs.name.is_some() {
            return Err(syn::Error::new_spanned(
                variant,
                "a KdlChoice fallback variant cannot specify name or rename",
            ));
        }

        let kdl_name = variant_attrs
            .name
            .unwrap_or_else(|| enum_attrs.rename_all.apply(&variant.ident.to_string()));

        let kind = if variant_attrs.fallback {
            match &variant.fields {
                Fields::Unnamed(fields)
                    if fields.unnamed.len() == 1
                        && fallback_storage(&fields.unnamed.first().unwrap().ty).is_some() =>
                {
                    has_fallback = true;
                    VariantKind::Fallback(
                        fallback_storage(&fields.unnamed.first().unwrap().ty)
                            .expect("fallback storage was checked"),
                    )
                }
                _ => {
                    return Err(syn::Error::new_spanned(
                        variant,
                        "a KdlChoice fallback variant must contain KdlNode or Box<KdlNode>",
                    ));
                }
            }
        } else {
            match &variant.fields {
                Fields::Unnamed(fields) if fields.unnamed.len() == 1 => {
                    VariantKind::Newtype(Box::new(fields.unnamed.first().unwrap().ty.clone()))
                }
                Fields::Unit => VariantKind::Unit,
                _ => {
                    return Err(syn::Error::new_spanned(
                        variant,
                        "KdlChoice variants must be newtype (single unnamed field) or unit",
                    ));
                }
            }
        };

        variants.push(ChoiceVariantInfo {
            ident: variant.ident.clone(),
            kdl_name,
            kind,
        });
    }

    let valid_variant_names: Vec<&str> = variants
        .iter()
        .filter(|variant| !matches!(&variant.kind, VariantKind::Fallback(_)))
        .map(|variant| variant.kdl_name.as_str())
        .collect();
    let fallback_parse = variants
        .iter()
        .find(|variant| matches!(&variant.kind, VariantKind::Fallback(_)))
        .map(|variant| {
            let ident = &variant.ident;
            let node = match &variant.kind {
                VariantKind::Fallback(FallbackStorage::Direct) => quote! { node.clone() },
                VariantKind::Fallback(FallbackStorage::Boxed) => {
                    quote! { ::std::boxed::Box::new(node.clone()) }
                }
                _ => unreachable!("filtered to fallback variants"),
            };
            quote! {
                return Ok(Self::#ident(#node));
            }
        })
        .unwrap_or_else(|| quote! {});

    let lazy_parse_arms: Vec<TokenStream> = variants
        .iter()
        .filter_map(|variant| {
            let ident = &variant.ident;
            let kdl_name = &variant.kdl_name;
            match &variant.kind {
                VariantKind::Newtype(ty) => Some(quote! {
                    #kdl_name => {
                        let payload_ctx = ctx.with_any_name();
                        let inner = <#ty as ::kdl_config::KdlDecode>::decode_kdl_lazy(node, &payload_ctx)?;
                        return Ok(Self::#ident(inner));
                    }
                }),
                VariantKind::Unit => Some(quote! {
                    #kdl_name => {
                        if !node.entries().is_empty() || node.iter_children().next().is_some() {
                            return Err(::kdl_config::KdlConfigError::custom(
                                #enum_name_str,
                                format!("choice '{}' does not accept values", #kdl_name),
                            ));
                        }
                        return Ok(Self::#ident);
                    }
                }),
                VariantKind::Fallback(_) => None,
            }
        })
        .collect();

    let fast_parse_arms: Vec<TokenStream> = variants
        .iter()
        .filter_map(|variant| {
            let ident = &variant.ident;
            let kdl_name = &variant.kdl_name;
            match &variant.kind {
                VariantKind::Newtype(ty) => Some(quote! {
                    #kdl_name => {
                        let payload_ctx = ctx.with_any_name();
                        let inner = <#ty as ::kdl_config::KdlDecode>::decode_fast(node, &payload_ctx)?;
                        return Ok(Self::#ident(inner));
                    }
                }),
                VariantKind::Unit => Some(quote! {
                    #kdl_name => {
                        if !node.entries().is_empty() || node.has_children() {
                            return Err(::kdl_config::KdlConfigError::custom(
                                #enum_name_str,
                                format!("choice '{}' does not accept values", #kdl_name),
                            ));
                        }
                        return Ok(Self::#ident);
                    }
                }),
                VariantKind::Fallback(_) => None,
            }
        })
        .collect();
    let fast_fallback_parse = variants
        .iter()
        .find(|variant| matches!(&variant.kind, VariantKind::Fallback(_)))
        .map(|variant| {
            let ident = &variant.ident;
            let node_expr = match &variant.kind {
                VariantKind::Fallback(FallbackStorage::Direct) => quote! { node.to_kdl_node() },
                VariantKind::Fallback(FallbackStorage::Boxed) => {
                    quote! { ::std::boxed::Box::new(node.to_kdl_node()) }
                }
                _ => unreachable!("filtered to fallback variants"),
            };
            quote! {
                return Ok(Self::#ident(#node_expr));
            }
        })
        .unwrap_or_else(|| quote! {});

    let stream_parse_arms: Vec<TokenStream> = variants
        .iter()
        .filter_map(|variant| {
            let ident = &variant.ident;
            let kdl_name = &variant.kdl_name;
            match &variant.kind {
                VariantKind::Newtype(ty) => Some(quote! {
                    #kdl_name => {
                        let payload_ctx = ctx.with_any_name();
                        let inner = <#ty as ::kdl_config::KdlDecode>::decode_stream_body(cursor, header, &payload_ctx)?;
                        return Ok(Self::#ident(inner));
                    }
                }),
                VariantKind::Unit => Some(quote! {
                    #kdl_name => {
                        let has_entries = !cursor.entries_of(header).is_empty();
                        let has_children = cursor.consume_node_body_check_children(header)?;
                        if has_entries || has_children {
                            return Err(::kdl_config::KdlConfigError::custom(
                                #enum_name_str,
                                format!("choice '{}' does not accept values", #kdl_name),
                            ));
                        }
                        return Ok(Self::#ident);
                    }
                }),
                VariantKind::Fallback(_) => None,
            }
        })
        .collect();
    let stream_fallback_parse = variants
        .iter()
        .find(|variant| matches!(&variant.kind, VariantKind::Fallback(_)))
        .map(|variant| {
            let ident = &variant.ident;
            let node_expr = match &variant.kind {
                VariantKind::Fallback(FallbackStorage::Direct) => quote! { __node },
                VariantKind::Fallback(FallbackStorage::Boxed) => {
                    quote! { ::std::boxed::Box::new(__node) }
                }
                _ => unreachable!("filtered to fallback variants"),
            };
            quote! {
                let __node = cursor.materialize_kdl_node(header)?;
                return Ok(Self::#ident(#node_expr));
            }
        })
        .unwrap_or_else(|| quote! {});

    let render_arms: Vec<TokenStream> = variants
        .iter()
        .map(|variant| {
            let ident = &variant.ident;
            let kdl_name = &variant.kdl_name;
            match &variant.kind {
                VariantKind::Newtype(_) => {
                    quote! {
                        Self::#ident(inner) => inner.render(w, #kdl_name, indent),
                    }
                }
                VariantKind::Unit => {
                    quote! {
                        Self::#ident => {
                            ::kdl_config::write_indent(w, indent)?;
                            let rendered = ::kdl_config::NodeRenderer::new(
                                #kdl_name.to_string(),
                                ::kdl_config::Modifier::Inherit,
                            ).render();
                            w.write_str(&rendered)?;
                            Ok(())
                        }
                    }
                }
                VariantKind::Fallback(_) => {
                    quote! {
                        Self::#ident(inner) => {
                            let rendered = ::kdl_config::render_captured_node(inner);
                            for (line_index, line) in rendered.lines().enumerate() {
                                if line_index > 0 {
                                    w.write_str("\n")?;
                                }
                                ::kdl_config::write_indent(w, indent)?;
                                w.write_str(line)?;
                            }
                            Ok(())
                        }
                    }
                }
            }
        })
        .collect();

    let render_size_hint_arms: Vec<TokenStream> = variants
        .iter()
        .map(|variant| {
            let ident = &variant.ident;
            let kdl_name_len = variant.kdl_name.len();
            match &variant.kind {
                VariantKind::Newtype(_) => quote! {
                    Self::#ident(inner) => ::kdl_config::KdlRender::render_size_hint(inner) + #kdl_name_len,
                },
                VariantKind::Unit => quote! {
                    Self::#ident => #kdl_name_len + 4,
                },
                VariantKind::Fallback(_) => quote! {
                    Self::#ident(_) => 64,
                },
            }
        })
        .collect();

    let render_node_arms: Vec<TokenStream> = variants
        .iter()
        .map(|variant| {
            let ident = &variant.ident;
            let kdl_name = &variant.kdl_name;
            match &variant.kind {
                VariantKind::Newtype(_) => {
                    quote! {
                        Self::#ident(inner) => inner.render_node(#kdl_name),
                    }
                }
                VariantKind::Unit => {
                    quote! {
                        Self::#ident => ::kdl_config::Node::named(#kdl_name),
                    }
                }
                VariantKind::Fallback(_) => {
                    quote! {
                        Self::#ident(inner) => ::kdl_config::node_from_kdl_node(inner),
                    }
                }
            }
        })
        .collect();

    let render_node_in_arms: Vec<TokenStream> = variants
        .iter()
        .map(|variant| {
            let ident = &variant.ident;
            let kdl_name = &variant.kdl_name;
            match &variant.kind {
                VariantKind::Newtype(_) => {
                    quote! {
                        Self::#ident(inner) => ::kdl_config::KdlRender::render_node_in(inner, arena, #kdl_name),
                    }
                }
                VariantKind::Unit => {
                    quote! {
                        Self::#ident => ::kdl_config::ArenaNode::named(#kdl_name),
                    }
                }
                VariantKind::Fallback(_) => {
                    quote! {
                        Self::#ident(inner) => {
                            let __owned = ::kdl_config::node_from_kdl_node(inner);
                            ::kdl_config::ArenaNode::from_owned_in(&__owned, arena)
                        }
                    }
                }
            }
        })
        .collect();

    let update_arms: Vec<TokenStream> = variants
        .iter()
        .map(|variant| {
            let ident = &variant.ident;
            let kdl_name = &variant.kdl_name;
            match &variant.kind {
                VariantKind::Newtype(_ty) => {
                    quote! {
                        Self::#ident(inner) => {
                            if node.name().value() != #kdl_name
                                || (::kdl_config::uses_legacy_fragment_keywords(ctx.config)
                                    && node.name().repr().is_none())
                            {
                                ::kdl_config::set_kdl_node_name_with_config(node, #kdl_name.to_string(), ctx.config);
                            }
                            inner.update(node, ctx)?;
                        }
                    }
                }
                VariantKind::Unit => {
                    quote! {
                        Self::#ident => {
                            if node.name().value() != #kdl_name
                                || (::kdl_config::uses_legacy_fragment_keywords(ctx.config)
                                    && node.name().repr().is_none())
                            {
                                ::kdl_config::set_kdl_node_name_with_config(node, #kdl_name.to_string(), ctx.config);
                            }
                            node.entries_mut().clear();
                            if let Some(children) = node.children_mut() {
                                children.nodes_mut().clear();
                            }
                        }
                    }
                }
                VariantKind::Fallback(_) => {
                    quote! {
                        Self::#ident(inner) => {
                            ::kdl_config::update_captured_node(node, inner);
                        }
                    }
                }
            }
        })
        .collect();

    let patch_arms: Vec<TokenStream> = variants
        .iter()
        .map(|variant| {
            let ident = &variant.ident;
            let kdl_name = &variant.kdl_name;
            match &variant.kind {
                VariantKind::Newtype(_) => quote! {
                    Self::#ident(inner) => {
                        if header.name_str() != #kdl_name {
                            return Ok(false);
                        }
                        ::kdl_config::KdlUpdate::patch_stream(inner, cursor, header, ctx, out)
                    }
                },
                VariantKind::Unit => quote! {
                    Self::#ident => {
                        if header.name_str() != #kdl_name
                            || !cursor.entries_of(header).is_empty()
                            || header.open_brace_after.is_some()
                        {
                            return Ok(false);
                        }
                        cursor.copy_node_verbatim(header, out)?;
                        Ok(true)
                    }
                },
                VariantKind::Fallback(_) => quote! {
                    Self::#ident(_) => Ok(false),
                },
            }
        })
        .collect();

    let schema_choices: Vec<TokenStream> = variants
        .iter()
        .map(|variant| {
            let kdl_name = &variant.kdl_name;
            match &variant.kind {
                VariantKind::Newtype(ty) => {
                    quote! {
                        {
                            let schema_ref = <#ty as ::kdl_config::schema::KdlSchema>::schema_ref();
                            let mut node_schema = ::kdl_config::schema::KdlNodeSchema::default();
                            node_schema.name = Some(#kdl_name.to_string());
                            match schema_ref {
                                ::kdl_config::schema::SchemaRef::Ref(r) => {
                                    node_schema.ref_type = Some(r);
                                }
                                ::kdl_config::schema::SchemaRef::Inline(s) => {
                                    node_schema.props = s.props;
                                    node_schema.values = s.values;
                                    node_schema.children = s.children;
                                }
                                ::kdl_config::schema::SchemaRef::Choice(choices) => {
                                    node_schema.children = Some(::std::boxed::Box::new(
                                        ::kdl_config::schema::ChildrenSchema {
                                            nodes: vec![::kdl_config::schema::SchemaRef::Choice(choices)],
                                        },
                                    ));
                                }
                            }
                            ::kdl_config::schema::SchemaRef::Inline(node_schema)
                        }
                    }
                }
                VariantKind::Unit => {
                    quote! {
                        {
                            let mut node_schema = ::kdl_config::schema::KdlNodeSchema::default();
                            node_schema.name = Some(#kdl_name.to_string());
                            ::kdl_config::schema::SchemaRef::Inline(node_schema)
                        }
                    }
                }
                VariantKind::Fallback(_) => {
                    quote! {
                        ::kdl_config::schema::SchemaRef::Inline(
                            ::kdl_config::schema::KdlNodeSchema::default()
                        )
                    }
                }
            }
        })
        .collect();

    let schema_register_calls: Vec<TokenStream> = variants
        .iter()
        .filter_map(|variant| match &variant.kind {
            VariantKind::Newtype(ty) => Some(quote! {
                <#ty as ::kdl_config::schema::KdlSchema>::register_definitions(registry);
            }),
            VariantKind::Unit | VariantKind::Fallback(_) => None,
        })
        .collect();
    let accepts_node_name = if has_fallback {
        quote! {
            let _ = name;
            true
        }
    } else {
        quote! {
            match name {
                #(#valid_variant_names => true,)*
                _ => false,
            }
        }
    };

    let schema_impl = if include_schema && lifetime.is_none() {
        quote! {
            impl ::kdl_config::schema::KdlSchema for #enum_name {
                fn schema_ref() -> ::kdl_config::schema::SchemaRef {
                    ::kdl_config::schema::SchemaRef::Choice(vec![
                        #(#schema_choices),*
                    ])
                }

                fn register_definitions(registry: &mut ::kdl_config::schema::SchemaRegistry) {
                    #(#schema_register_calls)*
                }
            }
        }
    } else {
        quote! {}
    };

    let decode_impl = if let Some(lt) = lifetime {
        let arena_parse_arms: Vec<TokenStream> = variants
            .iter()
            .filter_map(|variant| {
                let ident = &variant.ident;
                let kdl_name = &variant.kdl_name;
                match &variant.kind {
                    VariantKind::Newtype(ty) => Some(quote! {
                        #kdl_name => {
                            let payload_ctx = ctx.with_any_name();
                            let inner = <#ty as ::kdl_config::KdlDecodeIn<#lt>>::decode_stream_in(cursor, header, &payload_ctx, arena)?;
                            return Ok(Self::#ident(inner));
                        }
                    }),
                    VariantKind::Unit => Some(quote! {
                        #kdl_name => {
                            let has_entries = !cursor.entries_of(header).is_empty();
                            let has_children = cursor.consume_node_body_check_children(header)?;
                            if has_entries || has_children {
                                return Err(::kdl_config::KdlConfigError::custom(
                                    #enum_name_str,
                                    format!("choice '{}' does not accept values", #kdl_name),
                                ));
                            }
                            return Ok(Self::#ident);
                        }
                    }),
                    VariantKind::Fallback(_) => None,
                }
            })
            .collect();
        quote! {
            #[automatically_derived]
            impl<#lt> ::kdl_config::KdlDecodeIn<#lt> for #enum_name<#lt> {
                const EXPAND_FRAGMENTS: bool = #expand_fragments;

                fn accepts_node_name(name: &str) -> bool {
                    #accepts_node_name
                }

                #[allow(clippy::result_large_err)]
                fn decode_stream_in(
                    cursor: &mut ::kdl_config::fast_dom::StreamCursor<#lt>,
                    header: &::kdl_config::fast_dom::StreamNodeHeader<#lt>,
                    ctx: &::kdl_config::fast_dom::FastDecodeContext<'_>,
                    arena: &#lt ::kdl_config::KdlArena,
                ) -> ::core::result::Result<Self, ::kdl_config::KdlConfigError> {
                    let result = (|| {
                        let node_name = header.name_str();
                        match node_name {
                            #(#arena_parse_arms)*
                            _ => {}
                        }
                        #stream_fallback_parse

                        Err(::kdl_config::KdlConfigError::no_matching_choice(
                            #enum_name_str,
                            node_name,
                            &[#(#valid_variant_names),*],
                        ))
                    })();

                    result.map_err(|err| ctx.enrich_error(err, header.span_offset()))
                }
            }
        }
    } else {
        quote! {
            #[automatically_derived]
            impl ::kdl_config::KdlDecode for #enum_name {
                const EXPAND_FRAGMENTS: bool = #expand_fragments;

                fn accepts_node_name(name: &str) -> bool {
                    #accepts_node_name
                }

                #[allow(clippy::result_large_err)]
                fn decode(
                    node: &::kdl_config::KdlNode,
                    ctx: &::kdl_config::DecodeContext,
                ) -> ::core::result::Result<Self, ::kdl_config::KdlConfigError> {
                    let lazy = ::kdl_config::fast_dom::KdlLazyContext::new(ctx);
                    Self::decode_kdl_lazy(node, &lazy)
                }

                #[allow(clippy::result_large_err)]
                fn decode_kdl_lazy(
                    node: &::kdl_config::KdlNode,
                    ctx: &::kdl_config::fast_dom::KdlLazyContext<'_>,
                ) -> ::core::result::Result<Self, ::kdl_config::KdlConfigError> {
                    let result = (|| {
                        use ::kdl_config::KdlNodeExt as _;
                        let node_name = node.name_str();
                        match node_name {
                            #(#lazy_parse_arms)*
                            _ => {}
                        }
                        #fallback_parse

                        Err(::kdl_config::KdlConfigError::no_matching_choice(
                            #enum_name_str,
                            node_name,
                            &[#(#valid_variant_names),*],
                        ))
                    })();

                    result.map_err(|err| ctx.enrich_error(err, node))
                }

                #[allow(clippy::result_large_err)]
                fn decode_fast(
                    node: ::kdl_config::fast_dom::FastNodeRef<'_, '_>,
                    ctx: &::kdl_config::fast_dom::FastDecodeContext<'_>,
                ) -> ::core::result::Result<Self, ::kdl_config::KdlConfigError> {
                    let result = (|| {
                        let node_name = node.name_str();
                        match node_name {
                            #(#fast_parse_arms)*
                            _ => {}
                        }
                        #fast_fallback_parse

                        Err(::kdl_config::KdlConfigError::no_matching_choice(
                            #enum_name_str,
                            node_name,
                            &[#(#valid_variant_names),*],
                        ))
                    })();

                    result.map_err(|err| ctx.enrich_error(err, node.span_offset()))
                }

                const SUPPORTS_STREAM_DECODE: bool = true;

                #[allow(clippy::result_large_err)]
                fn decode_stream_body<'src>(
                    cursor: &mut ::kdl_config::fast_dom::StreamCursor<'src>,
                    header: &::kdl_config::fast_dom::StreamNodeHeader<'src>,
                    ctx: &::kdl_config::fast_dom::FastDecodeContext<'_>,
                ) -> ::core::result::Result<Self, ::kdl_config::KdlConfigError> {
                    let result = (|| {
                        let node_name = header.name_str();
                        match node_name {
                            #(#stream_parse_arms)*
                            _ => {}
                        }
                        #stream_fallback_parse

                        Err(::kdl_config::KdlConfigError::no_matching_choice(
                            #enum_name_str,
                            node_name,
                            &[#(#valid_variant_names),*],
                        ))
                    })();

                    result.map_err(|err| ctx.enrich_error(err, header.span_offset()))
                }
            }
        }
    };

    Ok(quote! {
        #decode_impl

        impl #impl_generics ::kdl_config::KdlRender for #enum_name #ty_generics {
            fn render<W: ::std::fmt::Write>(
                &self,
                w: &mut W,
                _name: &str,
                indent: usize,
            ) -> ::std::fmt::Result {
                match self {
                    #(#render_arms)*
                }
            }

            fn render_node(&self, _name: &str) -> ::kdl_config::Node {
                match self {
                    #(#render_node_arms)*
                }
            }

            fn render_node_in<'__kdl_a>(
                &self,
                arena: &'__kdl_a ::kdl_config::KdlArena,
                _name: &'__kdl_a str,
            ) -> ::kdl_config::ArenaNode<'__kdl_a> {
                match self {
                    #(#render_node_in_arms)*
                }
            }

            #[inline]
            fn render_size_hint(&self) -> usize {
                match self {
                    #(#render_size_hint_arms)*
                }
            }
        }

        #[automatically_derived]
        impl #impl_generics ::kdl_config::KdlUpdate for #enum_name #ty_generics {
            #[allow(clippy::result_large_err)]
            fn update(
                &self,
                node: &mut ::kdl_config::KdlNode,
                ctx: &::kdl_config::UpdateContext,
            ) -> ::core::result::Result<(), ::kdl_config::KdlConfigError> {
                match self {
                    #(#update_arms)*
                }
                Ok(())
            }

            const SUPPORTS_STREAM_PATCH: bool = true;

            #[allow(clippy::result_large_err)]
            fn patch_stream<'src>(
                &self,
                cursor: &mut ::kdl_config::fast_dom::PatchCursor<'src>,
                header: &::kdl_config::fast_dom::PatchNodeHeader<'src>,
                ctx: &::kdl_config::UpdateContext,
                out: &mut ::std::string::String,
            ) -> ::core::result::Result<bool, ::kdl_config::KdlConfigError> {
                if ::kdl_config::uses_legacy_fragment_keywords(ctx.config) {
                    return Ok(false);
                }
                match self {
                    #(#patch_arms)*
                }
            }
        }
        #schema_impl
    })
}

fn parse_choice_enum_attrs(attrs: &[Attribute]) -> syn::Result<ChoiceEnumAttrs> {
    let mut result = ChoiceEnumAttrs::default();

    for attr in attrs {
        if !attr.path().is_ident("kdl") {
            continue;
        }

        attr.parse_nested_meta(|meta| apply_choice_enum_meta(meta, &mut result))?;
    }

    if !result.rename_all_explicit
        && let Some(rename_all) = serde_rename_all_from_attrs(attrs)?
    {
        result.rename_all = rename_all;
    }

    Ok(result)
}

fn has_nested_meta(meta: &syn::meta::ParseNestedMeta) -> bool {
    !meta.input.is_empty() && !meta.input.peek(syn::Token![,])
}

fn apply_choice_enum_meta(
    meta: syn::meta::ParseNestedMeta,
    result: &mut ChoiceEnumAttrs,
) -> syn::Result<()> {
    if meta.path.is_ident("meta") || meta.path.is_ident("group") {
        if has_nested_meta(&meta) {
            meta.parse_nested_meta(|nested| apply_choice_enum_meta(nested, result))?;
        }
        return Ok(());
    }

    if meta.path.is_ident("rename_all") {
        let lit: syn::LitStr = meta.value()?.parse()?;
        result.rename_all = match lit.value().as_str() {
            "kebab-case" => RenameStrategy::KebabCase,
            "snake_case" => RenameStrategy::SnakeCase,
            "lowercase" => RenameStrategy::Lowercase,
            "UPPERCASE" => RenameStrategy::Uppercase,
            "none" => RenameStrategy::None,
            other => {
                return Err(syn::Error::new(
                    lit.span(),
                    format!("unknown rename_all value: '{other}'"),
                ));
            }
        };
        result.rename_all_explicit = true;
    } else if meta.path.is_ident("fragments") {
        result.fragments = Some(if meta.input.peek(syn::Token![=]) {
            let lit: syn::LitBool = meta.value()?.parse()?;
            lit.value()
        } else {
            true
        });
    } else if meta.path.is_ident("choice")
        || meta.path.is_ident("schema")
        || meta.path.is_ident("node")
        || meta.path.is_ident("value")
    {
        if meta.input.peek(syn::Token![=]) {
            let _: syn::Expr = meta.value()?.parse()?;
        } else if has_nested_meta(&meta) {
            meta.parse_nested_meta(|_| Ok(()))?;
        }
    } else {
        return Err(syn::Error::new(
            meta.path.span(),
            "unknown enum attribute for KdlChoice",
        ));
    }

    Ok(())
}

fn parse_choice_variant_attrs(variant: &syn::Variant) -> syn::Result<ChoiceVariantAttrs> {
    let mut result = ChoiceVariantAttrs::default();

    for attr in &variant.attrs {
        if !attr.path().is_ident("kdl") {
            continue;
        }

        attr.parse_nested_meta(|meta| apply_choice_variant_meta(meta, &mut result))?;
    }

    if let Some(rename) = serde_rename_from_attrs(&variant.attrs)? {
        if result.fallback {
            return Err(syn::Error::new_spanned(
                variant,
                "a KdlChoice fallback variant cannot specify a serde rename",
            ));
        }
        if result.name.is_none() {
            result.name = Some(rename);
        }
    }

    Ok(result)
}

fn apply_choice_variant_meta(
    meta: syn::meta::ParseNestedMeta,
    result: &mut ChoiceVariantAttrs,
) -> syn::Result<()> {
    if meta.path.is_ident("meta") || meta.path.is_ident("group") {
        if has_nested_meta(&meta) {
            meta.parse_nested_meta(|nested| apply_choice_variant_meta(nested, result))?;
        }
        return Ok(());
    }

    if meta.path.is_ident("name") || meta.path.is_ident("rename") {
        let lit: syn::LitStr = meta.value()?.parse()?;
        result.name = Some(lit.value());
    } else if meta.path.is_ident("fallback") {
        if result.fallback {
            return Err(syn::Error::new(
                meta.path.span(),
                "fallback may be specified once",
            ));
        }
        if !meta.input.is_empty() && !meta.input.peek(syn::Token![,]) {
            return Err(syn::Error::new(
                meta.path.span(),
                "fallback is a bare marker",
            ));
        }
        result.fallback = true;
    } else {
        return Err(syn::Error::new(
            meta.path.span(),
            "unknown variant attribute for KdlChoice",
        ));
    }

    Ok(())
}

fn fallback_storage(ty: &Type) -> Option<FallbackStorage> {
    let Type::Path(type_path) = ty else {
        return None;
    };
    let segment = type_path.path.segments.last()?;
    if segment.ident == "KdlNode" {
        return Some(FallbackStorage::Direct);
    }
    if segment.ident != "Box" {
        return None;
    }
    let syn::PathArguments::AngleBracketed(arguments) = &segment.arguments else {
        return None;
    };
    let mut arguments = arguments.args.iter();
    let syn::GenericArgument::Type(inner) = arguments.next()? else {
        return None;
    };
    if arguments.next().is_none() && is_kdl_node_type(inner) {
        Some(FallbackStorage::Boxed)
    } else {
        None
    }
}

fn is_kdl_node_type(ty: &Type) -> bool {
    matches!(
        ty,
        Type::Path(type_path)
            if type_path.path.segments.last().is_some_and(|segment| {
                segment.ident == "KdlNode"
                    && matches!(segment.arguments, syn::PathArguments::None)
            })
    )
}
