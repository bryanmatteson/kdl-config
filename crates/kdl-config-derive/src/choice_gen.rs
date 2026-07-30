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

    let parse_arms: Vec<TokenStream> = variants
        .iter()
        .filter_map(|variant| {
            let ident = &variant.ident;
            let kdl_name = &variant.kdl_name;
            match &variant.kind {
                VariantKind::Newtype(ty) => {
                    Some(quote! {
                        #kdl_name => {
                            let payload_ctx = ctx.with_any_name();
                            let inner = <#ty as ::kdl_config::KdlDecode>::decode(node, &payload_ctx)?;
                            return Ok(Self::#ident(inner));
                        }
                    })
                }
                VariantKind::Unit => {
                    Some(quote! {
                        #kdl_name => {
                            if !node.args().is_empty() || !node.attrs().is_empty() || node.iter_children().next().is_some() {
                                return Err(::kdl_config::KdlConfigError::custom(
                                    #enum_name_str,
                                    format!("choice '{}' does not accept values", #kdl_name),
                                ));
                            }
                            return Ok(Self::#ident);
                        }
                    })
                }
                VariantKind::Fallback(_) => None,
            }
        })
        .collect();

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

    let update_arms: Vec<TokenStream> = variants
        .iter()
        .map(|variant| {
            let ident = &variant.ident;
            let kdl_name = &variant.kdl_name;
            match &variant.kind {
                VariantKind::Newtype(_ty) => {
                    quote! {
                        Self::#ident(inner) => {
                            ::kdl_config::set_kdl_node_name_with_config(node, #kdl_name.to_string(), ctx.config);
                            inner.update(node, ctx)?;
                        }
                    }
                }
                VariantKind::Unit => {
                    quote! {
                        Self::#ident => {
                            ::kdl_config::set_kdl_node_name_with_config(node, #kdl_name.to_string(), ctx.config);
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

    let schema_impl = if include_schema {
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

    Ok(quote! {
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
                let result = (|| {
                    use ::kdl_config::KdlNodeExt as _;
                    let node_name = node.name_str();
                    match node_name {
                        #(#parse_arms)*
                        _ => {}
                    }
                    #fallback_parse

                    Err(::kdl_config::KdlConfigError::no_matching_choice(
                        #enum_name_str,
                        node_name,
                        &[#(#valid_variant_names),*],
                    ))
                })();

                result.map_err(|err| {
                    err.with_context(ctx.source, ctx.path.as_ref(), Some(node.span().offset()))
                })
            }
        }

        impl ::kdl_config::KdlRender for #enum_name {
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
        }

        #[automatically_derived]
        impl ::kdl_config::KdlUpdate for #enum_name {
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
