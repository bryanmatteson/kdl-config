use proc_macro2::TokenStream;
use quote::quote;
use syn::spanned::Spanned;
use syn::{Data, DataEnum, DeriveInput, Fields};

use crate::attrs::{RenameStrategy, serde_rename_all_from_attrs, serde_rename_from_attrs};

#[derive(Debug, Default)]
struct EnumAttrs {
    rename_all: RenameStrategy,
    rename_all_explicit: bool,
}

#[derive(Debug, Default)]
struct VariantAttrs {
    name: Option<String>,
}

fn parse_enum_attrs(attrs: &[syn::Attribute]) -> syn::Result<EnumAttrs> {
    let mut result = EnumAttrs::default();
    for attr in attrs {
        if !attr.path().is_ident("kdl") {
            continue;
        }
        attr.parse_nested_meta(|meta| apply_value_enum_meta(meta, &mut result))?;
    }
    if !result.rename_all_explicit
        && let Some(rename_all) = serde_rename_all_from_attrs(attrs)?
    {
        result.rename_all = rename_all;
    }
    Ok(result)
}

fn apply_value_enum_meta(
    meta: syn::meta::ParseNestedMeta,
    result: &mut EnumAttrs,
) -> syn::Result<()> {
    let has_nested = || !meta.input.is_empty() && !meta.input.peek(syn::Token![,]);

    if meta.path.is_ident("meta") || meta.path.is_ident("group") {
        if has_nested() {
            meta.parse_nested_meta(|nested| apply_value_enum_meta(nested, result))?;
        }
        return Ok(());
    }

    if meta.path.is_ident("rename_all") {
        let value: syn::Expr = meta.value()?.parse()?;
        if let syn::Expr::Lit(syn::ExprLit {
            lit: syn::Lit::Str(lit),
            ..
        }) = value
        {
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
        } else {
            return Err(syn::Error::new(
                value.span(),
                "expected string literal for `rename_all`",
            ));
        }
    } else if meta.path.is_ident("value")
        || meta.path.is_ident("schema")
        || meta.path.is_ident("node")
        || meta.path.is_ident("choice")
    {
        if meta.input.peek(syn::Token![=]) {
            let _: syn::Expr = meta.value()?.parse()?;
        } else if has_nested() {
            meta.parse_nested_meta(|_| Ok(()))?;
        }
    } else {
        return Err(syn::Error::new(
            meta.path.span(),
            "unknown enum attribute for KdlValue",
        ));
    }

    Ok(())
}

fn parse_variant_attrs(attrs: &[syn::Attribute]) -> syn::Result<VariantAttrs> {
    let mut result = VariantAttrs::default();
    for attr in attrs {
        if !attr.path().is_ident("kdl") {
            continue;
        }
        attr.parse_nested_meta(|meta| apply_value_variant_meta(meta, &mut result))?;
    }
    if result.name.is_none()
        && let Some(rename) = serde_rename_from_attrs(attrs)?
    {
        result.name = Some(rename);
    }
    Ok(result)
}

fn apply_value_variant_meta(
    meta: syn::meta::ParseNestedMeta,
    result: &mut VariantAttrs,
) -> syn::Result<()> {
    if meta.path.is_ident("meta") || meta.path.is_ident("group") {
        if !meta.input.is_empty() && !meta.input.peek(syn::Token![,]) {
            meta.parse_nested_meta(|nested| apply_value_variant_meta(nested, result))?;
        }
        return Ok(());
    }

    if meta.path.is_ident("name") {
        let value: syn::Expr = meta.value()?.parse()?;
        if let syn::Expr::Lit(syn::ExprLit {
            lit: syn::Lit::Str(lit),
            ..
        }) = value
        {
            result.name = Some(lit.value());
        } else {
            return Err(syn::Error::new(
                value.span(),
                "expected string literal for `name`",
            ));
        }
    } else {
        return Err(syn::Error::new(
            meta.path.span(),
            "unknown variant attribute for KdlValue",
        ));
    }

    Ok(())
}

pub(crate) fn collect_value_enum_variants(
    input: &DeriveInput,
    data: &DataEnum,
) -> syn::Result<Vec<(syn::Ident, String)>> {
    let enum_attrs = parse_enum_attrs(&input.attrs)?;
    let mut variants = Vec::new();

    for variant in &data.variants {
        if !matches!(variant.fields, Fields::Unit) {
            return Err(syn::Error::new_spanned(
                variant,
                "KdlValue can only be derived for unit enums",
            ));
        }
        let attrs = parse_variant_attrs(&variant.attrs)?;
        let name = attrs
            .name
            .unwrap_or_else(|| enum_attrs.rename_all.apply(&variant.ident.to_string()));
        variants.push((variant.ident.clone(), name));
    }

    Ok(variants)
}

pub fn generate_kdl_value_impl(input: &DeriveInput) -> syn::Result<TokenStream> {
    let enum_name = &input.ident;

    match &input.data {
        Data::Enum(data) => generate_kdl_value_enum_impl(input, data),
        Data::Struct(data) => generate_kdl_value_struct_impl(input, data),
        Data::Union(_) => Err(syn::Error::new_spanned(
            enum_name,
            "KdlValue can only be derived for enums or newtype structs",
        )),
    }
}

fn generate_kdl_value_enum_impl(input: &DeriveInput, data: &DataEnum) -> syn::Result<TokenStream> {
    let enum_name = &input.ident;
    let variants = collect_value_enum_variants(input, data)?;

    let parse_arms: Vec<_> = variants
        .iter()
        .map(|(ident, name)| quote! { #name => Some(Self::#ident), })
        .collect();

    let render_arms: Vec<_> = variants
        .iter()
        .map(|(ident, name)| {
            quote! { #enum_name::#ident => ::kdl_config::Value::String(::kdl_config::KdlStr::from(#name)), }
        })
        .collect();

    let variants_const: Vec<_> = variants.iter().map(|(_, name)| name.as_str()).collect();

    Ok(quote! {
        impl ::kdl_config::FromKdlValue for #enum_name {
            const TYPE_NAME: &'static str = "string";

            fn from_value(value: &::kdl_config::KdlValue) -> ::core::option::Option<Self> {
                match value {
                    ::kdl_config::KdlValue::String(s) => Self::from_fast_str(s.as_str()),
                    _ => None,
                }
            }

            fn from_fast_str(s: &str) -> ::core::option::Option<Self> {
                match s {
                    #(#parse_arms)*
                    _ => None,
                }
            }
        }

        impl #enum_name {
            pub const VARIANTS: &'static [&'static str] = &[#(#variants_const),*];
        }

        impl ::core::convert::From<#enum_name> for ::kdl_config::Value {
            fn from(val: #enum_name) -> Self {
                match val {
                    #(#render_arms)*
                }
            }
        }

    })
}

fn generate_kdl_value_struct_impl(
    input: &DeriveInput,
    data: &syn::DataStruct,
) -> syn::Result<TokenStream> {
    let struct_name = &input.ident;

    let inner_type = match &data.fields {
        Fields::Unnamed(fields) if fields.unnamed.len() == 1 => {
            fields.unnamed.first().unwrap().ty.clone()
        }
        _ => {
            return Err(syn::Error::new_spanned(
                struct_name,
                "KdlValue can only be derived for newtype structs",
            ));
        }
    };

    Ok(quote! {
        impl ::kdl_config::FromKdlValue for #struct_name {
            const TYPE_NAME: &'static str = <#inner_type as ::kdl_config::FromKdlValue>::TYPE_NAME;

            fn from_value(value: &::kdl_config::KdlValue) -> ::core::option::Option<Self> {
                <#inner_type as ::kdl_config::FromKdlValue>::from_value(value).map(Self)
            }

            fn from_fast_str(s: &str) -> ::core::option::Option<Self> {
                <#inner_type as ::kdl_config::FromKdlValue>::from_fast_str(s).map(Self)
            }
        }

        impl ::core::convert::From<#struct_name> for ::kdl_config::Value {
            fn from(val: #struct_name) -> Self {
                ::kdl_config::Value::from(val.0)
            }
        }

    })
}
