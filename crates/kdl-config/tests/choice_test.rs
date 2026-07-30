use kdl_config::{
    KdlDecode, KdlValue, parse_str, parse_str_roundtrip,
    schema::{KdlSchema, SchemaRef},
    to_kdl, update_entry_value,
};
use kdl_config_derive::{KdlChoice, KdlNode};

#[derive(Debug, PartialEq, KdlNode)]
struct PrefixFilter {
    #[kdl(attr, positional = 0)]
    pattern: String,
}

#[derive(Debug, PartialEq, KdlNode)]
struct RegexFilter {
    #[kdl(attr, positional = 0)]
    pattern: String,
}

#[derive(Debug, PartialEq, KdlChoice)]
enum Filter {
    #[kdl(name = "prefix")]
    Prefix(PrefixFilter),
    #[kdl(name = "regex")]
    Regex(RegexFilter),
    Skip,
}

#[test]
fn test_choice_direct_match() {
    let kdl = r#"prefix "/src/""#;
    let filter: Filter = parse_str(kdl).unwrap();
    assert_eq!(
        filter,
        Filter::Prefix(PrefixFilter {
            pattern: "/src/".into()
        })
    );
}

#[test]
fn test_choice_render() {
    let filter = Filter::Regex(RegexFilter {
        pattern: ".*\\.rs".into(),
    });
    let rendered = to_kdl(&filter, "filter");
    assert!(rendered.contains("regex"));
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "payload")]
struct FixedNamePayload {
    #[kdl(attr)]
    label: String,
}

#[derive(Debug, PartialEq, KdlChoice)]
enum Entry {
    #[kdl(name = "data")]
    Data(FixedNamePayload),
}

#[derive(Debug, PartialEq, KdlNode)]
struct Version {
    #[kdl(attr, positional = 0)]
    value: u8,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "graph")]
struct Graph {
    #[kdl(child, name = "version")]
    version: Version,
    #[kdl(children_any)]
    entries: Vec<Entry>,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "graph")]
struct SingleEntryGraph {
    #[kdl(child, name = "version")]
    version: Version,
    #[kdl(children_any)]
    entry: Entry,
}

#[test]
fn choice_payload_node_name_is_owned_by_the_variant() {
    let entry = Entry::Data(FixedNamePayload {
        label: "kept".to_string(),
    });
    let rendered = to_kdl(&entry, "ignored");

    assert_eq!(rendered, r#"data label="kept""#);
    assert_eq!(parse_str::<Entry>(&rendered).unwrap(), entry);
}

#[test]
fn children_any_skips_children_that_do_not_match_the_choice() {
    let source = r#"graph {
    version 1
    data label="kept"
}"#;

    assert_eq!(
        parse_str::<Graph>(source).unwrap(),
        Graph {
            version: Version { value: 1 },
            entries: vec![Entry::Data(FixedNamePayload {
                label: "kept".to_string(),
            })],
        }
    );
}

#[test]
fn children_any_roundtrip_updates_only_matching_children() {
    let source = "graph {\n    version 1\n    data label=\"old\"\n}\n";
    let mut parsed = parse_str_roundtrip::<Graph>(source).unwrap();
    let Entry::Data(data) = &mut parsed.value_mut().entries[0];
    data.label = "new".to_string();

    let rendered = parsed.to_kdl().unwrap();
    assert!(rendered.contains("version 1"), "{rendered}");
    assert!(rendered.contains("data label=\"new\""), "{rendered}");
}

#[test]
fn scalar_children_any_roundtrip_updates_only_its_matching_child() {
    let source = "graph {\n    version 1\n    data label=\"old\"\n}\n";
    let mut parsed = parse_str_roundtrip::<SingleEntryGraph>(source).unwrap();
    let Entry::Data(data) = &mut parsed.value_mut().entry;
    data.label = "new".to_string();

    let rendered = parsed.to_kdl().unwrap();
    assert!(rendered.contains("version 1"), "{rendered}");
    assert!(rendered.contains("data label=\"new\""), "{rendered}");
    assert_eq!(rendered.matches("data ").count(), 1, "{rendered}");
}

#[derive(Debug, PartialEq, KdlNode)]
struct Wire {
    #[kdl(attr)]
    target: String,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "wires")]
struct WireSet {
    #[kdl(children, name = "wire")]
    wires: Vec<Wire>,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "wires")]
struct RequiredWireSet {
    #[kdl(children, name = "wire", required)]
    wires: Vec<Wire>,
}

#[test]
fn missing_vec_children_default_to_an_empty_collection() {
    assert_eq!(
        parse_str::<WireSet>("wires").unwrap(),
        WireSet { wires: Vec::new() }
    );
    assert!(parse_str::<RequiredWireSet>("wires").is_err());
}

#[derive(Debug, PartialEq, KdlNode)]
struct AwsProvider {
    #[kdl(attr)]
    region: String,
}

#[derive(Debug, PartialEq, KdlChoice)]
enum ProviderChoice {
    #[kdl(name = "aws")]
    Aws(AwsProvider),
    #[kdl(fallback)]
    Other(Box<kdl_config::KdlNode>),
}

#[allow(clippy::large_enum_variant)]
#[derive(Debug, PartialEq, KdlChoice)]
enum DirectFallbackChoice {
    #[kdl(fallback)]
    Other(kdl_config::KdlNode),
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "providers")]
struct ProviderDocument {
    #[kdl(child, name = "version", alias = "format-version")]
    version: Version,
    #[kdl(children_any)]
    providers: Vec<ProviderChoice>,
}

#[test]
fn choice_fallback_preserves_an_unmatched_node() {
    let source = "custom-provider source=local {\n    option enabled=#true\n}";
    let parsed = parse_str::<ProviderChoice>(source).unwrap();
    let ProviderChoice::Other(node) = &parsed else {
        panic!("unmatched provider should use the fallback");
    };
    assert_eq!(node.name().value(), "custom-provider");
    assert_eq!(
        node.get("source").and_then(kdl_config::KdlValue::as_string),
        Some("local")
    );

    assert_eq!(to_kdl(&parsed, "ignored"), source);
    assert!(ProviderChoice::accepts_node_name("aws"));
    assert!(ProviderChoice::accepts_node_name("custom-provider"));
}

#[test]
fn choice_fallback_accepts_an_unboxed_node() {
    let parsed = parse_str::<DirectFallbackChoice>("custom-provider").unwrap();
    let DirectFallbackChoice::Other(node) = parsed;
    assert_eq!(node.name().value(), "custom-provider");
}

#[test]
fn explicit_choice_variants_take_precedence_over_the_fallback() {
    assert_eq!(
        parse_str::<ProviderChoice>(r#"aws region="us-east-1""#).unwrap(),
        ProviderChoice::Aws(AwsProvider {
            region: "us-east-1".to_string(),
        })
    );
}

#[test]
fn choice_fallback_roundtrip_keeps_unchanged_source_exact() {
    let source =
        "custom-provider   source=#\"local\"# {\n    // retained\n    option   enabled=#true\n}\n";
    let mut parsed = parse_str_roundtrip::<ProviderChoice>(source).unwrap();
    let ProviderChoice::Other(node) = parsed.value_mut() else {
        panic!("unmatched provider should use the fallback");
    };
    assert_eq!(node.name().value(), "custom-provider");

    assert_eq!(parsed.to_kdl().unwrap(), source);
}

#[test]
fn choice_fallback_roundtrip_applies_raw_node_changes() {
    let source = "custom-provider   source=#\"old\"#\n";
    let mut parsed = parse_str_roundtrip::<ProviderChoice>(source).unwrap();
    let ProviderChoice::Other(node) = parsed.value_mut() else {
        panic!("unmatched provider should use the fallback");
    };
    update_entry_value(
        &mut node.entries_mut()[0],
        KdlValue::String("new".to_string()),
    );

    assert_eq!(parsed.to_kdl().unwrap(), "custom-provider   source=new\n");
}

#[test]
fn fallback_children_do_not_claim_separately_modeled_nodes_during_updates() {
    let source =
        "providers {\n    version 1\n    aws region=\"old\"\n    custom-provider source=local\n}\n";
    let mut parsed = parse_str_roundtrip::<ProviderDocument>(source).unwrap();
    let ProviderChoice::Aws(provider) = &mut parsed.value_mut().providers[0] else {
        panic!("first provider should be the explicit aws variant");
    };
    provider.region = "new".to_string();

    let rendered = parsed.to_kdl().unwrap();
    assert!(rendered.contains("version 1"), "{rendered}");
    assert!(rendered.contains("aws region=\"new\""), "{rendered}");
    assert!(
        rendered.contains("custom-provider source=local"),
        "{rendered}"
    );
}

#[test]
fn fallback_children_do_not_claim_a_modeled_child_alias() {
    let source = "providers {\n    format-version 1\n    custom-provider source=local\n}\n";
    let mut parsed = parse_str_roundtrip::<ProviderDocument>(source).unwrap();
    let ProviderChoice::Other(provider) = &mut parsed.value_mut().providers[0] else {
        panic!("custom provider should use the fallback");
    };
    update_entry_value(
        &mut provider.entries_mut()[0],
        KdlValue::String("remote".to_string()),
    );

    let rendered = parsed.to_kdl().unwrap();
    assert!(rendered.contains("format-version 1"), "{rendered}");
    assert!(!rendered.contains("\n    version 1"), "{rendered}");
    assert!(
        rendered.contains("custom-provider source=remote"),
        "{rendered}"
    );
}

#[test]
fn choice_fallback_adds_a_wildcard_schema_branch() {
    let SchemaRef::Choice(choices) = ProviderChoice::schema_ref() else {
        panic!("KdlChoice should produce a choice schema");
    };
    assert_eq!(choices.len(), 2);
    let SchemaRef::Inline(fallback) = &choices[1] else {
        panic!("fallback should use an inline wildcard schema");
    };
    assert_eq!(fallback.name, None);
    assert_eq!(fallback.deny_unknown, None);
}
