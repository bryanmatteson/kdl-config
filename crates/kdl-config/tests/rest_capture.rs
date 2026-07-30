use std::collections::BTreeMap;

use kdl_config::{
    KdlNode, Value, parse_str, parse_str_roundtrip, render_captured_node,
    schema::{KdlSchema, SchemaRegistry},
    to_kdl,
};

fn is_false(value: &bool) -> bool {
    !*value
}

#[derive(Debug, Clone, PartialEq, kdl_config::KdlNode)]
#[kdl(node = "lifecycle", sort = "declaration", deny_unknown)]
struct Lifecycle {
    #[kdl(attr)]
    mode: String,
    #[kdl(attr, default, skip_serializing_if = "is_false")]
    prevent_destroy: bool,
    #[kdl(value, default)]
    ignore_changes: Vec<String>,
    #[kdl(rest_attrs)]
    extra: BTreeMap<String, Value>,
    #[kdl(rest_children)]
    extra_blocks: Vec<KdlNode>,
}

#[derive(Debug, kdl_config::KdlNode)]
#[kdl(node = "attrs", deny_unknown)]
struct AttrResidualOnly {
    #[kdl(rest_attrs)]
    extra: BTreeMap<String, Value>,
}

#[derive(Debug, kdl_config::KdlNode)]
#[kdl(node = "children", deny_unknown)]
struct ChildResidualOnly {
    #[kdl(rest_children)]
    extra: Vec<KdlNode>,
}

#[derive(Debug, Clone, PartialEq, kdl_config::KdlNode)]
#[kdl(node = "surfaces", deny_unknown)]
struct AllCaptureSurfaces {
    #[kdl(attr, positional = "rest", identifier)]
    extra_args: Vec<String>,
    #[kdl(rest_attrs)]
    extra_attrs: BTreeMap<String, Value>,
    #[kdl(rest_children)]
    extra_children: Vec<KdlNode>,
}

#[test]
fn captures_only_unclaimed_keyed_attrs_and_children() {
    let lifecycle = parse_str::<Lifecycle>(
        r#"lifecycle mode=managed future=one future=two count=2 prevent_destroy {
    ignore_changes "tags"
    precondition enabled=#true {
        condition "ready"
    }
}"#,
    )
    .unwrap();

    assert!(lifecycle.prevent_destroy);
    assert_eq!(lifecycle.ignore_changes, ["tags"]);
    assert_eq!(lifecycle.extra.get("count"), Some(&Value::Int(2)));
    assert_eq!(
        lifecycle.extra.get("future"),
        Some(&Value::Array(vec![
            Value::String("one".to_string()),
            Value::String("two".to_string()),
        ]))
    );
    assert_eq!(lifecycle.extra_blocks.len(), 1);
    assert_eq!(lifecycle.extra_blocks[0].name().value(), "precondition");
}

#[test]
fn each_residual_field_claims_only_its_own_surface() {
    assert!(parse_str::<AttrResidualOnly>("attrs future=1").is_ok());
    assert!(parse_str::<AttrResidualOnly>("attrs { future }").is_err());

    assert!(parse_str::<ChildResidualOnly>("children { future }").is_ok());
    assert!(parse_str::<ChildResidualOnly>("children future=1").is_err());

    assert!(parse_str::<Lifecycle>("lifecycle unexpected").is_err());
}

#[test]
fn positional_rest_completes_the_three_capture_surfaces() {
    let captured = parse_str::<AllCaptureSurfaces>(
        r#"surfaces future_flag "two words" count=2 {
    future_block enabled=#true
}"#,
    )
    .unwrap();

    assert_eq!(captured.extra_args, ["future_flag", "two words"]);
    assert_eq!(captured.extra_attrs.get("count"), Some(&Value::Int(2)));
    assert_eq!(captured.extra_children.len(), 1);
    assert_eq!(
        to_kdl(&captured, "surfaces"),
        "surfaces future_flag \"two words\" count=2 {\n    future_block enabled=#true\n}"
    );
}

#[test]
fn positional_rest_roundtrip_retains_bare_identifier_arguments() {
    let source = "surfaces future_flag count=2 {\n    future_block enabled=#true\n}\n";
    let mut parsed = parse_str_roundtrip::<AllCaptureSurfaces>(source).unwrap();
    parsed
        .value_mut()
        .extra_attrs
        .insert("count".to_string(), Value::Int(3));

    let rendered = parsed.to_kdl().unwrap();
    assert!(
        rendered.starts_with("surfaces future_flag count=3"),
        "{rendered}"
    );
    assert!(
        rendered.contains("future_block enabled=#true"),
        "{rendered}"
    );
}

#[test]
fn canonical_render_places_sorted_extras_after_modeled_fields() {
    let lifecycle = Lifecycle {
        mode: "managed".to_string(),
        prevent_destroy: true,
        ignore_changes: vec!["tags".to_string()],
        extra: BTreeMap::from([
            ("zeta".to_string(), Value::Int(2)),
            ("alpha".to_string(), Value::String("first".to_string())),
        ]),
        extra_blocks: vec![
            "precondition condition=ready".parse().unwrap(),
            "postcondition condition=healthy".parse().unwrap(),
        ],
    };

    assert_eq!(
        to_kdl(&lifecycle, "lifecycle"),
        "lifecycle mode=\"managed\" alpha=\"first\" zeta=2 prevent_destroy {\n    ignore_changes \"tags\"\n    precondition condition=ready\n    postcondition condition=healthy\n}"
    );
}

#[test]
fn schema_allows_the_residual_surface() {
    let mut registry = SchemaRegistry::default();
    Lifecycle::register_definitions(&mut registry);
    assert_eq!(registry.definitions["Lifecycle"].deny_unknown, Some(false));
}

#[test]
fn roundtrip_keeps_unchanged_captured_subtrees_byte_exact() {
    let source = r##"lifecycle mode="old" future=(kind)#"value"# {
    ignore_changes "tags"
    // retained with the captured block
    precondition   enabled=#true   {
        condition #"ready"#
    }
}
"##;
    let captured = r##"    // retained with the captured block
    precondition   enabled=#true   {
        condition #"ready"#
    }
"##;
    let mut parsed = parse_str_roundtrip::<Lifecycle>(source).unwrap();
    assert_eq!(
        render_captured_node(&parsed.value().extra_blocks[0]),
        "precondition enabled=#true {\n    condition ready\n}"
    );

    parsed.value_mut().mode = "new".to_string();
    let rendered = parsed.to_kdl().unwrap();

    assert!(rendered.contains("mode=\"new\""), "{rendered}");
    assert!(rendered.contains(captured), "{rendered}");
    assert!(rendered.contains("future=(kind)#\"value\"#"), "{rendered}");
}

#[test]
fn roundtrip_updates_only_changed_residual_values() {
    let source =
        "lifecycle mode=\"old\" keep=\"quoted\" remove=1 {\n    precondition value=\"old\"\n}\n";
    let mut parsed = parse_str_roundtrip::<Lifecycle>(source).unwrap();
    parsed.value_mut().extra.remove("remove");
    parsed
        .value_mut()
        .extra
        .insert("added".to_string(), Value::Bool(true));
    let mut changed = kdl_config::value_to_kdl_entry(&Value::String("new".to_string()));
    changed.set_name(Some("value"));
    parsed.value_mut().extra_blocks[0].entries_mut()[0] = changed;

    let rendered = parsed.to_kdl().unwrap();
    assert!(rendered.contains("keep=\"quoted\""), "{rendered}");
    assert!(!rendered.contains("remove="), "{rendered}");
    assert!(rendered.contains("added=#true"), "{rendered}");
    assert!(
        rendered.contains("precondition value=\"new\""),
        "{rendered}"
    );
}
