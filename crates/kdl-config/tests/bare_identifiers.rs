use kdl_config::{ParseConfig, parse_str_roundtrip, to_kdl, to_kdl_with_config};

#[derive(Debug, Clone, PartialEq, kdl_config::KdlNode)]
#[kdl(node = "nested")]
struct Nested {
    #[kdl(attr)]
    kind: String,
    #[kdl(attr)]
    complex: String,
    #[kdl(value)]
    labels: Vec<String>,
}

#[derive(Debug, Clone, PartialEq, kdl_config::KdlNode)]
#[kdl(node = "config", bare_identifiers)]
struct Config {
    #[kdl(attr)]
    name: String,
    #[kdl(attr)]
    description: String,
    #[kdl(child)]
    nested: Nested,
}

#[derive(Debug, Clone, PartialEq, kdl_config::KdlNode)]
#[kdl(node = "field-identifiers")]
struct FieldIdentifiers {
    #[kdl(attr, identifier)]
    kind: String,
    #[kdl(attr)]
    description: String,
    #[kdl(attr, identifier)]
    complex: String,
    #[kdl(attr, identifier)]
    optional: Option<String>,
    #[kdl(value, identifier)]
    labels: Vec<String>,
}

#[derive(Debug, Clone, PartialEq, kdl_config::KdlNode)]
#[kdl(node = "optional-list")]
struct OptionalList {
    #[kdl(value, identifier)]
    labels: Option<Vec<String>>,
}

#[derive(Debug, Clone, PartialEq, kdl_config::KdlNode)]
#[kdl(node = "tagged-nested")]
struct TaggedNested {
    #[kdl(attr, identifier)]
    kind: String,
}

#[derive(Debug, Clone, PartialEq, kdl_config::KdlNode)]
#[kdl(node = "plain-root")]
struct PlainRoot {
    #[kdl(attr)]
    description: String,
    #[kdl(child)]
    nested: TaggedNested,
}

fn fixture() -> Config {
    Config {
        name: "web".to_string(),
        description: "kept".to_string(),
        nested: Nested {
            kind: "string".to_string(),
            complex: "list(string)".to_string(),
            labels: vec!["primary".to_string(), "two words".to_string()],
        },
    }
}

#[test]
fn root_tag_prefers_bare_legal_strings_recursively() {
    let rendered = to_kdl(&fixture(), "config");

    assert!(rendered.contains("description=kept"), "{rendered}");
    assert!(rendered.contains("name=web"), "{rendered}");
    assert!(rendered.contains("kind=string"), "{rendered}");
    assert!(rendered.contains("complex=\"list(string)\""), "{rendered}");
    assert!(
        rendered.contains("labels primary \"two words\""),
        "{rendered}"
    );

    let configured = to_kdl_with_config(&fixture(), "config", &ParseConfig::default());
    assert!(configured.contains("kind=string"), "{configured}");
}

#[test]
fn untagged_nested_type_keeps_ordinary_string_rendering() {
    let rendered = to_kdl(&fixture().nested, "nested");

    assert!(rendered.contains("kind=\"string\""), "{rendered}");
    assert!(
        rendered.contains("labels \"primary\" \"two words\""),
        "{rendered}"
    );
}

#[test]
fn root_tag_applies_during_roundtrip_updates() {
    let source = r#"config name="old" description="kept" {
    nested kind="old" complex="map(string)" {
        labels "old"
    }
}
"#;
    let mut parsed = parse_str_roundtrip::<Config>(source).unwrap();
    parsed.value_mut().name = "web".to_string();
    parsed.value_mut().nested.kind = "string".to_string();
    parsed.value_mut().nested.labels = vec!["primary".to_string()];

    let rendered = parsed.to_kdl().unwrap();
    assert!(rendered.contains("name=web"), "{rendered}");
    assert!(rendered.contains("description=kept"), "{rendered}");
    assert!(rendered.contains("kind=string"), "{rendered}");
    assert!(rendered.contains("complex=\"map(string)\""), "{rendered}");
    assert!(rendered.contains("labels primary"), "{rendered}");
}

#[test]
fn field_tag_only_changes_the_selected_string_fields() {
    let value = FieldIdentifiers {
        kind: "string".to_string(),
        description: "kept".to_string(),
        complex: "list(string)".to_string(),
        optional: Some("enabled".to_string()),
        labels: vec!["primary".to_string(), "two words".to_string()],
    };

    let rendered = to_kdl(&value, "field-identifiers");
    assert!(rendered.contains("kind=string"), "{rendered}");
    assert!(rendered.contains("description=\"kept\""), "{rendered}");
    assert!(rendered.contains("complex=\"list(string)\""), "{rendered}");
    assert!(rendered.contains("optional=enabled"), "{rendered}");
    assert!(
        rendered.contains("labels primary \"two words\""),
        "{rendered}"
    );

    let configured = to_kdl_with_config(&value, "field-identifiers", &ParseConfig::default());
    assert!(configured.contains("kind=string"), "{configured}");
    assert!(configured.contains("description=\"kept\""), "{configured}");
    assert!(
        configured.contains("labels primary \"two words\""),
        "{configured}"
    );
}

#[test]
fn field_tag_applies_during_roundtrip_updates() {
    let source = r#"field-identifiers kind="old" description="kept" complex="map(string)" optional="old" {
    labels "old"
}
"#;
    let mut parsed = parse_str_roundtrip::<FieldIdentifiers>(source).unwrap();
    parsed.value_mut().kind = "string".to_string();
    parsed.value_mut().description = "still prose".to_string();
    parsed.value_mut().optional = Some("enabled".to_string());
    parsed.value_mut().labels = vec!["primary".to_string(), "two words".to_string()];

    let rendered = parsed.to_kdl().unwrap();
    assert!(rendered.contains("kind=string"), "{rendered}");
    assert!(
        rendered.contains("description=\"still prose\""),
        "{rendered}"
    );
    assert!(rendered.contains("optional=enabled"), "{rendered}");
    assert!(
        rendered.contains("labels primary \"two words\""),
        "{rendered}"
    );
}

#[test]
fn field_tag_supports_optional_vectors_and_nested_types() {
    let present = OptionalList {
        labels: Some(vec!["primary".to_string(), "two words".to_string()]),
    };
    let absent = OptionalList { labels: None };
    let nested = PlainRoot {
        description: "kept".to_string(),
        nested: TaggedNested {
            kind: "string".to_string(),
        },
    };

    let present = to_kdl(&present, "optional-list");
    assert!(
        present.contains("labels primary \"two words\""),
        "{present}"
    );
    let absent = to_kdl(&absent, "optional-list");
    assert!(!absent.contains("labels"), "{absent}");

    let nested = to_kdl(&nested, "plain-root");
    assert!(nested.contains("description=\"kept\""), "{nested}");
    assert!(nested.contains("kind=string"), "{nested}");
}
