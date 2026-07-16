use kdl_config::{
    FragmentSyntax, KdlNode, ParseConfig, RootMode, Value, parse_str, parse_str_roundtrip,
    parse_str_roundtrip_with_config, parse_str_with_config, render_node, render_node_with_config,
    to_kdl, to_kdl_document_with_config, to_kdl_with_config,
};

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "config")]
struct FromConfig {
    #[kdl(value)]
    r#from: Option<String>,
}

#[test]
fn quoted_from_is_a_literal_field_inside_a_fragment() {
    let parsed = parse_str_with_config::<FromConfig>(
        r#"
fragment "base" config {
    "from" "template"
}

config {
    with "base"
}
"#,
        &ParseConfig {
            fragment_syntax: FragmentSyntax::LegacyKeywords,
            ..ParseConfig::default()
        },
    )
    .expect("quoted from field should survive fragment expansion");

    assert_eq!(parsed.r#from.as_deref(), Some("template"));
}

#[test]
fn canonical_render_uses_bare_from_in_default_sigil_mode() {
    let config = FromConfig {
        r#from: Some("origin".to_string()),
    };

    let rendered = to_kdl(&config, "config");
    assert!(rendered.contains("from"), "{rendered}");
    assert!(!rendered.contains("\"from\""), "{rendered}");
    assert_eq!(
        parse_str::<FromConfig>(&rendered).expect("round trip"),
        config
    );
}

#[test]
fn round_trip_update_uses_bare_from_in_default_sigil_mode() {
    let mut round_trip =
        parse_str_roundtrip::<FromConfig>("config {}\n").expect("parse round-trip input");
    round_trip.value_mut().r#from = Some("origin".to_string());

    let rendered = round_trip.to_kdl().expect("render round-trip update");
    assert!(rendered.contains("from"), "{rendered}");
    assert!(!rendered.contains("\"from\""), "{rendered}");
    assert_eq!(
        parse_str::<FromConfig>(&rendered).expect("parse updated output"),
        FromConfig {
            r#from: Some("origin".to_string()),
        }
    );
}

#[test]
fn legacy_configured_render_and_update_quote_from_safely() {
    let config = FromConfig {
        r#from: Some("origin".to_string()),
    };
    let legacy = ParseConfig {
        fragment_syntax: FragmentSyntax::LegacyKeywords,
        ..ParseConfig::default()
    };
    let rendered = to_kdl_with_config(&config, "config", &legacy);
    assert!(rendered.contains("\"from\""), "{rendered}");
    assert_eq!(
        parse_str_with_config::<FromConfig>(&rendered, &legacy).unwrap(),
        config
    );

    let disabled = ParseConfig {
        expand_fragments: false,
        ..legacy.clone()
    };
    let rendered_disabled = to_kdl_with_config(&config, "config", &disabled);
    assert!(
        !rendered_disabled.contains("\"from\""),
        "{rendered_disabled}"
    );
    assert_eq!(
        parse_str_with_config::<FromConfig>(&rendered_disabled, &disabled).unwrap(),
        config
    );

    let document_config = ParseConfig {
        root_mode: RootMode::Document {
            name: "config".into(),
        },
        ..legacy.clone()
    };
    let rendered_document = to_kdl_document_with_config(&config, "config", &document_config);
    assert!(
        rendered_document.contains("\"from\""),
        "{rendered_document}"
    );
    assert_eq!(
        parse_str_with_config::<FromConfig>(&rendered_document, &document_config).unwrap(),
        config
    );

    let mut roundtrip =
        parse_str_roundtrip_with_config::<FromConfig>("config {}\n", &legacy).unwrap();
    roundtrip.value_mut().r#from = Some("origin".into());
    let rendered = roundtrip.to_kdl().unwrap();
    assert!(rendered.contains("\"from\""), "{rendered}");
    assert_eq!(
        parse_str_with_config::<FromConfig>(&rendered, &legacy).unwrap(),
        config
    );
}

#[test]
fn untyped_render_is_sigil_by_default_and_legacy_safe_when_configured() {
    let node = kdl_config::Node::named("from").with_arg(Value::String("origin".into()));
    assert_eq!(render_node(&node), "from \"origin\"");
    let legacy = ParseConfig {
        fragment_syntax: FragmentSyntax::LegacyKeywords,
        ..ParseConfig::default()
    };
    assert_eq!(
        render_node_with_config(&node, &legacy),
        "\"from\" \"origin\""
    );
}
