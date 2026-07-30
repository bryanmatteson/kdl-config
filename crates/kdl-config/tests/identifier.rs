use std::collections::BTreeMap;

use kdl_config::{
    FromKdlValue, Identifier, KdlNode, KdlValue, LenientIdentifier, Scalar, parse_str,
    parse_str_roundtrip, to_kdl,
};

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "config")]
struct IdentifierConfig {
    #[kdl(attr)]
    mode: Identifier,
    #[kdl(value)]
    backend: Identifier,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "node")]
struct IdentifierRegistryEntry {
    #[kdl(attr)]
    description: String,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "config")]
struct IdentifierRegistryConfig {
    #[kdl(registry, container = "node")]
    nodes: BTreeMap<Identifier, IdentifierRegistryEntry>,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "config")]
struct IdentifierRegistryVecConfig {
    #[kdl(registry, container = "node")]
    nodes: Vec<(Identifier, IdentifierRegistryEntry)>,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "input")]
struct LenientIdentifierConfig {
    #[kdl(attr, name = "type")]
    ty: LenientIdentifier,
    #[kdl(value)]
    source: LenientIdentifier,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "config")]
struct LenientIdentifierRegistryConfig {
    #[kdl(registry, container = "node")]
    nodes: BTreeMap<LenientIdentifier, IdentifierRegistryEntry>,
}

#[test]
fn identifier_renders_bare_in_every_scalar_shape() {
    let identifier = Identifier::new("alpha-beta_1").unwrap();
    assert_eq!(to_kdl(&identifier, "kind"), "kind alpha-beta_1");
    assert_eq!(
        to_kdl(&Scalar::new(identifier.clone()), "kind"),
        "kind alpha-beta_1"
    );

    let config = IdentifierConfig {
        mode: identifier,
        backend: Identifier::new("local").unwrap(),
    };
    assert_eq!(
        to_kdl(&config, "config"),
        "config mode=alpha-beta_1 {\n    backend local\n}"
    );

    for value in ["über", "+target", ".profile", "has.dot"] {
        let identifier = Identifier::new(value).unwrap();
        let rendered = to_kdl(&identifier, "kind");
        assert_eq!(rendered, format!("kind {value}"));
        assert_eq!(parse_str::<Identifier>(&rendered).unwrap().as_str(), value);
    }
}

#[test]
fn identifier_decodes_bare_or_quoted_but_rejects_non_identifiers() {
    let bare = parse_str::<IdentifierConfig>("config mode=fast { backend local }").unwrap();
    assert_eq!(bare.mode.as_str(), "fast");
    assert_eq!(bare.backend.as_str(), "local");

    let quoted =
        parse_str::<IdentifierConfig>(r#"config mode="fast" { backend "local" }"#).unwrap();
    assert_eq!(quoted, bare);

    assert!(parse_str::<IdentifierConfig>(r#"config mode="two words" { backend local }"#).is_err());
    assert!(Identifier::from_value(&KdlValue::Integer(1)).is_none());
}

#[test]
fn lenient_identifier_uses_bare_or_quoted_syntax_as_needed() {
    let config = LenientIdentifierConfig {
        ty: LenientIdentifier::new("string"),
        source: LenientIdentifier::new("./modules/networking"),
    };

    let rendered = to_kdl(&config, "input");
    assert_eq!(
        rendered,
        "input type=string {\n    source \"./modules/networking\"\n}"
    );
    assert_eq!(
        parse_str::<LenientIdentifierConfig>(&rendered).unwrap(),
        config
    );

    let quoted =
        parse_str::<LenientIdentifierConfig>(r#"input type="string" { source "list(string)" }"#)
            .unwrap();
    assert_eq!(quoted.ty.as_str(), "string");
    assert_eq!(quoted.source.as_str(), "list(string)");
    assert_eq!(
        to_kdl(&quoted, "input"),
        "input type=string {\n    source \"list(string)\"\n}"
    );
}

#[test]
fn lenient_identifier_registry_keys_choose_their_wire_syntax() {
    let nodes = BTreeMap::from([
        (
            LenientIdentifier::new("./external"),
            IdentifierRegistryEntry {
                description: "quoted".to_string(),
            },
        ),
        (
            LenientIdentifier::new("local"),
            IdentifierRegistryEntry {
                description: "bare".to_string(),
            },
        ),
    ]);
    let config = LenientIdentifierRegistryConfig { nodes };

    let rendered = to_kdl(&config, "config");
    assert_eq!(
        rendered,
        "config {\n    node \"./external\" description=\"quoted\"\n    node local description=\"bare\"\n}"
    );
    assert_eq!(
        parse_str::<LenientIdentifierRegistryConfig>(&rendered).unwrap(),
        config
    );
}

#[test]
fn identifier_roundtrip_updates_remove_quotes() {
    let source = "config mode=\"old\" {\n    backend \"remote\"\n}\n";
    let mut parsed = parse_str_roundtrip::<IdentifierConfig>(source).unwrap();
    parsed.value_mut().mode = Identifier::new("new-mode").unwrap();
    parsed.value_mut().backend = Identifier::new("local").unwrap();

    let rendered = parsed.to_kdl().unwrap();
    assert!(rendered.contains("mode=new-mode"));
    assert!(rendered.contains("backend local"));
    assert!(!rendered.contains("\"new-mode\""));
    assert!(!rendered.contains("\"local\""));

    let reparsed = parse_str::<IdentifierConfig>(&rendered).unwrap();
    assert_eq!(reparsed, *parsed.value());
}

#[test]
fn identifier_registry_keys_render_bare() {
    let mut nodes = BTreeMap::new();
    nodes.insert(
        Identifier::new("n_23a6d70e").unwrap(),
        IdentifierRegistryEntry {
            description: "kept".to_string(),
        },
    );
    let config = IdentifierRegistryConfig { nodes };

    assert_eq!(
        to_kdl(&config, "config"),
        "config {\n    node n_23a6d70e description=\"kept\"\n}"
    );

    let parsed = parse_str::<IdentifierRegistryConfig>(
        "config { node \"n_23a6d70e\" description=\"kept\" }",
    )
    .unwrap();
    assert_eq!(parsed, config);
    assert_eq!(
        to_kdl(&parsed, "config"),
        "config {\n    node n_23a6d70e description=\"kept\"\n}"
    );
}

#[test]
fn identifier_registry_roundtrip_updates_remove_key_quotes() {
    let source = "config {\n    node \"n_23a6d70e\" description=\"old\"\n}\n";
    let mut parsed = parse_str_roundtrip::<IdentifierRegistryConfig>(source).unwrap();
    parsed
        .value_mut()
        .nodes
        .get_mut(&Identifier::new("n_23a6d70e").unwrap())
        .unwrap()
        .description = "kept".to_string();

    let rendered = parsed.to_kdl().unwrap();
    assert!(
        rendered.contains("node n_23a6d70e description=\"kept\""),
        "{rendered}"
    );
    assert!(!rendered.contains("\"n_23a6d70e\""));
}

#[test]
fn identifier_registry_vec_keys_render_bare_in_declaration_order() {
    let config = IdentifierRegistryVecConfig {
        nodes: vec![
            (
                Identifier::new("r_web").unwrap(),
                IdentifierRegistryEntry {
                    description: "first".to_string(),
                },
            ),
            (
                Identifier::new("d_ami").unwrap(),
                IdentifierRegistryEntry {
                    description: "second".to_string(),
                },
            ),
        ],
    };

    assert_eq!(
        to_kdl(&config, "config"),
        "config {\n    node r_web description=\"first\"\n    node d_ami description=\"second\"\n}"
    );
}
