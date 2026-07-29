use kdl_config::loader::{KdlLoader, LayerInput};
use kdl_config::{
    FragmentSyntax, KdlDecode, KdlNode, ParseConfig, RootMode, parse_config,
    parse_config_with_config, parse_node, parse_node_with_config, parse_str, parse_str_roundtrip,
    parse_str_roundtrip_with_config, parse_str_with_config,
};

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "from")]
struct FromRef {
    #[kdl(attr)]
    value: String,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "lifecycle")]
struct Lifecycle {
    #[kdl(attr, name = "prevent-destroy")]
    prevent_destroy: bool,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "artifact.binary")]
struct ArtifactBinary {
    #[kdl(positional = 0)]
    name: String,
    #[kdl(attr)]
    provider: String,
    #[kdl(attr)]
    target: String,
    #[kdl(child)]
    r#from: FromRef,
    #[kdl(child)]
    lifecycle: Lifecycle,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "machina")]
struct MachinaDocument {
    #[kdl(children, name = "artifact.binary")]
    artifacts: Vec<ArtifactBinary>,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "machina", fragments = false)]
struct FragmentFreeMachinaDocument {
    #[kdl(children, name = "artifact.binary")]
    artifacts: Vec<ArtifactBinary>,
}

const ARTIFACT: &str = r#"artifact.binary "machina-hostd" provider="provider.artifact.local-cas" target="linux-amd64-gnu" {
    from value="rust.binary.machina-hostd/binary"
    lifecycle prevent-destroy=#true
}
"#;

fn fragments_disabled(root_mode: RootMode) -> ParseConfig {
    ParseConfig {
        expand_fragments: false,
        root_mode,
        ..ParseConfig::default()
    }
}

fn assert_artifact(artifacts: &[ArtifactBinary], target: &str) {
    assert_eq!(artifacts.len(), 1);
    let artifact = &artifacts[0];
    assert_eq!(artifact.name, "machina-hostd");
    assert_eq!(artifact.provider, "provider.artifact.local-cas");
    assert_eq!(artifact.target, target);
    assert_eq!(artifact.r#from.value, "rust.binary.machina-hostd/binary");
    assert!(artifact.lifecycle.prevent_destroy);
}

#[test]
fn sigil_fragment_expansion_is_enabled_by_default_and_preserves_from() {
    assert!(ParseConfig::default().expand_fragments);
    assert_eq!(
        ParseConfig::default().fragment_syntax,
        FragmentSyntax::Sigil
    );

    let input = format!("machina {{\n{ARTIFACT}}}\n");
    let parsed = parse_str::<MachinaDocument>(&input).expect("bare from is ordinary in sigil mode");
    assert_artifact(&parsed.artifacts, "linux-amd64-gnu");

    let legacy = ParseConfig {
        fragment_syntax: FragmentSyntax::LegacyKeywords,
        ..ParseConfig::default()
    };
    let err = parse_str_with_config::<MachinaDocument>(&input, &legacy)
        .expect_err("bare from remains a directive in explicit legacy mode");
    assert!(
        err.to_string()
            .contains("from nodes must have a fragment name argument"),
        "{err}"
    );
}

#[test]
fn disabling_fragments_preserves_bare_from_for_typed_decode() {
    let input = format!("machina {{\n{ARTIFACT}}}\n");
    let parsed: MachinaDocument =
        parse_str_with_config(&input, &fragments_disabled(RootMode::Strict)).unwrap();
    assert_artifact(&parsed.artifacts, "linux-amd64-gnu");
}

#[test]
fn disabling_fragments_works_with_document_root_mode() {
    let config = fragments_disabled(RootMode::Document {
        name: "machina".to_string(),
    });
    let parsed: MachinaDocument = parse_str_with_config(ARTIFACT, &config).unwrap();
    assert_artifact(&parsed.artifacts, "linux-amd64-gnu");
}

#[test]
fn derive_attribute_disables_fragments_for_typed_entry_points() {
    const { assert!(!FragmentFreeMachinaDocument::EXPAND_FRAGMENTS) };
    let input = format!("machina {{\n{ARTIFACT}}}\n");

    let parsed: FragmentFreeMachinaDocument = parse_str(&input).unwrap();
    assert_artifact(&parsed.artifacts, "linux-amd64-gnu");

    let document_config = ParseConfig {
        root_mode: RootMode::Document {
            name: "machina".to_string(),
        },
        ..ParseConfig::default()
    };
    let document: FragmentFreeMachinaDocument =
        parse_str_with_config(ARTIFACT, &document_config).unwrap();
    assert_artifact(&document.artifacts, "linux-amd64-gnu");

    let mut round_trip = parse_str_roundtrip::<FragmentFreeMachinaDocument>(&input).unwrap();
    round_trip.value_mut().artifacts[0].target = "linux-arm64-gnu".to_string();
    let rendered = round_trip.to_kdl_fragment_aware().unwrap();
    assert!(rendered.contains("from value=\"rust.binary.machina-hostd/binary\""));

    let loader = KdlLoader::new().add_input(LayerInput::text("machina", input));
    let loaded: FragmentFreeMachinaDocument = loader.load().unwrap();
    assert_artifact(&loaded.artifacts, "linux-amd64-gnu");
}

#[test]
fn raw_parse_helpers_honor_fragment_config() {
    let input = "config { from value=\"producer/output\" }";
    let config = fragments_disabled(RootMode::Strict);

    assert!(parse_config(input).is_ok());
    let legacy = ParseConfig {
        fragment_syntax: FragmentSyntax::LegacyKeywords,
        ..ParseConfig::default()
    };
    assert!(parse_config_with_config(input, &legacy).is_err());
    let document = parse_config_with_config(input, &config).unwrap();
    let from = document
        .child("config")
        .and_then(|root| root.child("from"))
        .expect("bare from child is preserved");
    assert_eq!(
        from.attr("value").unwrap().as_str(),
        Some("producer/output")
    );

    assert!(parse_node(input).is_ok());
    assert!(parse_node_with_config(input, &legacy).is_err());
    let node = parse_node_with_config(input, &config).unwrap();
    assert!(node.child("from").is_some());
}

#[test]
fn round_trip_and_fragment_aware_render_honor_disabled_fragments() {
    let input = format!("machina {{\n{ARTIFACT}}}\n");
    let config = fragments_disabled(RootMode::Strict);
    let mut round_trip =
        parse_str_roundtrip_with_config::<MachinaDocument>(&input, &config).unwrap();
    round_trip.value_mut().artifacts[0].target = "linux-arm64-gnu".to_string();

    let rendered = round_trip.to_kdl_fragment_aware().unwrap();
    assert!(rendered.contains("from value=\"rust.binary.machina-hostd/binary\""));
    let reparsed: MachinaDocument = parse_str_with_config(&rendered, &config).unwrap();
    assert_artifact(&reparsed.artifacts, "linux-arm64-gnu");
}

#[test]
fn layered_loader_honors_disabled_fragments_during_source_parse() {
    let input = format!("machina {{\n{ARTIFACT}}}\n");
    let config = fragments_disabled(RootMode::Strict);
    let loader = KdlLoader::new().add_input(LayerInput::text("machina", input));

    let layers = loader.load_layers_with_config(&config).unwrap();
    assert!(
        layers[0]
            .child("machina")
            .and_then(|root| root.child("artifact.binary"))
            .and_then(|artifact| artifact.child("from"))
            .is_some()
    );

    let parsed: MachinaDocument = loader.load_with_config(&config).unwrap();
    assert_artifact(&parsed.artifacts, "linux-amd64-gnu");
}
