use kdl_config::{parse_str, parse_str_roundtrip, to_kdl};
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
