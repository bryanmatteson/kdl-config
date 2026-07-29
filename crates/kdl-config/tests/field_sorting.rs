use kdl_config::{KdlNode, ParseConfig, to_kdl, to_kdl_with_config};

#[derive(Debug, Clone, PartialEq, KdlNode)]
struct Child {
    #[kdl(attr)]
    count: i64,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "config")]
struct DefaultConfig {
    #[kdl(attr)]
    zebra: String,
    #[kdl(attr)]
    alpha: String,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "config", sort = "canonical")]
struct CanonicalConfig {
    #[kdl(attr)]
    zebra: String,
    #[kdl(child, name = "zeta")]
    zeta: Child,
    #[kdl(attr)]
    alpha: String,
    #[kdl(value)]
    beta: String,
    #[kdl(child, name = "alpha-node")]
    alpha_node: Child,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "config", sort = "declaration")]
struct DeclarationConfig {
    #[kdl(attr)]
    zebra: String,
    #[kdl(child, name = "zeta")]
    zeta: Child,
    #[kdl(attr)]
    alpha: String,
    #[kdl(value)]
    beta: String,
    #[kdl(child, name = "alpha-node")]
    alpha_node: Child,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "config", sort = "lexicographical")]
struct LexicographicalConfig {
    #[kdl(attr)]
    zebra: String,
    #[kdl(child, name = "zeta")]
    zeta: Child,
    #[kdl(attr)]
    alpha: String,
    #[kdl(value)]
    beta: String,
    #[kdl(child, name = "alpha-node")]
    alpha_node: Child,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "input", sort = "declaration")]
struct InlineGroupOrder {
    #[kdl(flag)]
    required: bool,
    #[kdl(attr, name = "type")]
    ty: String,
}

fn child(count: i64) -> Child {
    Child { count }
}

macro_rules! config {
    ($ty:ident) => {
        $ty {
            zebra: "last".to_string(),
            zeta: child(3),
            alpha: "first".to_string(),
            beta: "middle".to_string(),
            alpha_node: child(1),
        }
    };
}

#[test]
fn canonical_order_remains_the_compatibility_default() {
    assert_eq!(
        to_kdl(
            &DefaultConfig {
                zebra: "last".to_string(),
                alpha: "first".to_string(),
            },
            "config",
        ),
        "config alpha=\"first\" zebra=\"last\""
    );

    let explicit = to_kdl(&config!(CanonicalConfig), "config");
    assert_eq!(
        explicit,
        "config alpha=\"first\" zebra=\"last\" {\n    beta \"middle\"\n    alpha-node count=1\n    zeta count=3\n}"
    );
}

#[test]
fn declaration_order_follows_rust_fields_at_each_structural_level() {
    let config = config!(DeclarationConfig);
    let expected = "config zebra=\"last\" alpha=\"first\" {\n    zeta count=3\n    beta \"middle\"\n    alpha-node count=1\n}";

    assert_eq!(to_kdl(&config, "config"), expected);
    assert_eq!(
        to_kdl_with_config(&config, "config", &ParseConfig::default()),
        expected
    );
}

#[test]
fn lexicographical_order_sorts_all_named_fields() {
    let config = config!(LexicographicalConfig);
    let expected = "config alpha=\"first\" zebra=\"last\" {\n    alpha-node count=1\n    beta \"middle\"\n    zeta count=3\n}";

    assert_eq!(to_kdl(&config, "config"), expected);
    assert_eq!(
        to_kdl_with_config(&config, "config", &ParseConfig::default()),
        expected
    );
}

#[test]
fn flags_follow_keyed_attributes() {
    assert_eq!(
        to_kdl(
            &InlineGroupOrder {
                required: true,
                ty: "list(string)".to_string(),
            },
            "input",
        ),
        r#"input type="list(string)" required"#
    );
}
