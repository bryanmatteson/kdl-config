use kdl_config::{KdlNode, parse_str, parse_str_roundtrip, to_kdl};

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "config")]
struct FromConfig {
    #[kdl(value)]
    r#from: Option<String>,
}

#[test]
fn quoted_from_is_a_literal_field_inside_a_fragment() {
    let parsed = parse_str::<FromConfig>(
        r#"
fragment "base" config {
    "from" "template"
}

config {
    with "base"
}
"#,
    )
    .expect("quoted from field should survive fragment expansion");

    assert_eq!(parsed.r#from.as_deref(), Some("template"));
}

#[test]
fn canonical_render_quotes_a_from_field_and_round_trips() {
    let config = FromConfig {
        r#from: Some("origin".to_string()),
    };

    let rendered = to_kdl(&config, "config");
    assert!(rendered.contains("\"from\" \"origin\""), "{rendered}");
    assert_eq!(
        parse_str::<FromConfig>(&rendered).expect("round trip"),
        config
    );
}

#[test]
fn round_trip_update_quotes_a_new_from_field() {
    let mut round_trip =
        parse_str_roundtrip::<FromConfig>("config {}\n").expect("parse round-trip input");
    round_trip.value_mut().r#from = Some("origin".to_string());

    let rendered = round_trip.to_kdl().expect("render round-trip update");
    assert!(rendered.contains("\"from\""), "{rendered}");
    assert_eq!(
        parse_str::<FromConfig>(&rendered).expect("parse updated output"),
        FromConfig {
            r#from: Some("origin".to_string()),
        }
    );
}
