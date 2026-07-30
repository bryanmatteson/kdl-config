use std::path::PathBuf;

use kdl_config::loader::{KdlLoader, LayerInput, load_kdl_file, load_kdl_file_with_config};
use kdl_config::{
    FragmentSyntax, KdlDocument, KdlNode, KdlValue, ParseConfig, RootMode, Value, expand_fragments,
    parse_config, parse_config_with_config, parse_file, parse_file_roundtrip,
    parse_file_roundtrip_with_config, parse_file_with_config,
};

fn legacy() -> ParseConfig {
    ParseConfig {
        fragment_syntax: FragmentSyntax::LegacyKeywords,
        ..ParseConfig::default()
    }
}

#[test]
fn sigil_splices_header_properties_positionals_and_children() {
    let input = r#"
&frag source local provider=cas {
    chunking max-size=1500
}

source app *frag provider=remote {
    from value="rust.binary.app/binary"
}
"#;
    let root = parse_config(input).unwrap();
    let source = root.child("source").unwrap();
    assert_eq!(source.arg(0), Some(&Value::String("app".into())));
    assert_eq!(source.arg(1), Some(&Value::String("local".into())));
    assert_eq!(
        source.attr("provider"),
        Some(&Value::String("remote".into()))
    );
    assert!(source.child("chunking").is_some());
    assert!(source.child("from").is_some());
}

#[test]
fn multiple_splats_are_left_to_right_and_local_wins() {
    let input = r#"
&one source first mode=one
&two source second mode=two
source app *one *two mode=local
"#;
    let root = parse_config(input).unwrap();
    let source = root.child("source").unwrap();
    assert_eq!(source.args().len(), 3);
    assert_eq!(source.attr("mode"), Some(&Value::String("local".into())));
}

#[test]
fn splat_after_local_property_is_rejected() {
    let error = parse_config("&frag source mode=base\nsource app mode=local *frag\n")
        .expect_err("invalid marker ordering");
    assert!(error.to_string().contains("before local properties"));
}

#[test]
fn local_positionals_after_a_splat_are_rejected() {
    let error = parse_config("&defaults source local\nsource app *defaults late\n")
        .expect_err("identity positionals belong before splats");
    assert!(
        error
            .to_string()
            .contains("must appear before fragment splats")
    );
}

#[test]
fn quoted_sigils_and_directives_are_literals() {
    let root = parse_config(
        r#"source "*frag" {
            "@unset" "mode"
            "@arg" 0 value
            "@import" "elsewhere.kdl"
            "&frag" source
        }"#,
    )
    .unwrap();
    let source = root.child("source").unwrap();
    assert_eq!(source.arg(0), Some(&Value::String("*frag".into())));
    assert_eq!(source.children().len(), 4);
}

#[test]
fn unset_and_arg_apply_to_the_final_expanded_header() {
    let root = parse_config(
        r#"
&frag source kind path mode=base other=kept
source app *frag {
    @unset mode
    @arg 1 changed
    @arg 2
}
"#,
    )
    .unwrap();
    let source = root.child("source").unwrap();
    assert_eq!(
        source.args(),
        &[Value::String("app".into()), Value::String("changed".into())]
    );
    assert!(source.attr("mode").is_none());
    assert_eq!(source.attr("other"), Some(&Value::String("kept".into())));
}

#[test]
fn unset_removes_only_inherited_properties_not_local_overrides() {
    let root = parse_config(
        "&defaults source mode=base\nsource app *defaults mode=local { @unset mode }\n",
    )
    .unwrap();
    assert_eq!(
        root.child("source").unwrap().attr("mode"),
        Some(&Value::String("local".into()))
    );
}

#[test]
fn unused_declarations_still_reject_nested_registry_directives() {
    let import_error =
        parse_config("&unused source { wrapper { @import \"shared.kdl\" } }\nsource app\n")
            .unwrap_err();
    assert!(import_error.to_string().contains("only at the top level"));

    let declaration_error =
        parse_config("&unused source { wrapper { &nested source } }\nsource app\n").unwrap_err();
    assert!(
        declaration_error
            .to_string()
            .contains("only at the top level")
    );

    parse_config(
        "&unused source { wrapper { \"@import\" \"literal\"; \"&nested\" source } }\nsource app\n",
    )
    .expect("quoted directive-shaped nodes remain literal");
}

#[test]
fn repeated_fragment_properties_keep_groups_and_precedence() {
    let mut document: KdlDocument = r#"
&one source tag=a tag=b
&two source tag=c tag=d
source first *one
source second *one *two
source third *one tag=local-a tag=local-b
"#
    .parse()
    .unwrap();
    expand_fragments(&mut document, None).unwrap();

    let tags = |node: &kdl_config::KdlNode| {
        node.entries()
            .iter()
            .filter(|&entry| entry.name().is_some_and(|name| name.value() == "tag"))
            .map(|entry| entry.value().clone())
            .collect::<Vec<_>>()
    };
    assert_eq!(
        tags(&document.nodes()[0]),
        vec![KdlValue::String("a".into()), KdlValue::String("b".into())]
    );
    assert_eq!(
        tags(&document.nodes()[1]),
        vec![KdlValue::String("c".into()), KdlValue::String("d".into())]
    );
    assert_eq!(
        tags(&document.nodes()[2]),
        vec![
            KdlValue::String("local-a".into()),
            KdlValue::String("local-b".into())
        ]
    );
}

#[test]
fn same_name_children_deep_merge_headers_and_type_annotations() {
    let mut document: KdlDocument = r#"
&defaults source { (base)lifecycle mode=base }
source app *defaults { (local)lifecycle mode=local }
"#
    .parse()
    .unwrap();
    expand_fragments(&mut document, None).unwrap();
    let lifecycle: Vec<_> = document.nodes()[0]
        .children()
        .unwrap()
        .nodes()
        .iter()
        .filter(|node| node.name().value() == "lifecycle")
        .collect();
    assert_eq!(lifecycle.len(), 1);
    assert_eq!(
        lifecycle[0].get("mode"),
        Some(&KdlValue::String("local".into()))
    );
    assert_eq!(lifecycle[0].ty().map(|ty| ty.value()), Some("local"));
}

#[test]
fn nested_fragment_composition_and_recursion() {
    let root =
        parse_config("&base source local\n&all source *base mode=full\nsource app *all\n").unwrap();
    assert_eq!(root.child("source").unwrap().args().len(), 2);

    let error = parse_config("&a source *b\n&b source *a\nsource app *a\n")
        .expect_err("recursive fragments");
    assert!(
        error
            .to_string()
            .contains("source::a -> source::b -> source::a")
    );
}

#[test]
fn legacy_keywords_are_opt_in() {
    let input = "fragment code source local\nsource app { with code }\n";
    let root = parse_config_with_config(input, &legacy()).unwrap();
    assert_eq!(root.child("source").unwrap().args().len(), 2);
}

#[test]
fn disabled_preprocessing_leaves_all_syntax_ordinary() {
    let config = ParseConfig {
        expand_fragments: false,
        ..ParseConfig::default()
    };
    let root = parse_config_with_config(
        "@import missing.kdl\n&frag source\nsource app *frag { from value }\n",
        &config,
    )
    .unwrap();
    assert_eq!(root.children().len(), 3);
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "source")]
struct TypedSource {
    #[kdl(positional = 0)]
    name: String,
    #[kdl(attr)]
    provider: String,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "source")]
struct RoundTripSource {
    #[kdl(positional = 0)]
    name: String,
    #[kdl(positional = 1)]
    kind: Option<String>,
    #[kdl(attr)]
    provider: Option<String>,
    #[kdl(child)]
    from: Option<FromNode>,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "from")]
struct FromNode {
    #[kdl(attr)]
    value: String,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "source")]
struct RepeatedPropSource {
    #[kdl(positional = 0)]
    name: String,
    #[kdl(attr, render = "attr")]
    tag: Vec<String>,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "source")]
struct MultiPosSource {
    #[kdl(positional = 0)]
    name: String,
    #[kdl(positional = 1)]
    second: Option<String>,
    #[kdl(positional = 2)]
    third: Option<String>,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "source")]
struct OptionalIdentitySource {
    #[kdl(positional = 0)]
    name: Option<String>,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "note")]
struct NoteNode {
    #[kdl(attr)]
    value: String,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "config")]
struct RoundTripRoot {
    #[kdl(attr)]
    mode: Option<String>,
    #[kdl(child)]
    note: Option<NoteNode>,
    #[kdl(children)]
    source: Vec<RoundTripSource>,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "config")]
struct WrappedSources {
    #[kdl(children)]
    source: Vec<TypedSource>,
}

fn temp_dir(label: &str) -> PathBuf {
    let path = std::env::temp_dir().join(format!(
        "kdl-config-{label}-{}-{}",
        std::process::id(),
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap()
            .as_nanos()
    ));
    std::fs::create_dir_all(&path).unwrap();
    path
}

#[test]
fn file_imports_are_transitive_and_diamond_deduplicated() {
    let dir = temp_dir("imports");
    std::fs::write(dir.join("base.kdl"), "&defaults source provider=cas\n").unwrap();
    std::fs::write(dir.join("left.kdl"), "@import \"base.kdl\"\n").unwrap();
    std::fs::write(dir.join("right.kdl"), "@import \"base.kdl\"\n").unwrap();
    std::fs::write(
        dir.join("main.kdl"),
        "@import \"left.kdl\"\n@import \"right.kdl\"\nsource app *defaults\n",
    )
    .unwrap();
    let parsed = parse_file::<TypedSource>(dir.join("main.kdl")).unwrap();
    assert_eq!(
        parsed,
        TypedSource {
            name: "app".into(),
            provider: "cas".into()
        }
    );
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn imported_values_report_the_library_path_and_location() {
    let dir = temp_dir("import-diagnostics");
    let library = dir.join("shared.kdl");
    let main = dir.join("main.kdl");
    std::fs::write(&library, "\n\n&defaults source provider=42\n").unwrap();
    std::fs::write(&main, "@import \"shared.kdl\"\nsource app *defaults\n").unwrap();

    let error = parse_file::<TypedSource>(&main).expect_err("provider must be a string");
    let message = error.to_string();
    assert!(
        message.contains(&library.display().to_string()),
        "missing imported source path: {message}"
    );
    assert!(
        message.contains(":3:"),
        "missing imported source line: {message}"
    );
    assert!(
        !message.contains(&format!("{}:2:", main.display())),
        "reported the fragment use site instead of its definition: {message}"
    );

    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn string_import_reports_missing_source_origin() {
    let error = parse_config("@import \"shared.kdl\"\nsource app\n")
        .expect_err("string input has no source path");
    assert!(error.to_string().contains("requires a source file path"));
}

#[test]
fn direct_ast_import_reports_precise_missing_source_origin() {
    let mut document: KdlDocument = "@import \"shared.kdl\"\nsource app\n".parse().unwrap();
    let error = expand_fragments(&mut document, None)
        .expect_err("direct AST expansion cannot resolve a relative import");
    assert_eq!(
        error.to_string(),
        "error parsing fragment preprocessor: @import requires a source file path; use a file-based parse or loader entry point"
    );
}

#[test]
fn import_cycle_and_library_content_are_rejected() {
    let dir = temp_dir("import-errors");
    std::fs::write(dir.join("a.kdl"), "@import \"b.kdl\"\n").unwrap();
    std::fs::write(dir.join("b.kdl"), "@import \"a.kdl\"\n").unwrap();
    std::fs::write(dir.join("cycle.kdl"), "@import \"a.kdl\"\nsource app\n").unwrap();
    let error = parse_file::<TypedSource>(dir.join("cycle.kdl")).unwrap_err();
    assert!(error.to_string().contains("import cycle"));

    std::fs::write(dir.join("bad.kdl"), "source ordinary\n").unwrap();
    std::fs::write(
        dir.join("bad-main.kdl"),
        "@import \"bad.kdl\"\nsource app\n",
    )
    .unwrap();
    let error = parse_file::<TypedSource>(dir.join("bad-main.kdl")).unwrap_err();
    assert!(error.to_string().contains("may contain only"));
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn import_cycle_through_the_root_file_is_reported_as_a_cycle() {
    let dir = temp_dir("root-import-cycle");
    let main = dir.join("main.kdl");
    let library = dir.join("shared.kdl");
    std::fs::write(&main, "@import \"shared.kdl\"\nsource app\n").unwrap();
    std::fs::write(&library, "@import \"main.kdl\"\n").unwrap();

    let error = parse_file::<RoundTripSource>(&main).unwrap_err();
    let message = error.to_string();
    assert!(
        message.contains("import cycle"),
        "unexpected error: {message}"
    );
    assert!(message.contains("main.kdl"), "missing root path: {message}");
    assert!(
        message.contains("shared.kdl"),
        "missing import path: {message}"
    );
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn import_failures_cover_missing_absolute_duplicate_and_nested() {
    let dir = temp_dir("import-contract");
    std::fs::write(
        dir.join("missing-main.kdl"),
        "@import \"missing.kdl\"\nsource app\n",
    )
    .unwrap();
    assert!(
        parse_file::<TypedSource>(dir.join("missing-main.kdl"))
            .unwrap_err()
            .to_string()
            .contains("failed to resolve")
    );

    let absolute = dir.join("absolute.kdl");
    std::fs::write(&absolute, "&defaults source provider=cas\n").unwrap();
    std::fs::write(
        dir.join("absolute-main.kdl"),
        format!("@import {:?}\nsource app *defaults\n", absolute.display()),
    )
    .unwrap();
    assert!(
        parse_file::<TypedSource>(dir.join("absolute-main.kdl"))
            .unwrap_err()
            .to_string()
            .contains("relative paths")
    );

    std::fs::write(dir.join("one.kdl"), "&defaults source provider=one\n").unwrap();
    std::fs::write(dir.join("two.kdl"), "&defaults source provider=two\n").unwrap();
    std::fs::write(
        dir.join("duplicate-main.kdl"),
        "@import \"one.kdl\"\n@import \"two.kdl\"\nsource app *defaults\n",
    )
    .unwrap();
    assert!(
        parse_file::<TypedSource>(dir.join("duplicate-main.kdl"))
            .unwrap_err()
            .to_string()
            .contains("duplicate fragment")
    );

    assert!(
        parse_config("config { @import \"nested.kdl\" }")
            .unwrap_err()
            .to_string()
            .contains("top level")
    );
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn file_imports_work_before_document_and_wrap_root_modes() {
    let dir = temp_dir("root-modes");
    std::fs::write(dir.join("shared.kdl"), "&defaults source provider=cas\n").unwrap();
    let path = dir.join("main.kdl");
    std::fs::write(&path, "@import \"shared.kdl\"\nsource app *defaults\n").unwrap();
    for root_mode in [
        RootMode::Document {
            name: "config".into(),
        },
        RootMode::WrapExpectedNode {
            name: "config".into(),
        },
    ] {
        let parsed = parse_file_with_config::<WrappedSources>(
            &path,
            &ParseConfig {
                root_mode,
                ..ParseConfig::default()
            },
        )
        .unwrap();
        assert_eq!(parsed.source[0].provider, "cas");
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn loader_file_inputs_resolve_imports_and_originless_layers_reject_them() {
    let dir = temp_dir("loader-imports");
    std::fs::write(dir.join("shared.kdl"), "&defaults source provider=cas\n").unwrap();
    let path = dir.join("main.kdl");
    std::fs::write(&path, "@import \"shared.kdl\"\nsource app *defaults\n").unwrap();
    let raw = load_kdl_file(&path).unwrap();
    assert_eq!(
        raw.child("source").unwrap().attr("provider"),
        Some(&Value::String("cas".into()))
    );
    let typed: TypedSource = KdlLoader::new().add_layer(&path).load().unwrap();
    assert_eq!(typed.provider, "cas");

    let error = KdlLoader::new()
        .add_input(LayerInput::text(
            "memory",
            "@import \"shared.kdl\"\nsource app *defaults\n",
        ))
        .load_layers()
        .unwrap_err();
    assert!(error.to_string().contains("requires a source file path"));

    let import_node = kdl_config::Node::named("@import");
    let error = KdlLoader::new()
        .add_input(LayerInput::node(import_node))
        .load_layers()
        .unwrap_err();
    assert!(error.to_string().contains("no source origin"));

    let legacy_import =
        kdl_config::Node::named("@import").with_arg(Value::String("missing.kdl".into()));
    let layers = KdlLoader::new()
        .add_input(LayerInput::node(legacy_import))
        .load_layers_with_config(&legacy())
        .unwrap();
    assert!(layers[0].child("@import").is_some());
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn imported_roundtrip_preserves_import_and_emits_local_overrides() {
    let dir = temp_dir("roundtrip");
    let library = dir.join("shared.kdl");
    let main = dir.join("main.kdl");
    std::fs::write(
        &library,
        "&defaults source local provider=cas { from value=artifact }\n",
    )
    .unwrap();
    let original = "@import \"shared.kdl\"\nsource app *defaults\n";
    std::fs::write(&main, original).unwrap();

    let mut clean = parse_file_roundtrip::<RoundTripSource>(&main).unwrap();
    assert_eq!(clean.to_kdl_fragment_aware().unwrap(), original);

    let mut changed = parse_file_roundtrip::<RoundTripSource>(&main).unwrap();
    let value = changed.value_mut();
    value.kind = None;
    value.provider = Some("remote".into());
    value.from.as_mut().unwrap().value = "new-artifact".into();
    let rendered = changed.to_kdl_fragment_aware().unwrap();
    assert!(rendered.contains("@import \"shared.kdl\""));
    assert!(rendered.contains("*defaults"));
    assert!(rendered.contains("provider=remote") || rendered.contains("provider=\"remote\""));
    assert!(rendered.contains("@arg 1"));
    assert!(rendered.contains("!from"));
    std::fs::write(&main, &rendered).unwrap();
    let reparsed = parse_file::<RoundTripSource>(&main).unwrap();
    assert_eq!(reparsed.kind, None);
    assert_eq!(reparsed.provider.as_deref(), Some("remote"));
    assert_eq!(reparsed.from.unwrap().value, "new-artifact");
    assert_eq!(
        std::fs::read_to_string(&library).unwrap(),
        "&defaults source local provider=cas { from value=artifact }\n"
    );

    std::fs::write(&main, original).unwrap();
    let mut deleted = parse_file_roundtrip::<RoundTripSource>(&main).unwrap();
    deleted.value_mut().provider = None;
    deleted.value_mut().from = None;
    let rendered = deleted.to_kdl_fragment_aware().unwrap();
    assert!(rendered.contains("@unset provider"));
    assert!(rendered.contains("-from"));
    std::fs::write(&main, &rendered).unwrap();
    let reparsed = parse_file::<RoundTripSource>(&main).unwrap();
    assert_eq!(reparsed.kind.as_deref(), Some("local"));
    assert_eq!(reparsed.provider, None);
    assert_eq!(reparsed.from, None);
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn imported_roundtrip_positional_set_emits_arg_and_reparses() {
    let dir = temp_dir("roundtrip-positional-set");
    let library = dir.join("shared.kdl");
    let main = dir.join("main.kdl");
    std::fs::write(&library, "&defaults source local provider=cas\n").unwrap();
    std::fs::write(&main, "@import \"shared.kdl\"\nsource app *defaults\n").unwrap();

    let mut roundtrip = parse_file_roundtrip::<RoundTripSource>(&main).unwrap();
    roundtrip.value_mut().kind = Some("remote".into());
    let rendered = roundtrip.to_kdl_fragment_aware().unwrap();
    assert!(rendered.contains("@arg 1 remote") || rendered.contains("@arg 1 \"remote\""));

    std::fs::write(&main, rendered).unwrap();
    let reparsed = parse_file::<RoundTripSource>(&main).unwrap();
    assert_eq!(reparsed.kind.as_deref(), Some("remote"));
    assert_eq!(
        std::fs::read_to_string(&library).unwrap(),
        "&defaults source local provider=cas\n"
    );
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn imported_roundtrip_multiple_positional_deletes_use_unique_original_indices() {
    let dir = temp_dir("roundtrip-positional-deletes");
    let library = dir.join("shared.kdl");
    let main = dir.join("main.kdl");
    std::fs::write(&library, "&defaults source second third\n").unwrap();
    std::fs::write(&main, "@import \"shared.kdl\"\nsource app *defaults\n").unwrap();

    let mut roundtrip = parse_file_roundtrip::<MultiPosSource>(&main).unwrap();
    roundtrip.value_mut().second = None;
    roundtrip.value_mut().third = None;
    let rendered = roundtrip.to_kdl_fragment_aware().unwrap();
    assert_eq!(rendered.matches("@arg 1").count(), 1, "{rendered}");
    assert_eq!(rendered.matches("@arg 2").count(), 1, "{rendered}");

    std::fs::write(&main, rendered).unwrap();
    let reparsed = parse_file::<MultiPosSource>(&main).unwrap();
    assert_eq!(reparsed.second, None);
    assert_eq!(reparsed.third, None);
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn splat_roundtrip_rejects_positional_add_and_identity_removal() {
    let mut add = kdl_config::parse_str_roundtrip::<RoundTripSource>(
        "&defaults source\nsource app *defaults\n",
    )
    .unwrap();
    add.value_mut().kind = Some("added".into());
    let error = add.to_kdl_fragment_aware().unwrap_err();
    assert!(
        error
            .to_string()
            .contains("cannot add positional arguments after a splat")
    );

    let mut remove = kdl_config::parse_str_roundtrip::<OptionalIdentitySource>(
        "&defaults source\nsource optional *defaults\n",
    )
    .unwrap();
    remove.value_mut().name = None;
    let error = remove.to_kdl_fragment_aware().unwrap_err();
    assert!(
        error
            .to_string()
            .contains("cannot remove identity positional arguments")
    );
}

#[test]
fn imported_roundtrip_child_add_is_local_and_reparses() {
    let dir = temp_dir("roundtrip-child-add");
    let library = dir.join("shared.kdl");
    let main = dir.join("main.kdl");
    std::fs::write(&library, "&defaults source local provider=cas\n").unwrap();
    std::fs::write(&main, "@import \"shared.kdl\"\nsource app *defaults\n").unwrap();

    let mut roundtrip = parse_file_roundtrip::<RoundTripSource>(&main).unwrap();
    roundtrip.value_mut().from = Some(FromNode {
        value: "new-artifact".into(),
    });
    let rendered = roundtrip.to_kdl_fragment_aware().unwrap();
    assert!(
        rendered.contains("from value=new-artifact")
            || rendered.contains("+from value=new-artifact")
            || rendered.contains("+from value=\"new-artifact\"")
            || rendered.contains("\"from\" value=\"new-artifact\""),
        "rendered output did not contain the added child:\n{rendered}"
    );

    std::fs::write(&main, rendered).unwrap();
    let reparsed = parse_file::<RoundTripSource>(&main).unwrap();
    assert_eq!(reparsed.from.unwrap().value, "new-artifact");
    assert_eq!(
        std::fs::read_to_string(&library).unwrap(),
        "&defaults source local provider=cas\n"
    );
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn repeated_properties_survive_imported_dirty_roundtrip_idempotently() {
    let dir = temp_dir("roundtrip-repeated-properties");
    let library = dir.join("shared.kdl");
    let main = dir.join("main.kdl");
    std::fs::write(&library, "&defaults source tag=a tag=b\n").unwrap();
    std::fs::write(&main, "@import \"shared.kdl\"\nsource app *defaults\n").unwrap();

    let mut roundtrip = parse_file_roundtrip::<RepeatedPropSource>(&main).unwrap();
    assert_eq!(roundtrip.value().tag, vec!["a", "b"]);
    roundtrip.value_mut().tag = vec!["c".into(), "d".into()];
    let rendered = roundtrip.to_kdl_fragment_aware().unwrap();
    assert_eq!(rendered.matches("tag=").count(), 2, "{rendered}");
    assert_eq!(roundtrip.to_kdl_fragment_aware().unwrap(), rendered);

    std::fs::write(&main, rendered).unwrap();
    let reparsed = parse_file::<RepeatedPropSource>(&main).unwrap();
    assert_eq!(reparsed.tag, vec!["c", "d"]);
    assert_eq!(
        std::fs::read_to_string(&library).unwrap(),
        "&defaults source tag=a tag=b\n"
    );
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn fragment_aware_roundtrip_updates_documents_without_fragments() {
    let mut roundtrip =
        kdl_config::parse_str_roundtrip::<RoundTripSource>("source app local provider=cas\n")
            .unwrap();
    roundtrip.value_mut().provider = Some("remote".into());
    let rendered = roundtrip.to_kdl_fragment_aware().unwrap();
    assert_eq!(roundtrip.to_kdl_fragment_aware().unwrap(), rendered);
    let reparsed = kdl_config::parse_str::<RoundTripSource>(&rendered).unwrap();
    assert_eq!(reparsed.provider.as_deref(), Some("remote"));
}

#[test]
fn fragment_aware_roundtrip_updates_ordinary_root_and_sibling_fields() {
    let input = r#"&defaults source local provider=cas
config mode=before {
    note value=before
    source app *defaults
}
"#;
    let mut roundtrip = kdl_config::parse_str_roundtrip::<RoundTripRoot>(input).unwrap();
    let value = roundtrip.value_mut();
    value.mode = Some("after".into());
    value.note.as_mut().unwrap().value = "after".into();
    value.source[0].provider = Some("remote".into());
    let rendered = roundtrip.to_kdl_fragment_aware().unwrap();
    assert_eq!(roundtrip.to_kdl_fragment_aware().unwrap(), rendered);
    let reparsed = kdl_config::parse_str::<RoundTripRoot>(&rendered).unwrap();
    assert_eq!(reparsed.mode.as_deref(), Some("after"));
    assert_eq!(reparsed.note.unwrap().value, "after");
    assert_eq!(reparsed.source[0].provider.as_deref(), Some("remote"));
}

#[test]
fn fragment_aware_roundtrip_adds_deletes_and_reorders_whole_children() {
    let input = r#"&defaults source local
config {
    source one *defaults
    source two
}
"#;
    let mut reordered = kdl_config::parse_str_roundtrip::<RoundTripRoot>(input).unwrap();
    reordered.value_mut().source.swap(0, 1);
    let rendered = reordered.to_kdl_fragment_aware().unwrap();
    assert_eq!(reordered.to_kdl_fragment_aware().unwrap(), rendered);
    let reparsed = kdl_config::parse_str::<RoundTripRoot>(&rendered).unwrap();
    assert_eq!(
        reparsed
            .source
            .iter()
            .map(|source| source.name.as_str())
            .collect::<Vec<_>>(),
        vec!["two", "one"]
    );

    let mut changed = kdl_config::parse_str_roundtrip::<RoundTripRoot>(input).unwrap();
    changed.value_mut().source.remove(0);
    changed.value_mut().source.push(RoundTripSource {
        name: "three".into(),
        kind: None,
        provider: Some("new".into()),
        from: None,
    });
    let rendered = changed.to_kdl_fragment_aware().unwrap();
    assert_eq!(changed.to_kdl_fragment_aware().unwrap(), rendered);
    let reparsed = kdl_config::parse_str::<RoundTripRoot>(&rendered).unwrap();
    assert_eq!(
        reparsed
            .source
            .iter()
            .map(|source| source.name.as_str())
            .collect::<Vec<_>>(),
        vec!["two", "three"]
    );
}

#[test]
fn document_root_roundtrip_keeps_imports_while_dirty() {
    let dir = temp_dir("document-roundtrip-import");
    let library = dir.join("shared.kdl");
    let main = dir.join("main.kdl");
    std::fs::write(&library, "&defaults source provider=cas\n").unwrap();
    std::fs::write(&main, "@import \"shared.kdl\"\nsource app *defaults\n").unwrap();
    let config = ParseConfig {
        root_mode: RootMode::Document {
            name: "config".into(),
        },
        ..ParseConfig::default()
    };
    let mut roundtrip = parse_file_roundtrip_with_config::<WrappedSources>(&main, &config).unwrap();
    roundtrip.value_mut().source[0].provider = "remote".into();
    let rendered = roundtrip.to_kdl_fragment_aware().unwrap();
    assert!(rendered.contains("@import \"shared.kdl\""), "{rendered}");
    assert_eq!(roundtrip.to_kdl_fragment_aware().unwrap(), rendered);
    std::fs::write(&main, rendered).unwrap();
    let reparsed = parse_file_with_config::<WrappedSources>(&main, &config).unwrap();
    assert_eq!(reparsed.source[0].provider, "remote");
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn legacy_keywords_treat_import_as_ordinary_data_without_io() {
    let dir = temp_dir("legacy-import-is-data");
    let main = dir.join("main.kdl");
    std::fs::write(&main, "@import \"missing.kdl\"\nordinary value\n").unwrap();

    let parsed = load_kdl_file_with_config(&main, &legacy()).unwrap();
    let import = parsed.child("@import").expect("ordinary @import node");
    assert_eq!(
        import.arg(0),
        Some(&Value::String("missing.kdl".to_string()))
    );
    assert!(parsed.child("ordinary").is_some());
    assert!(!dir.join("missing.kdl").exists());
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn single_use_local_roundtrip_updates_the_local_definition() {
    let input =
        "&defaults source local provider=cas { from value=artifact }\nsource app *defaults\n";
    let mut roundtrip = kdl_config::parse_str_roundtrip::<RoundTripSource>(input).unwrap();
    let value = roundtrip.value_mut();
    value.provider = Some("remote".into());
    value.from.as_mut().unwrap().value = "new-artifact".into();
    let rendered = roundtrip.to_kdl_fragment_aware().unwrap();
    assert!(rendered.contains("&defaults source local provider=\"remote\""));
    assert!(rendered.contains("from value=\"new-artifact\""));
    assert!(rendered.contains("source app *defaults"));
    assert!(!rendered.contains("@arg"));
}
