use std::sync::atomic::{AtomicUsize, Ordering};

use kdl_config::{
    ArenaIdent, ArenaNode, ArenaValue, Kdl, KdlArena, KdlChoice, KdlNode, KdlRender, ParseConfig,
    RootMode, parse_file_in, parse_str_in, parse_str_in_with_config, parse_str_roundtrip,
    parse_str_roundtrip_in, to_kdl, to_kdl_document, to_kdl_document_into, to_kdl_into,
};

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "catalog", bare_identifiers)]
struct CatalogRef<'a> {
    #[kdl(children_any)]
    entries: &'a mut [CatalogEntryRef<'a>],
}

#[derive(Debug, PartialEq, KdlChoice)]
#[kdl(rename_all = "kebab-case")]
enum CatalogEntryRef<'a> {
    Resource(ResourceRef<'a>),
    Group(GroupRef<'a>),
    #[kdl(name = "marker")]
    Marker,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "resource", bare_identifiers)]
struct ResourceRef<'a> {
    #[kdl(positional = 0)]
    name: ArenaIdent<'a>,
    #[kdl(attr)]
    provider: ArenaIdent<'a>,
    #[kdl(attr)]
    region: &'a str,
    #[kdl(attr, default = 1)]
    replicas: u32,
    #[kdl(attr, default = 0.5)]
    weight: f64,
    #[kdl(attr, default)]
    enabled: bool,
    #[kdl(attr, default)]
    public: bool,
    #[kdl(children, name = "input")]
    inputs: &'a mut [InputFieldRef<'a>],
    #[kdl(rest_attrs)]
    extra_attrs: &'a [(&'a str, ArenaValue<'a>)],
    #[kdl(rest_children)]
    extra_children: &'a [ArenaNode<'a>],
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "input", bare_identifiers)]
struct InputFieldRef<'a> {
    #[kdl(positional = 0)]
    name: ArenaIdent<'a>,
    #[kdl(attr, name = "type")]
    kind: ArenaIdent<'a>,
    #[kdl(attr, default)]
    required: bool,
    #[kdl(attr)]
    default_value: Option<&'a str>,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "group", bare_identifiers)]
struct GroupRef<'a> {
    #[kdl(positional = 0)]
    name: ArenaIdent<'a>,
    #[kdl(children_any)]
    items: &'a mut [CatalogEntryRef<'a>],
}

#[test]
fn arena_zero_copy_borrows_unescaped_and_bumps_escaped() {
    let src = r#"
resource api provider=aws region="us-east-1" owner="team-a" {
    input greeting type=string required default_value="hello\nworld"
    input plain type=string default_value="simple"
    note "keep me" tag="x"
}
"#;
    let arena = KdlArena::for_source(src);
    let res: ResourceRef<'_> = parse_str_in(&arena, src).unwrap();

    assert_eq!(res.name.as_str(), "api");
    assert_eq!(res.provider.as_str(), "aws");
    assert_eq!(res.region, "us-east-1");
    assert_eq!(res.replicas, 1);
    assert_eq!(res.inputs.len(), 2);
    assert_eq!(res.inputs[0].default_value, Some("hello\nworld"));
    assert_eq!(res.inputs[1].default_value, Some("simple"));
    assert_eq!(res.extra_attrs, &[("owner", ArenaValue::String("team-a"))]);
    assert_eq!(res.extra_children.len(), 1);
    assert_eq!(res.extra_children[0].name, "note");
    assert_eq!(
        res.extra_children[0].args,
        &[ArenaValue::String("keep me")]
    );
    assert_eq!(
        res.extra_children[0].attrs,
        &[("tag", ArenaValue::String("x"))]
    );

    // Verify unescaped strings point directly inside `src` (true zero-copy).
    let src_range = src.as_ptr() as usize..src.as_ptr() as usize + src.len();
    assert!(src_range.contains(&(res.region.as_ptr() as usize)));
    assert!(src_range.contains(&(res.name.as_str().as_ptr() as usize)));
    assert!(src_range.contains(&(res.inputs[1].default_value.unwrap().as_ptr() as usize)));
    // Escaped string was materialized inside the arena, NOT inside `src`.
    assert!(!src_range.contains(&(res.inputs[0].default_value.unwrap().as_ptr() as usize)));
}

#[test]
fn arena_document_mode_and_fragments_and_render_parity() {
    let src = r#"
&defaults resource provider=aws region="us-east-1" replicas=3 {
    input host type=string required
}
resource svc_a *defaults enabled=#true owner="core"
resource svc_b *defaults public=#true
marker
"#;
    let doc_cfg = ParseConfig {
        root_mode: RootMode::Document {
            name: "catalog".to_string(),
        },
        ..ParseConfig::default()
    };
    let arena = KdlArena::for_source(src);
    let cat: CatalogRef<'_> = parse_str_in_with_config(&arena, src, &doc_cfg).unwrap();
    assert_eq!(cat.entries.len(), 3);
    match &cat.entries[0] {
        CatalogEntryRef::Resource(r) => {
            assert_eq!(r.name.as_str(), "svc_a");
            assert_eq!(r.provider.as_str(), "aws");
            assert_eq!(r.replicas, 3);
            assert!(r.enabled);
            assert_eq!(r.inputs.len(), 1);
            assert_eq!(r.extra_attrs, &[("owner", ArenaValue::String("core"))]);
        }
        other => panic!("unexpected entry: {other:?}"),
    }
    assert!(matches!(cat.entries[2], CatalogEntryRef::Marker));

    // Render to KDL text and to ArenaNode IR and verify identical output.
    let direct_kdl = to_kdl(&cat, "catalog");
    let ir_arena = KdlArena::for_source(&direct_kdl);
    let arena_node = cat.render_node_in(&ir_arena, "catalog");
    let from_ir_kdl = to_kdl(&arena_node, "catalog");
    assert_eq!(direct_kdl, from_ir_kdl);

    // Document-mode roundtrip render matches re-parsing.
    let doc_kdl = to_kdl_document(&cat, "catalog");
    let arena2 = KdlArena::for_source(&doc_kdl);
    let reparsed: CatalogRef<'_> = parse_str_in_with_config(&arena2, &doc_kdl, &doc_cfg).unwrap();
    assert_eq!(reparsed.entries.len(), 3);
}

#[test]
fn arena_roundtrip_preserves_formatting_and_mutates_in_place() {
    let src = r#"// Header comment
catalog {
    // Leading group comment
    group grp_0 {
        resource leaf_0 provider=aws region="us-west-2" replicas=2 weight=1.0 enabled no-public {
            input cidr type=string required default_value="10.0.0.0/16"
        }
    }
}
"#;
    let arena = KdlArena::for_source(src);
    let mut rt = parse_str_roundtrip_in::<CatalogRef<'_>>(&arena, src).unwrap();
    if let Some(CatalogEntryRef::Group(g)) = rt.value_mut().entries.first_mut() {
        g.name = ArenaIdent::new("grp_updated").unwrap();
        if let Some(CatalogEntryRef::Resource(r)) = g.items.first_mut() {
            r.replicas = 5;
        }
    }
    let updated = rt.to_kdl().unwrap();
    assert!(updated.contains("// Header comment"));
    assert!(updated.contains("// Leading group comment"));
    assert!(updated.contains("group grp_updated {"));
    assert!(updated.contains("replicas=5"));
    assert!(!updated.contains("group grp_0"));

    // Also test zero-alloc buffer reuse via `to_kdl_into`.
    let mut buf = String::with_capacity(src.len() + 64);
    rt.to_kdl_into(&mut buf).unwrap();
    assert_eq!(buf, updated);
}

#[test]
fn arena_reset_reuses_memory_and_drops_owned_fields() {
    static DROPS: AtomicUsize = AtomicUsize::new(0);

    #[derive(Debug)]
    struct DropCounter(#[allow(dead_code)] String);
    impl Drop for DropCounter {
        fn drop(&mut self) {
            DROPS.fetch_add(1, Ordering::SeqCst);
        }
    }

    let mut arena = KdlArena::with_capacity(4096);
    {
        let mut col = kdl_config::ArenaCollector::new();
        for i in 0..20 {
            col.push(&arena, DropCounter(format!("item-{i}")));
        }
        let slice = col.finish(&arena);
        assert_eq!(slice.len(), 20);
        assert_eq!(DROPS.load(Ordering::SeqCst), 0);
    }
    arena.reset();
    assert_eq!(DROPS.load(Ordering::SeqCst), 20);

    // Parse again into the reset arena.
    let src = r#"input x type=string default_value="abc""#;
    let parsed: InputFieldRef<'_> = parse_str_in(&arena, src).unwrap();
    assert_eq!(parsed.name.as_str(), "x");
    assert_eq!(parsed.default_value, Some("abc"));
    assert!(arena.bytes_allocated() >= 4096);
}

#[test]
fn unified_kdl_derive_and_buffer_and_file_helpers() {
    #[derive(Debug, PartialEq, Kdl)]
    #[kdl(node = "service", bare_identifiers)]
    struct ServiceRef<'a> {
        #[kdl(positional = 0)]
        name: ArenaIdent<'a>,
        #[kdl(attr)]
        host: &'a str,
        #[kdl(children_any)]
        items: &'a mut [ServiceItemRef<'a>],
    }

    #[derive(Debug, PartialEq, Kdl)]
    #[kdl(choice)]
    enum ServiceItemRef<'a> {
        #[kdl(name = "input")]
        Input(InputFieldRef<'a>),
        #[kdl(name = "ping")]
        Ping,
    }

    let src = r#"service api host="localhost" {
    input port type=integer default_value="8080"
    ping
}"#;
    let arena = KdlArena::for_source(src);
    let svc: ServiceRef<'_> = parse_str_in(&arena, src).unwrap();
    assert_eq!(svc.name, "api");
    assert_eq!(svc.host, "localhost");
    assert_eq!(svc.items.len(), 2);

    // Zero-alloc buffer helpers match allocating helpers.
    let mut buf = String::new();
    to_kdl_into(&svc, "service", &mut buf);
    assert_eq!(buf, to_kdl(&svc, "service"));

    to_kdl_document_into(&svc, "service", &mut buf);
    assert_eq!(buf, to_kdl_document(&svc, "service"));

    // ArenaNode <-> Node conversion parity.
    let ir_arena = KdlArena::new();
    let arena_ir = svc.render_node_in(&ir_arena, "service");
    let owned_ir = arena_ir.to_owned_node();
    assert_eq!(to_kdl(&arena_ir, "service"), to_kdl(&owned_ir, "service"));

    // RoundTripAst::to_kdl_into parity.
    #[derive(Debug, KdlNode)]
    #[kdl(node = "cfg")]
    struct OwnedCfg {
        #[kdl(attr)]
        name: String,
    }
    let mut rt = parse_str_roundtrip::<OwnedCfg>(r#"cfg name="a""#).unwrap();
    rt.value_mut().name = "b".to_string();
    rt.to_kdl_into(&mut buf).unwrap();
    assert_eq!(buf, r#"cfg name="b""#);

    // parse_file_in stores source in arena cleanly.
    let tmp_path = std::env::temp_dir().join("kdl_config_arena_test.kdl");
    std::fs::write(&tmp_path, src).unwrap();
    let file_arena = KdlArena::new();
    let from_file: ServiceRef<'_> = parse_file_in(&file_arena, &tmp_path).unwrap();
    let _ = std::fs::remove_file(&tmp_path);
    assert_eq!(from_file.name, "api");
    assert_eq!(from_file.items.len(), 2);
}
