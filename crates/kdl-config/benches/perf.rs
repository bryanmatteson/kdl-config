mod common;

use std::hint::black_box;
use std::time::{Duration, Instant};

use common::{Catalog, CatalogEntry, CatalogEntryRef, CatalogRef, Workloads, sample_cpu_counters};
use kdl::KdlDocument;
use kdl_config::{
    ArenaIdent, DecodeContext, Identifier, KdlArena, KdlDecode, KdlRender, ParseConfig, Source,
    parse_str, parse_str_in, parse_str_in_with_config, parse_str_roundtrip,
    parse_str_roundtrip_in, parse_str_with_config, to_kdl, to_kdl_document,
    to_kdl_document_with_config,
};

fn bench<T>(name: &str, bytes: usize, min_iters: usize, mut f: impl FnMut() -> T) {
    for _ in 0..3 {
        black_box(f());
    }

    let target = Duration::from_millis(400);
    let mut times = Vec::with_capacity(min_iters.max(10));
    let start_all = Instant::now();
    let c0 = sample_cpu_counters();
    while times.len() < min_iters || start_all.elapsed() < target {
        let t0 = Instant::now();
        black_box(f());
        times.push(t0.elapsed());
        if times.len() >= 200 {
            break;
        }
    }
    let c1 = sample_cpu_counters();
    let delta = c1.delta(c0);
    let n = times.len() as f64;

    times.sort_unstable();
    let median = times[times.len() / 2];
    let p95 = times[(times.len() * 95 / 100).min(times.len() - 1)];
    let median_ms = median.as_secs_f64() * 1000.0;
    let p95_ms = p95.as_secs_f64() * 1000.0;
    let cpu_ms = (delta.cpu_ns as f64 / n) / 1_000_000.0;
    let throughput = if bytes > 0 && median.as_secs_f64() > 0.0 {
        let mb_s = (bytes as f64 / (1024.0 * 1024.0)) / median.as_secs_f64();
        format!("{mb_s:7.2} MiB/s")
    } else {
        "          n/a".to_string()
    };

    let hw = match (delta.instructions, delta.cycles) {
        (Some(insns), Some(cycles)) => {
            let insns_per_iter = insns as f64 / n;
            let insns_per_byte = if bytes > 0 {
                insns_per_iter / bytes as f64
            } else {
                0.0
            };
            let ipc = if cycles > 0 {
                insns as f64 / cycles as f64
            } else {
                0.0
            };
            format!(
                "  {:7.2}M insn  {:6.1} insn/B  IPC={ipc:4.2}",
                insns_per_iter / 1_000_000.0,
                insns_per_byte
            )
        }
        (Some(insns), None) => {
            let insns_per_iter = insns as f64 / n;
            let insns_per_byte = if bytes > 0 {
                insns_per_iter / bytes as f64
            } else {
                0.0
            };
            format!(
                "  {:7.2}M insn  {:6.1} insn/B",
                insns_per_iter / 1_000_000.0,
                insns_per_byte
            )
        }
        _ => String::new(),
    };

    println!(
        "{name:<38} med={median_ms:7.3}ms  p95={p95_ms:7.3}ms  cpu={cpu_ms:7.3}ms  ({:3}x)  {throughput}{hw}",
        times.len()
    );
}

fn main() {
    let w = Workloads::build();

    println!(
        "=== Catalog workload: 500 resources x 4 inputs ({} bytes flat, {} bytes wrapped) ===",
        w.flat_kdl.len(),
        w.wrapped_kdl.len()
    );

    bench("catalog/kdl_parse_only", w.flat_kdl.len(), 10, || {
        w.flat_kdl.parse::<KdlDocument>().unwrap()
    });

    let pre_parsed_wrapped: KdlDocument = w.wrapped_kdl.parse().unwrap();
    let pre_source = Source::new(w.wrapped_kdl.clone());
    let default_cfg = ParseConfig::default();
    bench("catalog/decode_only", w.wrapped_kdl.len(), 10, || {
        let root = &pre_parsed_wrapped.nodes()[0];
        let ctx = DecodeContext::new(&default_cfg, Some(&pre_source)).with_root_node(root, 0);
        Catalog::decode(root, &ctx).unwrap()
    });

    bench("catalog/parse_str_doc (default)", w.flat_kdl.len(), 10, || {
        parse_str_with_config::<Catalog>(&w.flat_kdl, &w.doc_cfg).unwrap()
    });

    bench("catalog/parse_str_doc (no_frag)", w.flat_kdl.len(), 10, || {
        parse_str_with_config::<Catalog>(&w.flat_kdl, &w.doc_cfg_no_frag).unwrap()
    });

    bench("catalog/parse_str_in (fresh arena)", w.flat_kdl.len(), 10, || {
        let arena = KdlArena::for_source(&w.flat_kdl);
        let parsed =
            parse_str_in_with_config::<CatalogRef<'_>>(&arena, &w.flat_kdl, &w.doc_cfg).unwrap();
        let n = parsed.entries.len();
        (arena, n)
    });

    let mut reused_arena = KdlArena::for_source(&w.flat_kdl);
    bench("catalog/parse_str_in (reused arena)", w.flat_kdl.len(), 10, || {
        reused_arena.reset();
        let parsed =
            parse_str_in_with_config::<CatalogRef<'_>>(&reused_arena, &w.flat_kdl, &w.doc_cfg)
                .unwrap();
        parsed.entries.len()
    });

    bench("catalog/to_kdl (wrapped)", w.wrapped_kdl.len(), 10, || {
        to_kdl(&w.catalog, "catalog")
    });

    let mut reused_buf = String::with_capacity(w.wrapped_kdl.len() + 1024);
    bench("catalog/render_into_buf", w.wrapped_kdl.len(), 10, || {
        reused_buf.clear();
        w.catalog.render(&mut reused_buf, "catalog", 0).unwrap();
        reused_buf.len()
    });

    bench("catalog/to_kdl_document", w.flat_kdl.len(), 10, || {
        to_kdl_document(&w.catalog, "catalog")
    });

    bench("catalog/to_kdl_document_with_config", w.flat_kdl.len(), 10, || {
        to_kdl_document_with_config(&w.catalog, "catalog", &w.doc_cfg)
    });

    bench("catalog/render_node_ir", w.wrapped_kdl.len(), 10, || {
        w.catalog.render_node("catalog")
    });

    bench("catalog/render_node_in (arena IR)", w.wrapped_kdl.len(), 10, || {
        let arena = KdlArena::with_capacity(w.wrapped_kdl.len() * 5);
        let node = w.catalog.render_node_in(&arena, "catalog");
        let n = node.children.len();
        (arena, n)
    });

    println!(
        "\n=== Deep tree workload: depth=4, breadth=4 ({} bytes) ===",
        w.deep_kdl.len()
    );

    bench("deep/parse_str (default)", w.deep_kdl.len(), 10, || {
        parse_str::<Catalog>(&w.deep_kdl).unwrap()
    });

    bench("deep/parse_str_in (fresh arena)", w.deep_kdl.len(), 10, || {
        let arena = KdlArena::for_source(&w.deep_kdl);
        let parsed = parse_str_in::<CatalogRef<'_>>(&arena, &w.deep_kdl).unwrap();
        let n = parsed.entries.len();
        (arena, n)
    });

    bench("deep/to_kdl", w.deep_kdl.len(), 10, || {
        to_kdl(&w.deep, "catalog")
    });

    let mut deep_buf = String::with_capacity(w.deep_kdl.len() + 1024);
    bench("deep/render_into_buf", w.deep_kdl.len(), 10, || {
        deep_buf.clear();
        w.deep.render(&mut deep_buf, "catalog", 0).unwrap();
        deep_buf.len()
    });

    bench("deep/to_kdl_document", w.deep_kdl.len(), 10, || {
        to_kdl_document(&w.deep, "catalog")
    });

    bench("deep/roundtrip_parse_and_update", w.deep_kdl.len(), 5, || {
        let mut ast = parse_str_roundtrip::<Catalog>(&w.deep_kdl).unwrap();
        if let Some(CatalogEntry::Group(g)) = ast.value_mut().entries.first_mut() {
            g.name = Identifier::new("grp_updated").unwrap();
        }
        ast.to_kdl().unwrap()
    });

    bench("deep/roundtrip_in (fresh -> String)", w.deep_kdl.len(), 10, || {
        let arena = KdlArena::for_source(&w.deep_kdl);
        let mut ast = parse_str_roundtrip_in::<CatalogRef<'_>>(&arena, &w.deep_kdl).unwrap();
        if let Some(CatalogEntryRef::Group(g)) = ast.value_mut().entries.first_mut() {
            g.name = ArenaIdent::new("grp_updated").unwrap();
        }
        ast.to_kdl().unwrap()
    });

    let mut rt_arena = KdlArena::for_source(&w.deep_kdl);
    let mut rt_buf = String::with_capacity(w.deep_kdl.len() + 128);
    bench("deep/roundtrip_in (reused -> buf)", w.deep_kdl.len(), 10, || {
        rt_arena.reset();
        let mut ast = parse_str_roundtrip_in::<CatalogRef<'_>>(&rt_arena, &w.deep_kdl).unwrap();
        if let Some(CatalogEntryRef::Group(g)) = ast.value_mut().entries.first_mut() {
            g.name = ArenaIdent::new("grp_updated").unwrap();
        }
        ast.to_kdl_into(&mut rt_buf).unwrap();
        rt_buf.len()
    });

    println!(
        "\n=== Extended KDL v2 workload: 500 resources w/ /*comments*/, /-, (types), 0_1, #\"raw\"# ({} bytes) ===",
        w.ext_kdl.len()
    );

    bench("extended_kdl/kdl_parse_only", w.ext_kdl.len(), 10, || {
        w.ext_kdl.parse::<KdlDocument>().unwrap()
    });

    bench("extended_kdl/parse_str_doc", w.ext_kdl.len(), 10, || {
        parse_str_with_config::<Catalog>(&w.ext_kdl, &w.doc_cfg).unwrap()
    });

    bench("extended_kdl/parse_str_in (fresh)", w.ext_kdl.len(), 10, || {
        let arena = KdlArena::for_source(&w.ext_kdl);
        let parsed =
            parse_str_in_with_config::<CatalogRef<'_>>(&arena, &w.ext_kdl, &w.doc_cfg).unwrap();
        let n = parsed.entries.len();
        (arena, n)
    });

    println!(
        "\n=== Sigil fragments workload: 200 splatted resources ({} bytes) ===",
        w.frag_kdl.len()
    );

    bench("fragments/parse_str_doc", w.frag_kdl.len(), 10, || {
        parse_str_with_config::<Catalog>(&w.frag_kdl, &w.doc_cfg).unwrap()
    });

    bench("fragments/parse_str_in (fresh)", w.frag_kdl.len(), 10, || {
        let arena = KdlArena::for_source(&w.frag_kdl);
        let parsed =
            parse_str_in_with_config::<CatalogRef<'_>>(&arena, &w.frag_kdl, &w.doc_cfg).unwrap();
        let n = parsed.entries.len();
        (arena, n)
    });
}
