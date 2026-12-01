mod common;

use std::alloc::{GlobalAlloc, Layout, System};
use std::hint::black_box;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};

use common::{Catalog, CatalogEntry, CatalogEntryRef, CatalogRef, Workloads};
use kdl::KdlDocument;
use kdl_config::{
    ArenaIdent, DecodeContext, Identifier, KdlArena, KdlDecode, KdlRender, ParseConfig, Source,
    parse_str, parse_str_in, parse_str_in_with_config, parse_str_roundtrip,
    parse_str_roundtrip_in, parse_str_with_config, to_kdl, to_kdl_document,
    to_kdl_document_with_config,
};

struct CountingAllocator;

static TRACKING: AtomicBool = AtomicBool::new(false);
static ALLOCS: AtomicUsize = AtomicUsize::new(0);
static REALLOCS: AtomicUsize = AtomicUsize::new(0);
static DEALLOCS: AtomicUsize = AtomicUsize::new(0);
static ALLOC_BYTES: AtomicUsize = AtomicUsize::new(0);
static LIVE_BYTES: AtomicUsize = AtomicUsize::new(0);
static PEAK_LIVE_BYTES: AtomicUsize = AtomicUsize::new(0);

#[global_allocator]
static ALLOCATOR: CountingAllocator = CountingAllocator;

#[inline]
fn record_live_growth(delta: usize) {
    let live = LIVE_BYTES.fetch_add(delta, Ordering::Relaxed) + delta;
    let mut peak = PEAK_LIVE_BYTES.load(Ordering::Relaxed);
    while live > peak {
        match PEAK_LIVE_BYTES.compare_exchange_weak(
            peak,
            live,
            Ordering::Relaxed,
            Ordering::Relaxed,
        ) {
            Ok(_) => break,
            Err(observed) => peak = observed,
        }
    }
}

#[inline]
fn record_live_shrink(delta: usize) {
    let mut cur = LIVE_BYTES.load(Ordering::Relaxed);
    loop {
        let next = cur.saturating_sub(delta);
        match LIVE_BYTES.compare_exchange_weak(cur, next, Ordering::Relaxed, Ordering::Relaxed) {
            Ok(_) => break,
            Err(observed) => cur = observed,
        }
    }
}

unsafe impl GlobalAlloc for CountingAllocator {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        let ptr = unsafe { System.alloc(layout) };
        if !ptr.is_null() && TRACKING.load(Ordering::Relaxed) {
            ALLOCS.fetch_add(1, Ordering::Relaxed);
            ALLOC_BYTES.fetch_add(layout.size(), Ordering::Relaxed);
            record_live_growth(layout.size());
        }
        ptr
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        let ptr = unsafe { System.alloc_zeroed(layout) };
        if !ptr.is_null() && TRACKING.load(Ordering::Relaxed) {
            ALLOCS.fetch_add(1, Ordering::Relaxed);
            ALLOC_BYTES.fetch_add(layout.size(), Ordering::Relaxed);
            record_live_growth(layout.size());
        }
        ptr
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        if TRACKING.load(Ordering::Relaxed) {
            DEALLOCS.fetch_add(1, Ordering::Relaxed);
            record_live_shrink(layout.size());
        }
        unsafe { System.dealloc(ptr, layout) };
    }

    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        let new_ptr = unsafe { System.realloc(ptr, layout, new_size) };
        if !new_ptr.is_null() && TRACKING.load(Ordering::Relaxed) {
            REALLOCS.fetch_add(1, Ordering::Relaxed);
            ALLOC_BYTES.fetch_add(new_size, Ordering::Relaxed);
            let old_size = layout.size();
            if new_size >= old_size {
                record_live_growth(new_size - old_size);
            } else {
                record_live_shrink(old_size - new_size);
            }
        }
        new_ptr
    }
}

#[derive(Debug, Clone, Copy)]
struct AllocStats {
    allocs: usize,
    reallocs: usize,
    total_bytes: usize,
    peak_live_bytes: usize,
    retained_bytes: usize,
}

fn measure_allocs<T>(mut f: impl FnMut() -> T) -> AllocStats {
    // Warm up once so any thread-locals or lazy statics are initialized before counting.
    drop(black_box(f()));

    ALLOCS.store(0, Ordering::SeqCst);
    REALLOCS.store(0, Ordering::SeqCst);
    DEALLOCS.store(0, Ordering::SeqCst);
    ALLOC_BYTES.store(0, Ordering::SeqCst);
    LIVE_BYTES.store(0, Ordering::SeqCst);
    PEAK_LIVE_BYTES.store(0, Ordering::SeqCst);

    TRACKING.store(true, Ordering::SeqCst);
    let result = black_box(f());
    TRACKING.store(false, Ordering::SeqCst);

    let stats = AllocStats {
        allocs: ALLOCS.load(Ordering::SeqCst),
        reallocs: REALLOCS.load(Ordering::SeqCst),
        total_bytes: ALLOC_BYTES.load(Ordering::SeqCst),
        peak_live_bytes: PEAK_LIVE_BYTES.load(Ordering::SeqCst),
        retained_bytes: LIVE_BYTES.load(Ordering::SeqCst),
    };

    drop(result);
    stats
}

fn fmt_bytes(bytes: usize) -> String {
    if bytes >= 1024 * 1024 {
        format!("{:6.2} MiB", bytes as f64 / (1024.0 * 1024.0))
    } else if bytes >= 1024 {
        format!("{:6.1} KiB", bytes as f64 / 1024.0)
    } else {
        format!("{bytes:6} B  ")
    }
}

fn report<T>(name: &str, input_bytes: usize, f: impl FnMut() -> T) {
    let s = measure_allocs(f);
    let churn = if input_bytes > 0 {
        s.total_bytes as f64 / input_bytes as f64
    } else {
        0.0
    };
    let temp_bytes = s.total_bytes.saturating_sub(s.retained_bytes);
    println!(
        "{name:<38} allocs={:7}  reallocs={:5}  total={}  peak={}  retained={}  temp={}  ({churn:5.2}x B/B)",
        s.allocs,
        s.reallocs,
        fmt_bytes(s.total_bytes),
        fmt_bytes(s.peak_live_bytes),
        fmt_bytes(s.retained_bytes),
        fmt_bytes(temp_bytes),
    );
}

fn main() {
    let w = Workloads::build();

    println!(
        "=== Catalog workload: 500 resources x 4 inputs ({} bytes flat, {} bytes wrapped) ===",
        w.flat_kdl.len(),
        w.wrapped_kdl.len()
    );

    report("catalog/kdl_parse_only", w.flat_kdl.len(), || {
        w.flat_kdl.parse::<KdlDocument>().unwrap()
    });

    let pre_parsed_wrapped: KdlDocument = w.wrapped_kdl.parse().unwrap();
    let pre_source = Source::new(w.wrapped_kdl.clone());
    let default_cfg = ParseConfig::default();
    report("catalog/decode_only", w.wrapped_kdl.len(), || {
        let root = &pre_parsed_wrapped.nodes()[0];
        let ctx = DecodeContext::new(&default_cfg, Some(&pre_source)).with_root_node(root, 0);
        Catalog::decode(root, &ctx).unwrap()
    });

    report("catalog/parse_str_doc (default)", w.flat_kdl.len(), || {
        parse_str_with_config::<Catalog>(&w.flat_kdl, &w.doc_cfg).unwrap()
    });

    report("catalog/parse_str_doc (no_frag)", w.flat_kdl.len(), || {
        parse_str_with_config::<Catalog>(&w.flat_kdl, &w.doc_cfg_no_frag).unwrap()
    });

    report("catalog/parse_str_in (fresh arena)", w.flat_kdl.len(), || {
        let arena = KdlArena::for_source(&w.flat_kdl);
        let parsed = parse_str_in_with_config::<CatalogRef<'_>>(&arena, &w.flat_kdl, &w.doc_cfg)
            .unwrap();
        let n = parsed.entries.len();
        (arena, n)
    });

    let mut reused_arena = KdlArena::for_source(&w.flat_kdl);
    report("catalog/parse_str_in (reused arena)", w.flat_kdl.len(), || {
        reused_arena.reset();
        let parsed =
            parse_str_in_with_config::<CatalogRef<'_>>(&reused_arena, &w.flat_kdl, &w.doc_cfg)
                .unwrap();
        parsed.entries.len()
    });

    report("catalog/to_kdl (wrapped)", w.wrapped_kdl.len(), || {
        to_kdl(&w.catalog, "catalog")
    });

    let mut reused_buf = String::with_capacity(w.wrapped_kdl.len() + 1024);
    report("catalog/render_into_buf", w.wrapped_kdl.len(), || {
        reused_buf.clear();
        w.catalog.render(&mut reused_buf, "catalog", 0).unwrap();
        reused_buf.len()
    });

    report("catalog/to_kdl_document", w.flat_kdl.len(), || {
        to_kdl_document(&w.catalog, "catalog")
    });

    report(
        "catalog/to_kdl_document_with_config",
        w.flat_kdl.len(),
        || to_kdl_document_with_config(&w.catalog, "catalog", &w.doc_cfg),
    );

    report("catalog/render_node_ir", w.wrapped_kdl.len(), || {
        w.catalog.render_node("catalog")
    });

    report("catalog/render_node_in (arena IR)", w.wrapped_kdl.len(), || {
        let arena = KdlArena::with_capacity(w.wrapped_kdl.len() * 5);
        let node = w.catalog.render_node_in(&arena, "catalog");
        let n = node.children.len();
        (arena, n)
    });

    println!(
        "\n=== Deep tree workload: depth=4, breadth=4 ({} bytes) ===",
        w.deep_kdl.len()
    );

    report("deep/parse_str (default)", w.deep_kdl.len(), || {
        parse_str::<Catalog>(&w.deep_kdl).unwrap()
    });

    report("deep/parse_str_in (fresh arena)", w.deep_kdl.len(), || {
        let arena = KdlArena::for_source(&w.deep_kdl);
        let parsed = parse_str_in::<CatalogRef<'_>>(&arena, &w.deep_kdl).unwrap();
        let n = parsed.entries.len();
        (arena, n)
    });

    report("deep/to_kdl", w.deep_kdl.len(), || {
        to_kdl(&w.deep, "catalog")
    });

    let mut deep_buf = String::with_capacity(w.deep_kdl.len() + 1024);
    report("deep/render_into_buf", w.deep_kdl.len(), || {
        deep_buf.clear();
        w.deep.render(&mut deep_buf, "catalog", 0).unwrap();
        deep_buf.len()
    });

    report("deep/to_kdl_document", w.deep_kdl.len(), || {
        to_kdl_document(&w.deep, "catalog")
    });

    report("deep/roundtrip_parse_and_update", w.deep_kdl.len(), || {
        let mut ast = parse_str_roundtrip::<Catalog>(&w.deep_kdl).unwrap();
        if let Some(CatalogEntry::Group(g)) = ast.value_mut().entries.first_mut() {
            g.name = Identifier::new("grp_updated").unwrap();
        }
        ast.to_kdl().unwrap()
    });

    report("deep/roundtrip_in (fresh -> String)", w.deep_kdl.len(), || {
        let arena = KdlArena::for_source(&w.deep_kdl);
        let mut ast = parse_str_roundtrip_in::<CatalogRef<'_>>(&arena, &w.deep_kdl).unwrap();
        if let Some(CatalogEntryRef::Group(g)) = ast.value_mut().entries.first_mut() {
            g.name = ArenaIdent::new("grp_updated").unwrap();
        }
        ast.to_kdl().unwrap()
    });

    let mut rt_arena = KdlArena::for_source(&w.deep_kdl);
    let mut rt_buf = String::with_capacity(w.deep_kdl.len() + 128);
    report("deep/roundtrip_in (reused -> buf)", w.deep_kdl.len(), || {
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

    report("extended_kdl/kdl_parse_only", w.ext_kdl.len(), || {
        w.ext_kdl.parse::<KdlDocument>().unwrap()
    });

    report("extended_kdl/parse_str_doc", w.ext_kdl.len(), || {
        parse_str_with_config::<Catalog>(&w.ext_kdl, &w.doc_cfg).unwrap()
    });

    report("extended_kdl/parse_str_in (fresh)", w.ext_kdl.len(), || {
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

    report("fragments/parse_str_doc", w.frag_kdl.len(), || {
        parse_str_with_config::<Catalog>(&w.frag_kdl, &w.doc_cfg).unwrap()
    });

    report("fragments/parse_str_in (fresh)", w.frag_kdl.len(), || {
        let arena = KdlArena::for_source(&w.frag_kdl);
        let parsed =
            parse_str_in_with_config::<CatalogRef<'_>>(&arena, &w.frag_kdl, &w.doc_cfg).unwrap();
        let n = parsed.entries.len();
        (arena, n)
    });
}
