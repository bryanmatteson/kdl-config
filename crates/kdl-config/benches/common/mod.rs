#![allow(dead_code)]

use std::collections::BTreeMap;

use kdl_config::{
    ArenaIdent, ArenaNode, ArenaValue, Identifier, KdlChoice, KdlNode, ParseConfig, RootMode,
    Value, parse_str_with_config, to_kdl, to_kdl_document,
};

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "catalog", bare_identifiers)]
pub struct Catalog {
    #[kdl(children_any)]
    pub entries: Vec<CatalogEntry>,
}

#[derive(Debug, Clone, PartialEq, KdlChoice)]
#[kdl(rename_all = "kebab-case")]
pub enum CatalogEntry {
    Resource(Resource),
    Group(Group),
    #[kdl(name = "marker")]
    Marker,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "resource", bare_identifiers)]
pub struct Resource {
    #[kdl(positional = 0)]
    pub name: Identifier,
    #[kdl(attr)]
    pub provider: Identifier,
    #[kdl(attr)]
    pub region: String,
    #[kdl(attr, default = 1)]
    pub replicas: u32,
    #[kdl(attr, default = 0.5)]
    pub weight: f64,
    #[kdl(attr, default)]
    pub enabled: bool,
    #[kdl(attr, default)]
    pub public: bool,
    #[kdl(children, name = "input")]
    pub inputs: Vec<InputField>,
    #[kdl(rest_attrs)]
    pub extra_attrs: BTreeMap<String, Value>,
    #[kdl(rest_children)]
    pub extra_children: Vec<kdl::KdlNode>,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "input", bare_identifiers)]
pub struct InputField {
    #[kdl(positional = 0)]
    pub name: Identifier,
    #[kdl(attr, name = "type")]
    pub kind: Identifier,
    #[kdl(attr, default)]
    pub required: bool,
    #[kdl(attr)]
    pub default_value: Option<String>,
}

#[derive(Debug, Clone, PartialEq, KdlNode)]
#[kdl(node = "group", bare_identifiers)]
pub struct Group {
    #[kdl(positional = 0)]
    pub name: Identifier,
    #[kdl(children_any)]
    pub items: Vec<CatalogEntry>,
}

/// Arena-backed 1:1 counterpart to [`Catalog`] (zero per-node/per-string heap allocations).
#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "catalog", bare_identifiers)]
pub struct CatalogRef<'a> {
    #[kdl(children_any)]
    pub entries: &'a mut [CatalogEntryRef<'a>],
}

#[derive(Debug, PartialEq, KdlChoice)]
#[kdl(rename_all = "kebab-case")]
pub enum CatalogEntryRef<'a> {
    Resource(ResourceRef<'a>),
    Group(GroupRef<'a>),
    #[kdl(name = "marker")]
    Marker,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "resource", bare_identifiers)]
pub struct ResourceRef<'a> {
    #[kdl(positional = 0)]
    pub name: ArenaIdent<'a>,
    #[kdl(attr)]
    pub provider: ArenaIdent<'a>,
    #[kdl(attr)]
    pub region: &'a str,
    #[kdl(attr, default = 1)]
    pub replicas: u32,
    #[kdl(attr, default = 0.5)]
    pub weight: f64,
    #[kdl(attr, default)]
    pub enabled: bool,
    #[kdl(attr, default)]
    pub public: bool,
    #[kdl(children, name = "input")]
    pub inputs: &'a mut [InputFieldRef<'a>],
    #[kdl(rest_attrs)]
    pub extra_attrs: &'a [(&'a str, ArenaValue<'a>)],
    #[kdl(rest_children)]
    pub extra_children: &'a [ArenaNode<'a>],
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "input", bare_identifiers)]
pub struct InputFieldRef<'a> {
    #[kdl(positional = 0)]
    pub name: ArenaIdent<'a>,
    #[kdl(attr, name = "type")]
    pub kind: ArenaIdent<'a>,
    #[kdl(attr, default)]
    pub required: bool,
    #[kdl(attr)]
    pub default_value: Option<&'a str>,
}

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "group", bare_identifiers)]
pub struct GroupRef<'a> {
    #[kdl(positional = 0)]
    pub name: ArenaIdent<'a>,
    #[kdl(children_any)]
    pub items: &'a mut [CatalogEntryRef<'a>],
}

pub struct Workloads {
    pub catalog: Catalog,
    pub deep: Catalog,
    pub doc_cfg: ParseConfig,
    pub doc_cfg_no_frag: ParseConfig,
    pub flat_kdl: String,
    pub wrapped_kdl: String,
    pub deep_kdl: String,
    pub ext_kdl: String,
    pub frag_kdl: String,
}

impl Workloads {
    pub fn build() -> Self {
        let catalog = build_catalog(500, 4);
        let doc_cfg = ParseConfig {
            root_mode: RootMode::Document {
                name: "catalog".to_string(),
            },
            ..ParseConfig::default()
        };
        let doc_cfg_no_frag = ParseConfig {
            expand_fragments: false,
            ..doc_cfg.clone()
        };

        let flat_kdl = to_kdl_document(&catalog, "catalog");
        let wrapped_kdl = to_kdl(&catalog, "catalog");
        let parsed_check: Catalog =
            parse_str_with_config(&flat_kdl, &doc_cfg).expect("valid flat kdl");
        assert_eq!(parsed_check.entries.len(), catalog.entries.len());

        let deep = build_deep_catalog(4, 4);
        let deep_kdl = to_kdl(&deep, "catalog");

        let ext_kdl = build_extended_kdl_catalog(500, 4);
        let ext_parsed: Catalog =
            parse_str_with_config(&ext_kdl, &doc_cfg).expect("valid extended kdl");
        assert_eq!(ext_parsed.entries.len(), 500);
        if let CatalogEntry::Resource(r) = &ext_parsed.entries[0] {
            assert_eq!(r.inputs.len(), 4);
            assert!(r.extra_children.is_empty());
        }

        let frag_kdl = build_fragment_document(200);
        let frag_parsed: Catalog =
            parse_str_with_config(&frag_kdl, &doc_cfg).expect("valid fragment kdl");
        assert_eq!(frag_parsed.entries.len(), 200);
        if let CatalogEntry::Resource(r) = &frag_parsed.entries[0] {
            assert_eq!(r.inputs.len(), 1);
            assert!(r.extra_children.is_empty());
        }

        Self {
            catalog,
            deep,
            doc_cfg,
            doc_cfg_no_frag,
            flat_kdl,
            wrapped_kdl,
            deep_kdl,
            ext_kdl,
            frag_kdl,
        }
    }
}

pub fn build_catalog(resource_count: usize, inputs_per_resource: usize) -> Catalog {
    let mut entries = Vec::with_capacity(resource_count);
    for i in 0..resource_count {
        let mut inputs = Vec::with_capacity(inputs_per_resource);
        for j in 0..inputs_per_resource {
            inputs.push(InputField {
                name: Identifier::new(format!("field_{j}")).unwrap(),
                kind: Identifier::new(if j % 2 == 0 { "string" } else { "integer" }).unwrap(),
                required: j % 3 == 0,
                default_value: if j % 2 == 0 {
                    Some(format!("val_{i}_{j}"))
                } else {
                    None
                },
            });
        }
        let mut extra_attrs = BTreeMap::new();
        if i % 4 == 0 {
            extra_attrs.insert("owner".to_string(), Value::from(format!("team_{}", i % 8)));
        }
        entries.push(CatalogEntry::Resource(Resource {
            name: Identifier::new(format!("res_{i:04}")).unwrap(),
            provider: Identifier::new(match i % 3 {
                0 => "aws",
                1 => "gcp",
                _ => "azure",
            })
            .unwrap(),
            region: format!("us-east-{}", (i % 4) + 1),
            replicas: (i % 5 + 1) as u32,
            weight: 0.25 * ((i % 4) + 1) as f64,
            enabled: i % 2 == 0,
            public: i % 5 == 0,
            inputs,
            extra_attrs,
            extra_children: Vec::new(),
        }));
    }
    Catalog { entries }
}

pub fn build_deep_catalog(depth: usize, breadth: usize) -> Catalog {
    fn build_group(depth: usize, breadth: usize, prefix: &str) -> CatalogEntry {
        if depth == 0 {
            CatalogEntry::Resource(Resource {
                name: Identifier::new(format!("leaf_{prefix}")).unwrap(),
                provider: Identifier::new("aws").unwrap(),
                region: "us-west-2".to_string(),
                replicas: 2,
                weight: 1.0,
                enabled: true,
                public: false,
                inputs: vec![
                    InputField {
                        name: Identifier::new("cidr").unwrap(),
                        kind: Identifier::new("string").unwrap(),
                        required: true,
                        default_value: Some("10.0.0.0/16".to_string()),
                    },
                    InputField {
                        name: Identifier::new("tags").unwrap(),
                        kind: Identifier::new("map").unwrap(),
                        required: false,
                        default_value: None,
                    },
                ],
                extra_attrs: BTreeMap::new(),
                extra_children: Vec::new(),
            })
        } else {
            let items = (0..breadth)
                .map(|i| build_group(depth - 1, breadth, &format!("{prefix}_{i}")))
                .collect();
            CatalogEntry::Group(Group {
                name: Identifier::new(format!("grp_{prefix}")).unwrap(),
                items,
            })
        }
    }

    let entries = (0..breadth)
        .map(|i| build_group(depth - 1, breadth, &i.to_string()))
        .collect();
    Catalog { entries }
}

pub fn build_extended_kdl_catalog(resource_count: usize, inputs_per_resource: usize) -> String {
    let mut out = String::with_capacity(resource_count * 380);
    out.push_str("/* Extended KDL v2 catalog /* nested comment */ */\n");
    for i in 0..resource_count {
        if i % 10 == 0 {
            out.push_str(&format!(
                "/- skipped_resource old_{i:04} provider=legacy {{ input x type=string }}\n"
            ));
        }
        let provider = match i % 3 {
            0 => "aws",
            1 => "gcp",
            _ => "azure",
        };
        let region = format!("us-east-{}", (i % 4) + 1);
        let replicas = (i % 5) + 1;
        out.push_str(&format!(
            "resource res_{i:04} provider={provider} region=#\"{region}\"# replicas=(u32)0_0{replicas} weight=0.5_0 /- deprecated=#true"
        ));
        if i % 2 == 0 {
            out.push_str(" enabled");
        }
        out.push_str(" {\n");
        for j in 0..inputs_per_resource {
            let kind = if j % 2 == 0 { "string" } else { "integer" };
            out.push_str(&format!("    input field_{j} type={kind}"));
            if j % 3 == 0 {
                out.push_str(" required");
            }
            if j % 2 == 0 {
                out.push_str(&format!(" default_value=\"val_{i}_{j}\""));
            }
            out.push_str(";\n");
        }
        out.push_str("}\n");
    }
    out
}

pub fn build_fragment_document(resource_count: usize) -> String {
    let mut out = String::new();
    out.push_str("&defaults resource provider=aws region=\"us-east-1\" replicas=2 weight=0.5 {\n");
    out.push_str("    input name type=string required\n");
    out.push_str("}\n");
    for i in 0..resource_count {
        out.push_str(&format!(
            "resource res_{i:04} *defaults enabled=#true public=#false\n"
        ));
    }
    out
}

/// Snapshot of thread CPU time and hardware performance counters (instructions/cycles).
#[derive(Debug, Clone, Copy, Default)]
pub struct CpuCounters {
    pub cpu_ns: u64,
    pub instructions: Option<u64>,
    pub cycles: Option<u64>,
}

impl CpuCounters {
    pub fn delta(self, start: Self) -> Self {
        Self {
            cpu_ns: self.cpu_ns.saturating_sub(start.cpu_ns),
            instructions: match (self.instructions, start.instructions) {
                (Some(end), Some(st)) => Some(end.saturating_sub(st)),
                _ => None,
            },
            cycles: match (self.cycles, start.cycles) {
                (Some(end), Some(st)) => Some(end.saturating_sub(st)),
                _ => None,
            },
        }
    }
}

#[cfg(target_os = "macos")]
pub fn sample_cpu_counters() -> CpuCounters {
    // From macOS SDK <sys/resource.h>: struct rusage_info_v4 (RUSAGE_INFO_V4 = 4).
    const RUSAGE_INFO_V4: i32 = 4;
    // From macOS SDK <_time.h>: _CLOCK_THREAD_CPUTIME_ID = 16.
    const CLOCK_THREAD_CPUTIME_ID: i32 = 16;

    #[repr(C)]
    struct RusageInfoV4 {
        ri_uuid: [u8; 16],
        ri_user_time: u64,
        ri_system_time: u64,
        ri_pkg_idle_wkups: u64,
        ri_interrupt_wkups: u64,
        ri_pageins: u64,
        ri_wired_size: u64,
        ri_resident_size: u64,
        ri_phys_footprint: u64,
        ri_proc_start_abstime: u64,
        ri_proc_exit_abstime: u64,
        ri_child_user_time: u64,
        ri_child_system_time: u64,
        ri_child_pkg_idle_wkups: u64,
        ri_child_interrupt_wkups: u64,
        ri_child_pageins: u64,
        ri_child_elapsed_abstime: u64,
        ri_diskio_bytesread: u64,
        ri_diskio_byteswritten: u64,
        ri_cpu_time_qos_default: u64,
        ri_cpu_time_qos_maintenance: u64,
        ri_cpu_time_qos_background: u64,
        ri_cpu_time_qos_utility: u64,
        ri_cpu_time_qos_legacy: u64,
        ri_cpu_time_qos_user_initiated: u64,
        ri_cpu_time_qos_user_interactive: u64,
        ri_billed_system_time: u64,
        ri_serviced_system_time: u64,
        ri_logical_writes: u64,
        ri_lifetime_max_phys_footprint: u64,
        ri_instructions: u64,
        ri_cycles: u64,
        ri_billed_energy: u64,
        ri_serviced_energy: u64,
        ri_interval_max_phys_footprint: u64,
        ri_runnable_time: u64,
    }

    unsafe extern "C" {
        fn clock_gettime_nsec_np(clock_id: i32) -> u64;
        fn proc_pid_rusage(pid: i32, flavor: i32, buffer: *mut RusageInfoV4) -> i32;
    }

    let cpu_ns = unsafe { clock_gettime_nsec_np(CLOCK_THREAD_CPUTIME_ID) };
    let mut info = std::mem::MaybeUninit::<RusageInfoV4>::zeroed();
    let rc = unsafe {
        proc_pid_rusage(
            std::process::id() as i32,
            RUSAGE_INFO_V4,
            info.as_mut_ptr(),
        )
    };
    if rc == 0 {
        let info = unsafe { info.assume_init() };
        let instructions = (info.ri_instructions > 0).then_some(info.ri_instructions);
        let cycles = (info.ri_cycles > 0).then_some(info.ri_cycles);
        CpuCounters {
            cpu_ns,
            instructions,
            cycles,
        }
    } else {
        CpuCounters {
            cpu_ns,
            instructions: None,
            cycles: None,
        }
    }
}

#[cfg(target_os = "linux")]
pub fn sample_cpu_counters() -> CpuCounters {
    const CLOCK_THREAD_CPUTIME_ID: i32 = 3;

    #[repr(C)]
    struct Timespec {
        tv_sec: i64,
        tv_nsec: i64,
    }

    unsafe extern "C" {
        fn clock_gettime(clk_id: i32, tp: *mut Timespec) -> i32;
    }

    let mut ts = Timespec {
        tv_sec: 0,
        tv_nsec: 0,
    };
    let cpu_ns = if unsafe { clock_gettime(CLOCK_THREAD_CPUTIME_ID, &mut ts) } == 0 {
        (ts.tv_sec as u64)
            .saturating_mul(1_000_000_000)
            .saturating_add(ts.tv_nsec as u64)
    } else {
        0
    };
    CpuCounters {
        cpu_ns,
        instructions: None,
        cycles: None,
    }
}

#[cfg(not(any(target_os = "macos", target_os = "linux")))]
pub fn sample_cpu_counters() -> CpuCounters {
    CpuCounters::default()
}
