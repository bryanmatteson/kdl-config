use kdl_config_derive::KdlNode;
use std::collections::BTreeMap;

#[derive(KdlNode)]
struct Config {
    #[kdl(rest_attrs)]
    extra: BTreeMap<String, String>,
}

fn main() {}
