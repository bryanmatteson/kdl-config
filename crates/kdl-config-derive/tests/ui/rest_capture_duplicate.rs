use kdl_config_derive::KdlNode;
use std::collections::BTreeMap;

struct Value;

#[derive(KdlNode)]
struct Config {
    #[kdl(rest_attrs)]
    first: BTreeMap<String, Value>,
    #[kdl(rest_attrs)]
    second: BTreeMap<String, Value>,
}

fn main() {}
