use kdl_config_derive::KdlNode;
use std::collections::BTreeMap;

struct Value;

#[derive(KdlNode)]
enum Config {
    Entry {
        #[kdl(rest_attrs)]
        extra: BTreeMap<String, Value>,
    },
}

fn main() {}
