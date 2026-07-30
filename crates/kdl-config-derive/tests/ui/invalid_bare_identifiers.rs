use kdl_config_derive::KdlNode;

#[derive(KdlNode)]
#[kdl(bare_identifiers = "yes")]
struct Config {
    #[kdl(attr)]
    value: String,
}

fn main() {}
