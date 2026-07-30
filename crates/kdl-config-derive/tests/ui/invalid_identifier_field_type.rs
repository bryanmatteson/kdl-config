use kdl_config_derive::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "config")]
struct Config {
    #[kdl(attr, identifier)]
    value: i64,
}

fn main() {}
