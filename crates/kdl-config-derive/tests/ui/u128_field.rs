use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "config")]
struct Config {
    value: u128,
}

fn main() {}
