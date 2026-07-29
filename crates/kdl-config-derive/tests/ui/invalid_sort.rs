use kdl_config_derive::KdlNode;

#[derive(KdlNode)]
#[kdl(sort = "random")]
struct Config {
    value: String,
}

fn main() {}
