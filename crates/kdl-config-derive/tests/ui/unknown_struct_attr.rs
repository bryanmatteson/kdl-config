use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "config", deny_unkown)]
struct Config {
    value: String,
}

fn main() {}
