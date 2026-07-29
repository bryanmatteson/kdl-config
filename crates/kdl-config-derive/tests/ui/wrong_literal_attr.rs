use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = 42)]
struct Config {
    #[kdl(container = 42)]
    value: String,
}

fn main() {}
