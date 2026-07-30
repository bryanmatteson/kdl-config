use kdl_config_derive::KdlNode;

#[derive(KdlNode)]
struct Config {
    #[kdl(rest_children)]
    extra: Vec<String>,
}

fn main() {}
