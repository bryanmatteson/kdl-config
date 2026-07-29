use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "config", schema(descriptino = "typo"))]
struct Config {
    #[kdl(schema(descriptino = "typo"))]
    value: String,
}

fn main() {}
