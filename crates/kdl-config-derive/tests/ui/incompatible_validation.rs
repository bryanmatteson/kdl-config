use kdl_config::KdlNode;

#[derive(KdlNode)]
#[kdl(node = "config")]
struct Config {
    #[kdl(validate(min = 1))]
    value: String,
}

fn main() {}
