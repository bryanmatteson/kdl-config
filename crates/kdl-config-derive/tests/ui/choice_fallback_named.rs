use kdl_config::KdlNode;
use kdl_config_derive::KdlChoice;

#[derive(KdlChoice)]
enum Choice {
    #[kdl(fallback, name = "other")]
    Other(KdlNode),
}

fn main() {}
