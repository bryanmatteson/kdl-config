use kdl_config::KdlNode;
use kdl_config_derive::KdlChoice;

#[derive(KdlChoice)]
enum Choice {
    #[kdl(fallback)]
    First(KdlNode),
    #[kdl(fallback)]
    Second(KdlNode),
}

fn main() {}
