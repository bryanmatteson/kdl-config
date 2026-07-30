use kdl_config_derive::KdlChoice;

#[derive(KdlChoice)]
enum Choice {
    #[kdl(fallback)]
    Other(String),
}

fn main() {}
