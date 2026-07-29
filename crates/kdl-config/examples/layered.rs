use kdl_config::KdlNode;
use kdl_config::loader::{KdlLoader, LayerInput};

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "server")]
struct Server {
    #[kdl(attr)]
    host: String,
    #[kdl(attr)]
    port: u16,
}

fn main() -> Result<(), kdl_config::loader::LoadError> {
    let server: Server = KdlLoader::new()
        .add_input(LayerInput::text(
            "defaults",
            r#"server host="127.0.0.1" port=8080"#,
        ))
        .add_input(LayerInput::text("local", r#"server port=9090"#))
        .load()?;

    assert_eq!(server.host, "127.0.0.1");
    assert_eq!(server.port, 9090);
    Ok(())
}
