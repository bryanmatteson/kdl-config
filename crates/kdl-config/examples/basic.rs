use kdl_config::{KdlNode, parse_str, to_kdl};

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "server", deny_unknown)]
struct Server {
    #[kdl(positional = 0)]
    name: String,
    #[kdl(attr)]
    host: String,
    #[kdl(attr, validate(min = 1, max = 65535))]
    port: u16,
}

fn main() -> Result<(), kdl_config::KdlConfigError> {
    let server: Server = parse_str(r#"server "api" host="127.0.0.1" port=8080"#)?;
    assert_eq!(server.port, 8080);
    print!("{}", to_kdl(&server, "server"));
    Ok(())
}
