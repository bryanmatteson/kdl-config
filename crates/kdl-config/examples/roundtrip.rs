use kdl_config::{KdlNode, parse_str_roundtrip};

#[derive(Debug, PartialEq, KdlNode)]
#[kdl(node = "server")]
struct Server {
    #[kdl(attr)]
    port: u16,
}

fn main() -> Result<(), kdl_config::KdlConfigError> {
    let source = "server port=8080 // keep this comment\n";
    let mut document = parse_str_roundtrip::<Server>(source)?;
    document.value_mut().port = 9090;

    let rendered = document.to_kdl()?;
    assert!(rendered.contains("port=9090"));
    assert!(rendered.contains("// keep this comment"));
    print!("{rendered}");
    Ok(())
}
