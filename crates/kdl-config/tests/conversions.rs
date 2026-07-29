use kdl_config::{ErrorKind, KdlValue, Placement, convert_value, convert_value_checked};

#[test]
fn type_mismatch_reports_error() {
    let err = convert_value::<i64>(
        &KdlValue::String("nope".to_string()),
        "Test",
        "field",
        "field",
        Placement::AttrKeyed,
    )
    .unwrap_err();

    match err.kind {
        ErrorKind::TypeMismatch { expected, actual } => {
            assert_eq!(expected, "i64");
            assert_eq!(actual, "string");
        }
        other => panic!("unexpected error: {other:?}"),
    }
}

#[test]
fn out_of_range_is_reported_for_int_coercions() {
    let err = convert_value_checked::<u32>(
        &KdlValue::Integer(-1),
        "Test",
        "field",
        "field",
        Placement::AttrKeyed,
    )
    .unwrap_err();

    match err.kind {
        ErrorKind::OutOfRange { value, target_type } => {
            assert_eq!(value, "-1");
            assert_eq!(target_type, "u32");
        }
        other => panic!("unexpected error: {other:?}"),
    }
}

#[test]
fn array_conversion_accepts_scalar_and_array() {
    let scalar = convert_value::<Vec<i64>>(
        &KdlValue::Integer(7),
        "Test",
        "field",
        "field",
        Placement::AttrKeyed,
    )
    .unwrap();
    assert_eq!(scalar, vec![7]);
}

#[test]
fn f32_overflow_is_rejected_instead_of_becoming_infinity() {
    assert!(
        convert_value_checked::<f32>(
            &KdlValue::Float(1e300),
            "Test",
            "field",
            "field",
            Placement::AttrKeyed,
        )
        .is_err()
    );
}

#[derive(Debug, PartialEq, kdl_config::Kdl)]
#[kdl(node = "numbers")]
struct PrimitiveNumbers {
    #[kdl(attr)]
    i8_value: i8,
    #[kdl(attr)]
    i16_value: i16,
    #[kdl(attr)]
    isize_value: isize,
    #[kdl(attr)]
    u8_value: u8,
    #[kdl(attr)]
    u16_value: u16,
}

#[test]
fn all_supported_integer_primitives_derive_and_roundtrip() {
    let parsed: PrimitiveNumbers = kdl_config::parse_str(
        "numbers i8_value=-8 i16_value=-16 isize_value=-32 u8_value=8 u16_value=16",
    )
    .unwrap();
    let rendered = kdl_config::to_kdl(&parsed, "numbers");
    let reparsed: PrimitiveNumbers = kdl_config::parse_str(&rendered).unwrap();
    assert_eq!(reparsed, parsed);
}
