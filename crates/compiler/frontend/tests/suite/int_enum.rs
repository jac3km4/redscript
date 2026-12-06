use crate::common;

fn diagnostic_codes(source: &str) -> Vec<String> {
    let mut codes = vec![];
    common::analyze("int_enum.reds", source, |_, _, _, reporter| {
        codes = reporter
            .reported()
            .iter()
            .map(|diagnostic| diagnostic.code().to_owned())
            .collect();
    });
    codes
}

#[test]
fn int_enum_accepts_every_integer_width() {
    for ty in ["Int8", "Int16", "Uint8", "Uint16", "Uint32", "Uint64"] {
        let source = format!(
            "enum Color {{ A = 0, B = 1 }}
             func F(value: {ty}) -> Color {{ return IntEnum<Color>(value); }}"
        );
        let codes = diagnostic_codes(&source);
        assert!(codes.is_empty(), "{ty}: {codes:?}");
    }
}

#[test]
fn int_enum_still_accepts_integer_literals() {
    let codes = diagnostic_codes(
        "enum Color { A = 0, B = 1 }
         func F() -> Color { return IntEnum<Color>(0); }
         func G() -> Color { return IntEnum<Color>(1l); }",
    );
    assert!(codes.is_empty(), "{codes:?}");
}
