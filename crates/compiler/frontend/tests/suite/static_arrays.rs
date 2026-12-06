use crate::common;

fn diagnostic_codes(source: &str) -> Vec<String> {
    let mut codes = vec![];
    common::analyze("static_arrays.reds", source, |_, _, _, reporter| {
        codes = reporter
            .reported()
            .iter()
            .map(|diagnostic| diagnostic.code().to_owned())
            .collect();
    });
    codes
}

#[test]
fn non_resizing_array_intrinsics_accept_fixed_size_arrays() {
    for expression in [
        "ArraySize(a)",
        "ArrayFindFirst(a, 2)",
        "ArrayFindLast(a, 2)",
        "ArrayContains(a, 2)",
        "ArrayCount(a, 2)",
        "ArrayLast(a)",
    ] {
        let source = format!(
            "func F(a: [Int32; 3]) -> Int32 {{ let value = {expression}; return 0; }}"
        );
        let codes = diagnostic_codes(&source);
        assert!(codes.is_empty(), "{expression}: {codes:?}");
    }
}

#[test]
fn resizing_array_intrinsics_reject_fixed_size_arrays() {
    for expression in [
        "ArrayPush(a, 2)",
        "ArrayClear(a)",
        "ArrayResize(a, 1)",
        "ArraySort(a)",
    ] {
        let source = format!("func F(a: [Int32; 3]) {{ {expression}; }}");
        let codes = diagnostic_codes(&source);
        assert!(!codes.is_empty(), "{expression} unexpectedly compiled");
    }
}

#[test]
fn dynamic_arrays_keep_using_the_general_overload() {
    let source = "
        func F(a: array<Int32>) -> Int32 {
            let size = ArraySize(a);
            let last = ArrayLast(a);
            return 0;
        }
    ";
    let codes = diagnostic_codes(source);
    assert!(codes.is_empty(), "{codes:?}");
}

#[test]
fn explicit_type_arguments_may_omit_the_trailing_size() {
    for expression in ["ArraySize<Int32>(a)", "ArrayLast<Int32>(a)"] {
        let source = format!(
            "func F(a: [Int32; 3]) -> Int32 {{ let value = {expression}; return 0; }}"
        );
        let codes = diagnostic_codes(&source);
        assert!(codes.is_empty(), "{expression}: {codes:?}");
    }
}

#[test]
fn explicit_type_arguments_use_the_authored_parameter_count() {
    // The generated variant's trailing size parameter is implicit, so two or
    // more written arguments are still one too many.
    for arguments in ["Int32, Int32", "Int32, Int32, Int32"] {
        let source = format!(
            "func F(a: [Int32; 3]) -> Int32 {{ let value = ArraySize<{arguments}>(a); return 0; }}"
        );
        let codes = diagnostic_codes(&source);
        assert_eq!(codes, ["INVALID_TYPE_ARG_COUNT"], "{arguments}: {codes:?}");
    }
}
