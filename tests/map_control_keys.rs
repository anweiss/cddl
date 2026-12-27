#![cfg(feature = "std")]
#![cfg(not(feature = "lsp"))]

#[cfg(feature = "cbor")]
fn check_cbor(schema: &str, hex: &str, expected: bool) {
  let bytes = hex::decode(hex).unwrap();
  let result = cddl::validator::validate_cbor_from_slice(
    schema,
    &bytes,
    #[cfg(feature = "additional-controls")]
    None,
  );
  assert_eq!(
    result.is_ok(),
    expected,
    "schema: {schema}, CBOR: {hex}, result: {result:?}"
  );
}

#[cfg(feature = "json")]
fn check_json(schema: &str, json: &str, expected: bool) {
  let result = cddl::validator::validate_json_from_str(
    schema,
    json,
    #[cfg(feature = "additional-controls")]
    None,
  );
  assert_eq!(
    result.is_ok(),
    expected,
    "schema: {schema}, JSON: {json}, result: {result:?}"
  );
}

#[cfg(feature = "cbor")]
#[cfg_attr(target_arch = "wasm32", wasm_bindgen_test::wasm_bindgen_test)]
#[cfg_attr(not(target_arch = "wasm32"), test)]
fn cbor_control_operator_keys_apply_to_each_key() {
  for schema in [
    "m = { * (uint .ge 1) => uint }",
    "m = { * key => uint }\nkey = uint .ge 1",
  ] {
    // {}, {1: 1}, {1: 1, 2: 2}
    for hex in ["a0", "a10101", "a201010202"] {
      check_cbor(schema, hex, true);
    }
    // {-1: 1}, {1: "x"}
    for hex in ["a12001", "a1016178"] {
      check_cbor(schema, hex, false);
    }
  }
  // (key type, a matching map, a non-matching map)
  for (key, matching, other) in [
    ("uint .ge 1", "a10101", "a10001"),
    ("int .gt -2", "a12001", "a12101"),
    ("uint .lt 3", "a10101", "a10301"),
    ("int .le -2", "a12101", "a12001"),
    ("uint .eq 2", "a10201", "a10301"),
    ("uint .ne 2", "a10301", "a10201"),
    ("uint .and int", "a10101", "a12001"),
    ("uint .within int", "a10101", "a12001"),
    ("tstr .size 2", "a162616201", "a16361626301"),
    ("tstr .regexp \"a.*\"", "a1616101", "a1616201"),
  ] {
    let schema = format!("m = {{ * ({key}) => uint }}");
    check_cbor(&schema, matching, true);
    check_cbor(&schema, other, false);
  }
  // Control keys keep working next to other map entries.
  let schema = "m = { ? 1: tstr, * (uint .ge 1) => any }";
  check_cbor(schema, "a1016454657374", true);
  check_cbor(schema, "a1026454657374", true);
  check_cbor(schema, "a1006454657374", false);

  for occurrence in ["", "?", "+"] {
    let schema = format!("m = {{ {occurrence} (uint .ge 1) => uint }}");
    check_cbor(&schema, "a10101", true);
    check_cbor(&schema, "a0", occurrence == "?");
  }
}

#[cfg(feature = "json")]
#[cfg_attr(target_arch = "wasm32", wasm_bindgen_test::wasm_bindgen_test)]
#[cfg_attr(not(target_arch = "wasm32"), test)]
fn json_control_operator_keys_apply_to_each_key() {
  for schema in [
    "m = { * (tstr .size 2) => uint }",
    "m = { * key => uint }\nkey = tstr .size 2",
  ] {
    check_json(schema, "{}", true);
    check_json(schema, r#"{"ab":1,"cd":2}"#, true);
    check_json(schema, r#"{"abc":1}"#, false);
    check_json(schema, r#"{"ab":"x"}"#, false);
  }
  for (key, matching, other) in [
    ("tstr .regexp \"a.*\"", "ab", "cd"),
    ("tstr .eq \"ab\"", "ab", "cd"),
    ("tstr .ne \"ab\"", "cd", "ab"),
    ("tstr .and (tstr .size 2)", "ab", "abc"),
  ] {
    let schema = format!("m = {{ * ({key}) => uint }}");
    check_json(&schema, &format!(r#"{{"{matching}":1}}"#), true);
    check_json(&schema, &format!(r#"{{"{other}":1}}"#), false);
  }
  let schema = "m = { (tstr .size 2) => uint }";
  check_json(schema, r#"{"ab":1}"#, true);
  check_json(schema, "{}", false);
}
