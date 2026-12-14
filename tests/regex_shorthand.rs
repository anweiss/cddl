#![cfg(all(
  feature = "json",
  feature = "cbor",
  not(feature = "lsp"),
  not(target_arch = "wasm32")
))]

#[test]
fn regexp_preserves_shorthands_and_escaped_backslashes() {
  for (pattern, matches, rejects) in [
    (r"^\\w+$", "abc", "!"),
    (r"^\\d+$", "12", "d"),
    (r"^\\s$", " ", "s"),
    (r"^\\W\\D\\S$", "!a!", "1a!"),
    (r"^\u{e9}\\w$", "éx", "é!"),
    (r"^\\\\w$", r"\w", "w"),
  ] {
    let schema = format!(r#"a = tstr .regexp "{pattern}""#);
    for (value, valid) in [(matches, true), (rejects, false)] {
      let json = serde_json::to_string(value).unwrap();
      let mut cbor = Vec::new();
      ciborium::into_writer(&value, &mut cbor).unwrap();
      assert_eq!(
        cddl::validate_json_from_str(
          &schema,
          &json,
          #[cfg(feature = "additional-controls")]
          None,
        )
        .is_ok(),
        valid,
        "{pattern}: {value:?}"
      );
      assert_eq!(
        cddl::validate_cbor_from_slice(
          &schema,
          &cbor,
          #[cfg(feature = "additional-controls")]
          None,
        )
        .is_ok(),
        valid,
        "{pattern}: {value:?}"
      );
    }
  }
}
