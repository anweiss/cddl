#![cfg(all(
  feature = "json",
  feature = "cbor",
  not(feature = "lsp"),
  not(target_arch = "wasm32")
))]

fn results(schema: &str, data: &str) -> [Result<(), String>; 2] {
  let value: serde_json::Value = serde_json::from_str(data).unwrap();
  let mut cbor = Vec::new();
  ciborium::into_writer(&value, &mut cbor).unwrap();
  let json_result = cddl::validate_json_from_str(
    schema,
    data,
    #[cfg(feature = "additional-controls")]
    None,
  );
  let cbor_result = cddl::validate_cbor_from_slice(
    schema,
    &cbor,
    #[cfg(feature = "additional-controls")]
    None,
  );
  [
    json_result.map_err(|error| error.to_string()),
    cbor_result.map_err(|error| error.to_string()),
  ]
}

fn check(schema: &str, data: &str, valid: bool) {
  for result in results(schema, data) {
    assert_eq!(result.is_ok(), valid, "{schema}: {result:?}");
  }
}

fn check_limit(schema: &str, data: &str, expected: &str) {
  for result in results(schema, data) {
    let error = result.unwrap_err();
    assert!(error.contains(expected), "{}: {}", schema, error);
  }
}

#[test]
fn unwrap_contributes_members_to_the_outer_map() {
  check(
    "r = { ~m }\nm = { a: tstr, b: int }",
    r#"{"a":"x","b":1}"#,
    true,
  );
  for schema in [
    "r = { b: int, ~m }\nm = { a: tstr }",
    "r = { ~m, b: int }\nm = { a: tstr }",
    "r = { b: int, ~m }\nm = another\nanother = { a: tstr }",
    "r = { b: int, ~m<tstr> }\nm<T> = { a: T }",
    "r = { b: int, ~m }\nm = [a: tstr]",
    "r = { b: int, ~m<tstr> }\nm<T> = [a: T]",
  ] {
    check(schema, r#"{"a":"x","b":1}"#, true);
    check(schema, r#"{"a":1,"b":1}"#, false);
    check(schema, r#"{"a":"x"}"#, false);
    check(schema, r#"{"a":"x","b":1,"extra":2}"#, false);
  }
}

#[test]
fn map_equality_counts_unwrapped_members() {
  let schema = "r = { a: 1, b: 2 } .eq { ~members }\nmembers = { a: 1, b: 2 }";
  check(schema, r#"{"a":1,"b":2}"#, true);
  check(schema, r#"{"a":1}"#, false);
  check(schema, r#"{"a":1,"b":3}"#, false);
  let different = "r = { a: 1 } .eq { ~members }\nmembers = { a: 2 }";
  check(different, r#"{"a":2}"#, false);
  let repeated = "r = { * tstr => int } .eq { + tstr => 1 }";
  check(repeated, r#"{"a":1,"b":1}"#, true);
  check(repeated, r#"{"a":1,"b":2}"#, false);
}

#[test]
fn map_inequality_inverts_the_complete_controller_match() {
  let schema = "r = { a: int } .ne { ~excluded }\nexcluded = { a: 1 }";
  check(schema, r#"{"a":1}"#, false);
  check(schema, r#"{"a":2}"#, true);
  check(schema, r#"{"a":"wrong"}"#, false);
  check(schema, "true", false);
  check(
    "r = { a: int, b: int } .ne { * tstr => int }",
    r#"{"a":1,"b":2}"#,
    false,
  );
}

#[test]
fn a_required_repetition_keeps_an_incomplete_value_match() {
  for key in ["tstr", "(tstr / uint)"] {
    for (member, data) in [
      ("box<row>", r#"{"a":{}}"#),
      ("[box<row>]", r#"{"a":[{}],"b":false}"#),
    ] {
      let schema = format!(
        "r = {{ * tstr => any }} .ne {{ + {key} => {member}, * tstr => any // missing: bool }}\n\
         box<T> = ~T\nrow = {{}} .eq {{}}"
      );
      check_limit(&schema, data, "validation incomplete");
    }
  }
}

#[test]
fn incomplete_numeric_controller_does_not_hide_an_independent_arm() {
  let rules = "box<T> = ~T\nrow = #6.100(uint) .eq #6.100(uint)";
  let partial = "uint .lt (1 .ne box<row>)";
  check_limit(
    &format!("r = {partial}\n{rules}"),
    "0",
    "validation incomplete",
  );
  check(&format!("r = ({partial}) / uint\n{rules}"), "0", true);
}

#[test]
fn a_required_batched_unwrap_keeps_an_incomplete_key_match() {
  let rules =
    "row = {(box<bad> / \"b\") => bool}\nbox<T> = ~T\nbad = #6.100(tstr) .eq #6.100(tstr)";
  let schema = format!("r = {{ * tstr => any }} .ne {{ + ~row, * tstr => any }}\n{rules}");
  check_limit(&schema, r#"{"a":true}"#, "validation incomplete");
  check_limit(&schema, r#"{"a":true,"b":false}"#, "must not match");
}

#[test]
fn a_required_cbor_controlled_key_keeps_an_incomplete_key_match() {
  use ciborium::value::Value;

  let data = Value::Map(vec![(Value::Map(vec![]), Value::Text("ok".into()))]);
  let mut bytes = Vec::new();
  ciborium::into_writer(&data, &mut bytes).unwrap();
  for member in [
    "({} .eq { ~row }) => tstr",
    "+ ({} .eq { ~row }) => tstr",
    "+ ~repeated",
  ] {
    let schema = format!(
      "r = {{ * any => any }} .ne {{ {member}, * any => any }}\n\
       row = {{}} .eq {{}}\nrepeated = {{ ({{}} .eq {{ ~row }}) => tstr }}"
    );
    let error = cddl::validate_cbor_from_slice(
      &schema,
      &bytes,
      #[cfg(feature = "additional-controls")]
      None,
    )
    .unwrap_err();
    assert!(
      error.to_string().contains("validation incomplete"),
      "{}",
      error
    );
  }
}

#[test]
fn cbor_map_key_conjunction_matches_both_operands_on_one_pair() {
  use ciborium::value::Value;

  let key = |n: i32| Value::Map(vec![(Value::Text("a".into()), Value::Integer(n.into()))]);
  for control in [".and", ".within"] {
    for (second, key_number, valid) in [("2", 2, false), ("1", 1, true)] {
      let schema = format!(
        "r = {{ (({{ a: int }} .eq {{ a: 1 }}) {control} ({{ a: int }} .eq {{ a: {second} }})) => tstr }}"
      );
      let value = Value::Map(vec![(key(key_number), Value::Text("ok".into()))]);
      let mut bytes = Vec::new();
      ciborium::into_writer(&value, &mut bytes).unwrap();
      let result = cddl::validate_cbor_from_slice(
        &schema,
        &bytes,
        #[cfg(feature = "additional-controls")]
        None,
      );
      assert_eq!(result.is_ok(), valid, "{schema}: {result:?}");
    }
  }
}

#[test]
fn cbor_conjunction_cut_can_reclaim_an_array_key() {
  use ciborium::value::Value;

  let key = Value::Array(vec![Value::Integer(0.into())]);
  for control in [".and", ".within"] {
    let schema = format!("r = {{ any => any, ([uint] {control} [uint]) ^ => tstr }}");
    for (value, valid) in [(Value::Text("ok".into()), true), (Value::Bool(true), false)] {
      let map = Value::Map(vec![
        (key.clone(), value),
        (Value::Bool(false), Value::Bool(true)),
      ]);
      let mut bytes = Vec::new();
      ciborium::into_writer(&map, &mut bytes).unwrap();
      let result = cddl::validate_cbor_from_slice(
        &schema,
        &bytes,
        #[cfg(feature = "additional-controls")]
        None,
      );
      assert_eq!(result.is_ok(), valid, "{schema}: {result:?}");
    }
  }
}

#[test]
fn negated_map_choices_require_complete_coverage() {
  for controller in [
    "{ a: int // a: int, b: 2 }",
    "{ (a: int // a: int, b: 2) }",
    "{ g }\ng = (a: int // a: int, b: 2)",
  ] {
    let schema = format!("r = {{ a: int, b: int }} .ne {controller}");
    check(&schema, r#"{"a":1,"b":2}"#, false);
    check(&schema, r#"{"a":1,"b":3}"#, true);
  }
}

#[test]
fn map_controls_match_complete_group_choices_on_both_sides() {
  let data = r#"{"a":1,"b":2}"#;
  for choices in [
    "{ a: int // a: int, b: int }",
    "{ (a: int // a: int, b: int) }",
    "{ g }",
  ] {
    let rules = "\ng = (a: int // a: int, b: int)";
    check(
      &format!("r = {choices} .eq {{ a: 1, b: 2 }}{rules}"),
      data,
      true,
    );
    check(
      &format!("r = {{ a: 1, b: 2 }} .eq {choices}{rules}"),
      data,
      true,
    );
    check(
      &format!("r = {choices} .ne {{ a: 0, b: 0 }}{rules}"),
      data,
      true,
    );
    check(
      &format!("r = {choices} .ne {{ a: 1, b: 2 }}{rules}"),
      data,
      false,
    );
  }
}

#[test]
fn repeating_single_member_named_groups_consider_every_pair() {
  for rules in ["g = (tstr => int)", "g<T> = (tstr => T)"] {
    let reference = if rules.starts_with("g<") {
      "g<int>"
    } else {
      "g"
    };
    let schema = format!("r = {{ * {reference}, * tstr => tstr }}\n{rules}");
    check(&schema, r#"{"a":"text","b":1,"c":2}"#, true);
    check(&schema, r#"{"a":1,"b":2,"c":"text"}"#, true);
    check(&schema, r#"{"a":"text","b":false}"#, false);
  }
}

#[test]
fn map_group_tries_unwrap_after_an_uncovered_non_unwrap_arm() {
  let schema = "r = { a: int // ~members }\nmembers = { a: int, b: bool }";
  check(schema, r#"{"a":1}"#, true);
  check(schema, r#"{"a":1,"b":true}"#, true);
  check(schema, r#"{"a":1,"b":"wrong"}"#, false);
}

#[test]
fn cbor_repeating_map_control_keys_honor_value_cuts() {
  use ciborium::value::Value;

  for control in [".eq { x: 1 }", ".ne { x: 0 }"] {
    for (arrow, valid) in [("=>", true), ("^ =>", false)] {
      let schema = format!("r = {{ + ({{ x: int }} {control}) {arrow} tstr, * any => any }}");
      let key = |n: i32| Value::Map(vec![(Value::Text("x".into()), Value::Integer(n.into()))]);
      let input = Value::Map(vec![
        (key(1), Value::Text("match".into())),
        (key(1), Value::Bool(false)),
      ]);
      let mut bytes = Vec::new();
      ciborium::into_writer(&input, &mut bytes).unwrap();
      let result = cddl::validate_cbor_from_slice(
        &schema,
        &bytes,
        #[cfg(feature = "additional-controls")]
        None,
      );
      assert_eq!(result.is_ok(), valid, "{schema}: {result:?}");
    }
  }
}

#[test]
fn cbor_map_inequality_matches_individual_keys_and_claims_their_values() {
  use ciborium::value::Value;

  let key = |n: i32| Value::Map(vec![(Value::Text("a".into()), Value::Integer(n.into()))]);
  let text = |s: &str| Value::Text(s.into());
  for (members, entries, valid) in [
    (
      "({ a: int } .ne { a: 1 }) => tstr",
      vec![(key(2), text("ok"))],
      true,
    ),
    (
      "any => tstr, ({ a: int } .ne { a: 1 }) => tstr",
      vec![(key(2), text("ok")), (Value::Bool(false), text("other"))],
      true,
    ),
    (
      "(any / int) => tstr, ({ a: int } .ne { a: 1 }) => tstr",
      vec![
        (key(2), text("ok")),
        (Value::Integer(0.into()), text("other")),
      ],
      true,
    ),
    (
      "({ a: 1 } .eq { a: int }) => tstr",
      vec![(key(2), text("wrong"))],
      false,
    ),
    (
      "({ a: 1 } .eq { a: int }) => tstr",
      vec![(key(1), text("ok"))],
      true,
    ),
    (
      "({ a: int } .ne { a: 1 }) => tstr",
      vec![(key(1), text("excluded"))],
      false,
    ),
    (
      "({ a: int } .ne { a: 1 }) => tstr",
      vec![(key(2), Value::Bool(false))],
      false,
    ),
    (
      "({ a: int } .ne { a: 1 }) => tstr, { a: 1 } => bool",
      vec![(key(1), Value::Bool(true)), (key(2), text("ok"))],
      true,
    ),
    (
      "({ a: int } .ne { a: 1 }) => tstr, * any => bool",
      vec![(key(2), Value::Bool(false)), (key(3), text("ok"))],
      true,
    ),
    (
      "? ({ a: int } .ne { a: 1 }) => tstr, * any => bool",
      vec![(key(2), Value::Bool(false))],
      true,
    ),
    (
      "({ a: int } .ne { a: 1 }) ^ => tstr, * any => bool",
      vec![(key(2), Value::Bool(false)), (key(3), text("ok"))],
      false,
    ),
    (
      "any => any, ({ a: int } .ne { a: 1 }) ^ => tstr",
      vec![(key(3), text("ok")), (key(2), Value::Bool(false))],
      false,
    ),
    (
      "+ ({ a: int } .ne { a: 1 }) => tstr",
      vec![(key(2), text("second")), (key(3), text("third"))],
      true,
    ),
  ] {
    let schema = format!("r = {{ {members} }}");
    let mut bytes = Vec::new();
    ciborium::into_writer(&Value::Map(entries), &mut bytes).unwrap();
    let result = cddl::validate_cbor_from_slice(
      &schema,
      &bytes,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert_eq!(result.is_ok(), valid, "{schema}: {result:?}");
  }
}

#[test]
fn cbor_map_control_keys_respect_inherited_repetition_bounds() {
  use ciborium::value::Value;

  let schema = "r = { 2*2 g }\ng = (({ x: int } .ne { x: 0 }) => tstr,)";
  for count in 1..=3 {
    let input = Value::Map(
      (1..=count)
        .map(|n| {
          (
            Value::Map(vec![(Value::Text("x".into()), Value::Integer(n.into()))]),
            Value::Text("value".into()),
          )
        })
        .collect(),
    );
    let mut bytes = Vec::new();
    ciborium::into_writer(&input, &mut bytes).unwrap();
    let result = cddl::validate_cbor_from_slice(
      schema,
      &bytes,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert_eq!(result.is_ok(), count == 2, "{count}: {result:?}");
  }
}

#[test]
fn optional_named_cbor_groups_require_all_members_when_present() {
  use ciborium::value::Value;

  let schema = "r = { ? g }\ng = (({ x: int } .eq { x: 1 }) ^ => tstr, flag: bool)";
  let flag = (Value::Text("flag".into()), Value::Bool(true));
  let record = (
    Value::Map(vec![(Value::Text("x".into()), Value::Integer(1.into()))]),
    Value::Text("value".into()),
  );
  for (pairs, expected) in [
    (vec![], true),
    (vec![flag.clone()], false),
    (vec![record.clone()], false),
    (vec![flag, record], true),
  ] {
    let mut bytes = Vec::new();
    ciborium::into_writer(&Value::Map(pairs), &mut bytes).unwrap();
    let result = cddl::validate_cbor_from_slice(
      schema,
      &bytes,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert_eq!(result.is_ok(), expected, "{result:?}");
  }
}

#[test]
fn map_inequality_cannot_invert_recursive_nonmembership() {
  for schema in ["root = a\na = {} .ne a", "root = a\na = {} .ne b\nb = a"] {
    check_limit(
      schema,
      "{}",
      "recursive constraint depends on its own negation",
    );
  }
}

#[test]
fn unresolved_controlled_map_unwrap_is_not_a_negative_match() {
  check_limit(
    "root = a\na = {} .ne { ~a }",
    "{}",
    "cannot unwrap an operand with an outer control operator",
  );
  let schema = "r = { ~m, b: int }\nm = ({ a: int } .eq { a: 1 }) / { c: int }";
  check(schema, r#"{"c":1,"b":2}"#, true);
  check_limit(
    schema,
    r#"{"a":1,"b":2}"#,
    "cannot unwrap an operand with an outer control operator",
  );
}

#[test]
fn within_preserves_incomplete_map_search_for_inequality() {
  let rules = "\nrow = {} .eq {}";
  for expr in ["{} .within { ~row }", "{} .ne ({} .within { ~row })"] {
    check_limit(
      &format!("root = {expr}{rules}"),
      "{}",
      "cannot unwrap an operand with an outer control operator",
    );
  }
  check("root = {} .ne ({} .within { x: bool })", "{}", true);
  check("root = {} .ne ({} .within {})", "{}", false);
}

#[test]
fn map_intersection_operands_have_independent_claims() {
  for control in [".within", ".and"] {
    let membership = format!("({{ a: int }} {control} {{ a: int }})");
    check(&format!("r = {membership}"), r#"{"a":1}"#, true);
    check(
      &format!("r = {{ a: int }} .ne {membership}"),
      r#"{"a":1}"#,
      false,
    );
    check(
      &format!("r = {{ a: int }} .ne ({{ a: int }} {control} {{ a: 2 }})"),
      r#"{"a":1}"#,
      true,
    );
  }
}

#[test]
fn controlled_container_unwraps_are_inconclusive_in_all_positions() {
  for (schema, data) in [
    (
      "r = { a: int } .ne box<m>\nbox<T> = ~T\nm = { a: int } .eq { a: 1 }",
      r#"{"a":1}"#,
    ),
    (
      "r = [* int] .ne box<m>\nbox<T> = [~T]\nm = [int] .eq [1]",
      "[1]",
    ),
    ("r = [~m]\nm = [int] .eq [1]", "[2]"),
    ("r = [~m // int]\nm = alias\nalias = [int] .eq [1]", "[2]"),
    ("r = { ~m }\nm = [a: int] .eq [a: 1]", r#"{"a":1}"#),
  ] {
    check_limit(
      schema,
      data,
      "cannot unwrap an operand with an outer control operator",
    );
  }
}

#[test]
fn map_inequality_requires_a_complete_controller_search() {
  let rules = "box<T> = [~T]\nm<T> = [T] / m<[T]>";
  let schema = format!("r = {{ items: any }} .ne {{ items: box<m<int>> }}\n{rules}");
  check(&schema, r#"{"items":[1]}"#, false);
  check_limit(&schema, r#"{"items":[true]}"#, "validation incomplete");
  let fallback =
    format!("r = ({{ items: any }} .ne {{ items: box<m<int>> }}) / {{ items: [bool] }}\n{rules}");
  check(&fallback, r#"{"items":[true]}"#, true);
}

#[test]
fn nested_unwraps_supply_map_alternatives() {
  for root in [
    "r = { ~m }\nm = { a: int } / ~n",
    "r = { ~m<n> }\nm<T> = { a: int } / ~T",
  ] {
    let schema = format!("{root}\nn = #6.100({{ c: int }})");
    check(&schema, r#"{"a":1}"#, true);
    check(&schema, r#"{"c":1}"#, true);
    check(&schema, r#"{"c":"not an integer"}"#, false);
  }
}

#[test]
fn unresolved_unwrap_only_rejects_its_own_alternative() {
  let rules = "outer<T> = { ~T }";
  check(
    &format!("root = outer<int> / {{ a: int }}\n{rules}"),
    r#"{"a":1}"#,
    true,
  );
  check(&format!("root = outer<int>\n{rules}"), r#"{"a":1}"#, false);
}

#[test]
fn open_and_alternative_unwrapped_maps_reuse_group_matching() {
  check(
    "r = { ~m }\nm = { a: tstr, * tstr => any }",
    r#"{"a":"x","extra":2}"#,
    true,
  );
  let schema = "r = { b: int, ~m }\nm = { a: tstr, (u: tstr // d: int) }";
  check(schema, r#"{"a":"x","b":1,"u":"s"}"#, true);
  check(schema, r#"{"a":"x","b":1,"d":2}"#, true);
  check(schema, r#"{"a":"x","b":1,"d":"s"}"#, false);
  check(
    "r = { b: int, ~m }\nm = { a: tstr, (u: tstr // d: int), * tstr => any }",
    r#"{"a":"x","b":1,"d":2,"extra":false}"#,
    true,
  );
}

#[test]
fn unwrap_occurrence_and_generic_bindings_are_local_to_the_group() {
  let optional = "r = { b: int, ? ~m }\nm = { a: tstr, c: bool }";
  check(optional, r#"{"b":1}"#, true);
  check(optional, r#"{"a":"x","b":1,"c":true}"#, true);
  check(optional, r#"{"a":"x","b":1}"#, false);

  let generic = "r = { ~m<tstr>, nested: { ~m<int> }, tail: bool }\nm<T> = { a: T }";
  check(generic, r#"{"a":"x","nested":{"a":1},"tail":true}"#, true);
  check(
    generic,
    r#"{"a":"x","nested":{"a":"x"},"tail":true}"#,
    false,
  );
}

#[test]
fn unwrap_counts_complete_group_repetitions() {
  for schema in [
    "r = { 2*2 ~m }\nm = { tstr => int }",
    "r = { 2*2 (~m,) }\nm = { tstr => int }",
    "r = { 2*2 g }\ng = (~m,)\nm = { tstr => int }",
    "r = { 2*2 g<int> }\ng<T> = (~m<T>,)\nm<T> = { tstr => T }",
  ] {
    check(schema, r#"{}"#, false);
    check(schema, r#"{"a":1}"#, false);
    check(schema, r#"{"a":1,"b":2}"#, true);
    check(schema, r#"{"a":1,"b":2,"c":3}"#, false);
  }
  let paired = "r = { 2*2 (~left, ~right) }
left = { (\"a\" / \"b\") => int }
right = { (\"c\" / \"d\") => bool }";
  check(paired, r#"{"a":1,"b":2,"c":true,"d":false}"#, true);
  check(paired, r#"{"a":1,"b":2,"c":true,"d":3}"#, false);
  check("r = { 2*2 ~m }\nm = {}", r#"{}"#, true);
}

#[test]
fn repeating_unwrapped_cbor_table_leaves_nonmatching_pairs_for_siblings() {
  let schema = "r = { 2*2 ~m, * tstr => tstr }\nm = { tstr => int }";
  for (pairs, valid) in [
    (r#"{"a":"label","b":1,"c":2,"d":"label"}"#, true),
    (r#"{"a":"label","b":1,"c":"label"}"#, false),
    (r#"{"a":"label","b":1,"c":2,"d":3}"#, false),
  ] {
    let [_, cbor] = results(schema, pairs);
    assert_eq!(cbor.is_ok(), valid, "{pairs}: {cbor:?}");
  }
}

#[test]
fn bounded_cbor_repetitions_can_reassign_pairs_to_required_siblings() {
  for (entry, rules) in [
    ("2*2 ~row", "\nrow = { tstr => int }"),
    ("*2 ~row", "\nrow = { tstr => int }"),
    ("*2 (tstr => int,)", ""),
    ("*2 row<int>", "\nrow<T> = (tstr => T,)"),
  ] {
    let schema = format!("r = {{ {entry}, a: int }}{rules}");
    for (pairs, valid) in [
      (r#"{"a":1,"b":2,"c":3}"#, true),
      (r#"{"a":1,"b":2,"c":3,"d":4}"#, false),
    ] {
      let [_, cbor] = results(&schema, pairs);
      assert_eq!(cbor.is_ok(), valid, "{schema} with {pairs}: {cbor:?}");
    }
  }
}

#[test]
fn repeating_unwrapped_cbor_rows_match_each_composite_key_value_pair() {
  use ciborium::value::Value;

  let key_map = |n: i32| Value::Map(vec![(Value::Text("x".into()), Value::Integer(n.into()))]);
  let key_array = |n: i32| Value::Array(vec![Value::Integer(n.into())]);
  for (key_type, key) in [
    ("{ x: uint }", key_map as fn(i32) -> Value),
    ("[uint]", key_array),
  ] {
    for (body, first_value, valid) in [
      ("* ~row", Value::Text("red".into()), true),
      ("* ~row", Value::Bool(true), false),
      ("* ~row, * any => bool", Value::Bool(true), true),
    ] {
      let schema = format!("r = {{ {body} }}\nrow = {{ {key_type} => tstr }}");
      let input = Value::Map(vec![
        (key(1), first_value),
        (key(2), Value::Text("green".into())),
        (key(3), Value::Text("blue".into())),
      ]);
      let mut bytes = Vec::new();
      ciborium::into_writer(&input, &mut bytes).unwrap();
      let result = cddl::validate_cbor_from_slice(
        &schema,
        &bytes,
        #[cfg(feature = "additional-controls")]
        None,
      );
      assert_eq!(result.is_ok(), valid, "{schema}: {result:?}");
    }
  }
}

#[test]
fn repeating_unwrapped_cbor_rows_match_array_keys_with_sequence_unwraps() {
  use ciborium::value::Value;

  let schema = "r = { + ~row }\nrow = { [~pair, bool] => tstr }\npair = [uint, uint]";
  for (items, valid) in [
    (
      vec![
        Value::Integer(1.into()),
        Value::Integer(2.into()),
        Value::Bool(true),
      ],
      true,
    ),
    (vec![Value::Integer(1.into()), Value::Bool(true)], false),
    (
      vec![
        Value::Integer(1.into()),
        Value::Bool(true),
        Value::Integer(2.into()),
      ],
      false,
    ),
  ] {
    let mut bytes = Vec::new();
    ciborium::into_writer(
      &Value::Map(vec![(Value::Array(items), Value::Text("v".into()))]),
      &mut bytes,
    )
    .unwrap();
    let result = cddl::validate_cbor_from_slice(
      schema,
      &bytes,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert_eq!(result.is_ok(), valid, "{result:?}");
  }
}

#[test]
fn repeating_cbor_rows_batch_named_choice_keys() {
  use ciborium::value::Value;

  let mut pairs = (0..200)
    .map(|index| {
      let key = if index % 2 == 0 {
        Value::Integer(index.into())
      } else {
        Value::Text(index.to_string())
      };
      (key, Value::Integer(index.into()))
    })
    .collect::<Vec<_>>();
  for (body, extra) in [
    ("* (label => uint)", ""),
    ("* row<uint>, ? bool => tstr", "\nrow<T> = (label => T,)"),
    ("+ ~row, ? bool => tstr", "\nrow = { label => uint }"),
  ] {
    let schema = format!("r = {{ {body} }}\nlabel = key\nkey = int / tstr{extra}");
    let validate = |pairs: &[(Value, Value)]| {
      let mut bytes = Vec::new();
      ciborium::into_writer(&Value::Map(pairs.to_vec()), &mut bytes).unwrap();
      cddl::validate_cbor_from_slice(
        &schema,
        &bytes,
        #[cfg(feature = "additional-controls")]
        None,
      )
    };
    let result = validate(&pairs);
    assert!(result.is_ok(), "{}: {:?}", schema, result);
    let original = std::mem::replace(&mut pairs[0].1, Value::Bool(true));
    let result = validate(&pairs);
    assert!(result.is_err(), "{}: {:?}", schema, result);
    pairs[0].1 = original;
  }
}

#[test]
fn repeating_disjoint_cbor_rows_validate_large_maps() {
  use ciborium::value::Value;

  let mut pairs = Vec::new();
  for index in 0..350 {
    pairs.push((Value::Text(index.to_string()), Value::Integer(index.into())));
    pairs.push((Value::Integer(index.into()), Value::Text(index.to_string())));
  }
  let validate = |schema: &str, pairs: &[(Value, Value)]| {
    let mut bytes = Vec::new();
    ciborium::into_writer(&Value::Map(pairs.to_vec()), &mut bytes).unwrap();
    cddl::validate_cbor_from_slice(
      schema,
      &bytes,
      #[cfg(feature = "additional-controls")]
      None,
    )
  };
  for schema in [
    "r = { * (tstr => uint, uint => tstr) }",
    "r = { + ~row }\nrow = { tstr => uint, uint => tstr }",
  ] {
    let result = validate(schema, &pairs);
    assert!(result.is_ok(), "{}: {:?}", schema, result);
  }
  let schema = "r = { + ~row }\nrow = { tstr => uint, uint => tstr }";
  assert!(validate(schema, &pairs[..pairs.len() - 1]).is_err());
  pairs[0].1 = Value::Bool(true);
  assert!(validate(schema, &pairs).is_err());
}

#[test]
fn repeating_unwrapped_cbor_groups_reassign_non_cut_pairs_independent_of_order() {
  use ciborium::value::Value;

  for occurrence in ["+", "1*2"] {
    let schema = format!("r = {{ {occurrence} ~row }}\nrow = {{ any => int, tstr => int }}");
    let mut pairs = vec![
      (Value::Text("a".into()), Value::Integer(1.into())),
      (Value::Integer(0.into()), Value::Integer(2.into())),
    ];
    for _ in 0..2 {
      let mut bytes = Vec::new();
      ciborium::into_writer(&Value::Map(pairs.clone()), &mut bytes).unwrap();
      let result = cddl::validate_cbor_from_slice(
        &schema,
        &bytes,
        #[cfg(feature = "additional-controls")]
        None,
      );
      assert!(result.is_ok(), "{}: {:?}", schema, result);
      pairs.reverse();
    }
  }
}

#[test]
fn repeating_unwrapped_cbor_groups_can_move_structural_keys() {
  use ciborium::value::Value;

  let schema = "r = { + ~row }\nrow = { [uint] => int, [0] => int }";
  let pair = |n: i32| {
    (
      Value::Array(vec![Value::Integer(n.into())]),
      Value::Integer((n + 10).into()),
    )
  };
  for entries in [vec![pair(0), pair(1)], vec![pair(1), pair(0)]] {
    let mut bytes = Vec::new();
    ciborium::into_writer(&Value::Map(entries), &mut bytes).unwrap();
    let result = cddl::validate_cbor_from_slice(
      schema,
      &bytes,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(result.is_ok(), "{:?}", result);
  }
}

#[test]
fn cbor_map_control_cut_can_take_a_movable_claim_before_committing() {
  use ciborium::value::Value;

  let key = |n: i32| Value::Map(vec![(Value::Text("a".into()), Value::Integer(n.into()))]);
  for (op, field, valid) in [
    (".ne", Value::Text("ok".into()), true),
    (".eq", Value::Text("ok".into()), true),
    (".ne", Value::Bool(true), false),
  ] {
    let n = if op == ".eq" { 1 } else { 2 };
    let schema = format!("r = {{ any => any, ({{ a: int }} {op} {{ a: 1 }}) ^ => tstr }}");
    let mut bytes = Vec::new();
    ciborium::into_writer(
      &Value::Map(vec![
        (key(n), field),
        (Value::Bool(false), Value::Bool(true)),
      ]),
      &mut bytes,
    )
    .unwrap();
    let result = cddl::validate_cbor_from_slice(
      &schema,
      &bytes,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert_eq!(result.is_ok(), valid, "{schema}: {result:?}");
  }
}

#[test]
fn unwrapped_map_cut_is_local_to_its_group_alternative() {
  let rules = "r = { ~row }\nrow = ";
  for (body, valid) in [
    (r#"{ ? ("a" / "b") ^ => uint, * tstr => tstr }"#, false),
    (r#"{ * tstr ^ => uint, * tstr => tstr }"#, false),
    (r#"{ * tstr ^ => uint // * tstr => tstr }"#, true),
    (r#"{ ? ("a" / "b") => uint, * tstr => tstr }"#, true),
    (r#"{ ("a" / "b") ^ => uint // * tstr => tstr }"#, true),
  ] {
    check(&format!("{rules}{body}"), r#"{"a":"text"}"#, valid);
  }
}

#[test]
fn unwrap_resolves_named_type_extensions() {
  for schema in [
    "r = { ~m }\nm = { a: tstr }\nm /= {}",
    "r = { ~m }\nm = {}\nm /= { a: tstr }",
    "r = { ~m }\nm = another\nm /= {}\nanother = { a: tstr }",
  ] {
    check(schema, r#"{}"#, true);
    check(schema, r#"{"a":"x"}"#, true);
    check(schema, r#"{"a":1}"#, false);
  }

  let schema = "r = { ~m, b: tstr }\nm = { b: tstr }\nm /= { a: tstr }";
  check(schema, r#"{"a":"x","b":"y"}"#, true);
  let schema = "r = { ~m, b: tstr }\nm = { b: tstr }\nm /= {}";
  check(schema, r#"{"b":"y"}"#, true);
}

#[test]
fn unwrap_resolves_generic_aliases_in_their_defining_scope() {
  for schema in [
    "r = { ~m }\nm = { a: tstr } / n<int>\nn<T> = { b: T }",
    "r = { ~m<int> }\nm<T> = n<T>\nn<U> = { b: U }",
    "r = { ~outer<inner> }\nouter<T> = { ~T }\ninner = { b: int }",
    "r = { ~m<tstr> }\nm<T> = n\nn = { b: T }\nT = int",
    "r = { ~m }\nm /= { b: int }",
    "r = { ~m<bool> }\nm<T> = { ~m<int> } / { b: T }",
  ] {
    check(schema, r#"{"b":1}"#, true);
    check(schema, r#"{"b":"x"}"#, false);
  }
}

#[test]
fn generic_map_unwrap_extensions_inherit_base_parameters() {
  let schema = "r = { ~m<int> }\nm<T> = { a: T }\nm /= { b: T }";
  check(schema, r#"{"a":1}"#, true);
  check(schema, r#"{"b":2}"#, true);
  check(schema, r#"{"b":"text"}"#, false);
}

#[test]
fn unwrap_from_a_generic_group_argument_can_retry_its_alternatives() {
  let schema = "r = { wrapper<~inner>, tail: tstr }
wrapper<T> = (outer<T>,)
outer<T> = (T, count: int)
inner = { tail: tstr // value: tstr }";
  check(schema, r#"{"count":1,"tail":"t","value":"v"}"#, true);
  check(schema, r#"{"count":1,"tail":"t"}"#, false);
}

#[test]
fn unwrap_keeps_a_finite_arm_after_a_bounded_recursive_group_arm() {
  let schema = "r = { ~m<int> }\nm<T> = { ~m<[T]> } / { a: T }";
  check(schema, r#"{"a":1}"#, true);
  check(schema, r#"{"a":[1]}"#, true);
}

#[test]
fn unwrap_uses_bound_inline_map_members_and_occurrence() {
  let schema = "r = { tail: bool, ~outer<{ b: int }> }\nouter<T> = { ? ~T }\nT = { a: tstr }";
  check(schema, r#"{"tail":true,"b":1}"#, true);
  check(schema, r#"{"tail":true}"#, true);
  let repeated = "r = { ~outer<{ tstr => int }> }\nouter<T> = { 2*2 ~T }";
  check(repeated, r#"{"a":1,"b":2}"#, true);
  check(repeated, r#"{"a":1}"#, false);
}

#[test]
fn unwrap_keeps_finite_arms_of_recursive_generic_aliases() {
  for alternatives in ["{ a: T } / m<[T]>", "m<[T]> / { a: T }"] {
    let schema = format!("r = {{ ~m<int> }}\nm<T> = {alternatives}");
    check(&schema, r#"{"a":1}"#, true);
    check(&schema, r#"{"a":[1]}"#, true);
  }
}

#[test]
fn partially_expanded_optional_unwrap_can_be_omitted() {
  let schema = "r = { ? ~m<int>, b: bool }\nm<T> = m<[T]> / { a: T }";
  check(schema, r#"{"b":true}"#, true);
  check(schema, r#"{"a":[1],"b":true}"#, true);
  check_limit(
    schema,
    r#"{"a":"wrong","b":true}"#,
    "map unwrap generic alias depth limit exceeded",
  );
}

#[test]
fn optional_group_can_omit_an_incomplete_unwrap() {
  let rules = "m<T> = { ~m<[T]> }";
  for root in [
    "r = { ? ~m<int>, b: bool }",
    "r = { ? (~m<int>, a: int), b: bool }",
  ] {
    let schema = format!("{root}\n{rules}");
    check(&schema, r#"{"b":true}"#, true);
    check_limit(&schema, r#"{"b":true,"a":1}"#, "map unwrap");
  }
}

#[test]
fn nested_maps_have_independent_unwrap_depth() {
  std::thread::Builder::new()
    .stack_size(8 * 1024 * 1024)
    .spawn(|| {
      let schema = "node = { ~payload }\npayload = { id: int, ? child: node }";
      let mut node = serde_json::json!({"id": 0});
      for i in 1..34 {
        node = serde_json::json!({"id": i, "child": node});
      }
      check(schema, &node.to_string(), true);
    })
    .unwrap()
    .join()
    .unwrap();
}

#[test]
fn unwrap_retries_choices_with_required_siblings() {
  check(
    "r = { ~m, b: tstr }\nm = { (b: tstr // a: tstr) }",
    r#"{"a":"x","b":"y"}"#,
    true,
  );
  check(
    "r = { ~m, b: tstr }\nm = { g<tstr> }\ng<T> = (b: T // a: T)",
    r#"{"a":"x","b":"y"}"#,
    true,
  );
  check(
    "r = { ~m, b: tstr }\nm = { g }\ng = (a: tstr)\ng //= (b: tstr)",
    r#"{"a":"x","b":"y"}"#,
    true,
  );
  check("r = { ~m // a: int }\nm = {}", r#"{"a":1}"#, true);
}

#[test]
fn unwrap_repetition_keeps_claimed_entries() {
  for occurrence in ["?", "*", "+", "1*2"] {
    for operand in ["~m", "(~m,)"] {
      let conflicting = format!("r = {{ {occurrence} {operand}, a: int }}\nm = {{ tstr => int }}");
      check(&conflicting, r#"{"a":1}"#, false);
    }
    check(
      &format!("r = {{ {occurrence} ~m, a: int }}\nm = {{ b: int }}"),
      r#"{"b":2,"a":1}"#,
      true,
    );
  }
}

#[test]
fn unwrap_matches_bound_inline_arrays() {
  let items = "r = box<[int, tstr]>\nbox<T> = [~T, bool]\nT = [bool]";
  check(items, r#"[1,"a",true]"#, true);
  check(items, r#"[[1,"a"],true]"#, false);
  check(items, r#"[true,true]"#, false);

  let choices = "r = box<([int] / [tstr])>\nbox<T> = [~T, bool]";
  check(choices, r#"[1,true]"#, true);
  check(choices, r#"["a",true]"#, true);
  check(choices, r#"[false,true]"#, false);

  let value = "r = box<[int]>\nbox<T> = ~T";
  check(value, "[1]", true);
  check(value, "[true]", false);
}

#[test]
fn bound_array_unwrap_resolves_named_generic_alternatives() {
  for other in ["other = [tstr]", "other = pair<tstr>\npair<T> = [T]"] {
    let schema = format!("r = box<([int] / other)>\nbox<T> = [~T, bool]\n{other}");
    check(&schema, "[1,true]", true);
    check(&schema, r#"["a",true]"#, true);
    check(&schema, "[false,true]", false);
  }
}

#[test]
fn partial_inline_unwrap_requires_complete_array_coverage() {
  let rules = "r = box<([uint] / recursive<uint>)>\nrecursive<T> = recursive<[T]>";
  let schema = format!("{rules}\nbox<T> = [~T, bool]");
  check(&schema, "[1,true]", true);
  for input in ["[1,2]", "[1,true,false]"] {
    check_limit(
      &schema,
      input,
      "map unwrap generic alias depth limit exceeded",
    );
  }
  check(
    &format!("{rules}\nbox<T> = [~T, true // uint, bool]"),
    "[1,false]",
    true,
  );
  let earlier_unknown = "r = box<(recursive<uint> / [uint])>
recursive<T> = recursive<[T]>
box<T> = [~T, bool]";
  check_limit(
    earlier_unknown,
    "[1,true]",
    "map unwrap generic alias depth limit exceeded",
  );
}

#[test]
fn bound_unwrap_keeps_named_and_tagged_arms_in_value_and_sequence_positions() {
  let schema =
    "r = box<([int] / text / tagged<tstr>)>\nbox<T> = ~T\ntext = [tstr]\ntagged<T> = #6.100(T)";
  check(schema, "[1]", true);
  check(schema, r#"["s"]"#, true);
  check(schema, r#""tagged payload""#, true);
  check(schema, "true", false);

  let sequence = schema.replace("box<T> = ~T", "box<T> = [~T, bool]");
  for valid in ["[1,true]", r#"["s",true]"#] {
    check(&sequence, valid, true);
  }
  check(&sequence, "[false,true]", false);

  let tagged = "r = box<([int] / tagged<tstr>)>\nbox<T> = [~T, bool]\ntagged<T> = #6.100(T)";
  check(tagged, r#"["tagged payload",true]"#, true);
}

#[test]
fn generic_unwrap_keeps_prelude_tag_payloads() {
  for operand in ["tdate", "date-tag", "explicit-date-tag"] {
    let rules = "date-tag = tdate\nexplicit-date-tag = #6.0(tstr)";
    let schema = format!("r = box<([int] / {operand})>\nbox<T> = ~T\n{rules}");
    check(&schema, r#""plain payload""#, true);
    check(&schema, "[1]", true);
    check(&schema, "false", false);

    let sequence = schema.replace("box<T> = ~T", "box<T> = [~T, bool]");
    check(&sequence, r#"["plain payload",true]"#, true);
    check(&sequence, "[1,true]", true);
    check(&sequence, "[false,true]", false);
  }

  let schema = "r = box<tdate>\nbox<T> = [~T, bool]\ntdate /= [int]";
  check(schema, "[1,true]", true);
  check(schema, r#"["plain payload",true]"#, true);
}

#[test]
fn sequence_unwrap_distinguishes_generic_arguments_and_prelude_priority() {
  let schema = "r = box<m<int>>\nbox<T> = [~T]\nm<T> = [T] / [~m<[T]>]";
  for data in ["[1]", "[[1]]", "[[[1]]]"] {
    check(schema, data, true);
  }
  let schema = "r = box<tdate>\nbox<T> = [~T, bool]\ntdate /= [tstr, tstr]";
  check(schema, r#"["a",true]"#, true);
  check(schema, r#"["a","b",true]"#, false);
}

#[test]
fn bound_tag_unwrap_validates_the_payload() {
  for (operand, bare, tagged) in [
    ("#6.100(int)", &[1][..], &[0xd8, 100, 1][..]),
    ("tagged<int>", &[1][..], &[0xd8, 100, 1][..]),
    (
      "(#6.100(int) / #6.101(tstr))",
      &[0x61, b'a'][..],
      &[0xd8, 101, 0x61, b'a'][..],
    ),
  ] {
    let schema = format!("r = box<{operand}>\nbox<T> = ~T\ntagged<T> = #6.100(T)");
    if operand == "tagged<int>" {
      check(&schema, "1", true);
      check(
        &schema.replace("box<T> = ~T", "box<T> = [~T, bool]"),
        "[1,true]",
        true,
      );
    }
    for (wire, expected) in [(bare, true), (tagged, false)] {
      let actual = cddl::validate_cbor_from_slice(
        &schema,
        wire,
        #[cfg(feature = "additional-controls")]
        None,
      );
      assert_eq!(actual.is_ok(), expected, "{operand}: {actual:?}");
    }
  }
}

#[test]
fn inherited_group_guards_allow_recursion_after_consuming_map_members() {
  for schema in [
    "r = { g<int> }\ng<T> = (tstr => T, ? h)\nh = (g<int>,)",
    "r = { g<int> }\ng<T> = (tstr => T, ? g<T>)",
  ] {
    check(schema, r#"{"a":1,"b":2,"c":3}"#, true);
    check(schema, r#"{"a":1,"b":2,"c":false}"#, false);
  }
}

#[test]
fn unwrap_recursion_can_continue_after_consuming_map_members() {
  let schema = "r = { ~m }\nm = { tstr => uint, ? ~m }";
  check(schema, r#"{"a":1,"b":2}"#, true);
  check(schema, r#"{"a":1,"b":"x"}"#, false);
  check("r = { ? ~m }\nm = { ~m }", r#"{}"#, true);
  check("r = { ~m }\nm = { ~m }", r#"{}"#, false);

  let entries: serde_json::Map<String, serde_json::Value> = (0..32)
    .map(|index| (format!("key{index}"), index.into()))
    .collect();
  check(
    schema,
    &serde_json::Value::Object(entries).to_string(),
    true,
  );
}

#[test]
fn unwrap_reports_limited_search_only_when_no_alternative_matches() {
  let entries: serde_json::Map<String, serde_json::Value> = (0..33)
    .map(|index| (format!("key{index}"), index.into()))
    .collect();
  let data = serde_json::Value::Object(entries).to_string();
  let limited = "r = { ~m }\nm = { tstr => uint, ? ~m }";
  check_limit(limited, &data, "map unwrap recursion limit exceeded");
  let mut cbor = Vec::new();
  ciborium::into_writer(
    &serde_json::from_str::<serde_json::Value>(&data).unwrap(),
    &mut cbor,
  )
  .unwrap();
  assert!(matches!(
    cddl::validate_json_from_str(
      limited,
      &data,
      #[cfg(feature = "additional-controls")]
      None
    ),
    Err(cddl::validator::json::Error::MapUnwrapLimit { .. })
  ));
  assert!(matches!(
    cddl::validate_cbor_from_slice(
      limited,
      &cbor,
      #[cfg(feature = "additional-controls")]
      None
    ),
    Err(cddl::validator::cbor::Error::MapUnwrapLimit { .. })
  ));
  let fallback = "r = { ~m // + tstr => uint }\nm = { tstr => uint, ? ~m }";
  check(fallback, &data, true);

  let aliases = "r = { ~m<int> }\nm<T> = m<[T]> / { a: T }";
  check(aliases, r#"{"a":[1]}"#, true);
  check_limit(
    aliases,
    r#"{"a":"x"}"#,
    "map unwrap generic alias depth limit exceeded",
  );

  let aliases = "r = { ~m<int>, b: int }\nm<T> = m<[T]> / { a: T }";
  for result in results(aliases, r#"{"a":1,"b":"wrong"}"#) {
    let error = result.unwrap_err();
    assert!(
      error.contains("/b") || error.contains("/\"b\""),
      "{}",
      error
    );
    assert!(error.contains("alias depth limit"), "{}", error);
  }
}

#[test]
fn optional_cbor_map_group_tries_each_integer_key_alternative() {
  use ciborium::value::Value;

  let schema = "h = { ? 1 => int, ? (5 => bstr // 6 => bstr) }";
  for key in [5, 6, 7] {
    let value = Value::Map(vec![(Value::Integer(key.into()), Value::Bytes(vec![42]))]);
    let mut cbor = Vec::new();
    ciborium::into_writer(&value, &mut cbor).unwrap();
    let result = cddl::validate_cbor_from_slice(
      schema,
      &cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert_eq!(result.is_ok(), key != 7, "{key}: {result:?}");
  }
}
