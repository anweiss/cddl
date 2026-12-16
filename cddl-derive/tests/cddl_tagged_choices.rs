use cddl_derive::{cddl, cddl_typegen};
use ciborium::Value;

cddl_typegen!("tests/fixtures/tagged_choices.cddl");

#[cddl(path = "tests/fixtures/tagged_choices.cddl", rule = "item")]
struct ScopedItem;

#[cddl(path = "tests/fixtures/tagged_choices.cddl", rule = "t")]
struct ScopedT;

#[cddl(
  path = "tests/fixtures/tagged_choices.cddl",
  rule = "parenthesized-map"
)]
struct ScopedParenthesizedMap;

#[cddl(path = "tests/fixtures/tagged_choices.cddl", rule = "nested")]
struct ScopedNested;

#[cddl(path = "tests/fixtures/tagged_choices.cddl", rule = "named-key")]
struct ScopedKey;

#[cddl(path = "tests/fixtures/tagged_choices.cddl", rule = "tagged-record")]
struct CasePair;

#[allow(non_camel_case_types)]
#[cddl(path = "tests/fixtures/tagged_choices.cddl", rule = "tagged-record")]
struct case_pair;

const DATE: &str = "2020-02-11T09:30:00Z";

fn date() -> Value {
  Value::Tag(0, Box::new(Value::Text(DATE.into())))
}

fn to_cbor<T: serde::Serialize>(value: &T) -> Vec<u8> {
  let mut bytes = Vec::new();
  ciborium::into_writer(value, &mut bytes).unwrap();
  bytes
}

fn round_trip<T: serde::de::DeserializeOwned + serde::Serialize>(wire: &Value) -> T {
  let value: T = ciborium::from_reader(to_cbor(wire).as_slice()).unwrap();
  let result: Value = ciborium::from_reader(to_cbor(&value).as_slice()).unwrap();
  assert_eq!(&result, wire);
  value
}

#[test]
fn type_choices_keep_top_level_and_nested_tags() {
  use cddl_codegen_rust::cddl::validator::validate_cbor_from_slice;

  let schema = r#"t = tdate / { "value": tdate }"#;
  assert!(matches!(round_trip::<T>(&date()), T::Tdate(s) if s == DATE));
  let nested = Value::Map(vec![(Value::Text("value".into()), date())]);
  assert!(matches!(round_trip::<T>(&nested), T::Value(record) if record.value == DATE));
  assert!(matches!(round_trip::<ScopedT>(&nested), ScopedT::Value(record) if record.value == DATE));
  round_trip::<ParenthesizedMap>(&nested);
  round_trip::<ScopedParenthesizedMap>(&nested);
  for wire in [date(), nested] {
    validate_cbor_from_slice(schema, &to_cbor(&wire), None).unwrap();
  }
  assert!(ciborium::from_reader::<T, _>(&[0xc1, 0x61, b'x'][..]).is_err());
  let json = serde_json::json!({"value": DATE});
  let value: T = serde_json::from_value(json.clone()).unwrap();
  assert_eq!(serde_json::to_value(value).unwrap(), json);
}

#[test]
fn nested_byte_choices_preserve_bytes_with_fundamental_aliases() {
  mod aliased {
    cddl_derive::cddl_typegen!(
      "tests/fixtures/tagged_choices.cddl",
      fundamental_aliases = true
    );
  }
  round_trip::<aliased::NestedBytesOrText>(&Value::Bytes(vec![0, 255]));
  round_trip::<aliased::NestedByteAliasOrText>(&Value::Bytes(vec![0, 255]));
  round_trip::<aliased::NestedByteAliasOrText>(&Value::Text("bytes".into()));
  round_trip::<aliased::DateOrOptionalInt>(&Value::Null);
  round_trip::<aliased::DateOrOptionalInt>(&Value::Integer(3.into()));
}

#[test]
fn non_map_parentheses_retain_their_payload_lowering() {
  round_trip::<ParenthesizedArray>(&Value::Array(vec![
    Value::Integer(2.into()),
    Value::Text("two".into()),
  ]));
  round_trip::<ParenthesizedNumber>(&Value::Integer(42.into()));
  round_trip::<OptionalInt>(&Value::Null);
}

#[test]
fn tagged_anonymous_maps_keep_nested_tags_in_whole_and_scoped_output() {
  let wire = Value::Tag(
    100,
    Box::new(Value::Map(vec![(Value::Text("value".into()), date())])),
  );
  assert!(matches!(round_trip::<TaggedRecord>(&wire), TaggedRecord::Tag100(v) if v.value == DATE));
  assert!(matches!(round_trip::<CasePair>(&wire), CasePair::Tag100(v) if v.value == DATE));
  assert!(matches!(round_trip::<case_pair>(&wire), case_pair::Tag100(v) if v.value == DATE));
}

#[test]
fn native_container_choices_preserve_numeric_kinds_regardless_of_key_order() {
  for integer in [1, 9_007_199_254_740_993u64] {
    let array = Value::Array(vec![Value::Integer(integer.into()), date()]);
    assert!(
      matches!(round_trip::<NumericPair>(&array), NumericPair::UintPair(v) if v.0 == integer)
    );
    let wire = Value::Map(vec![
      (Value::Text("key".into()), Value::Text("sample".into())),
      (Value::Text("v".into()), Value::Integer(integer.into())),
    ]);
    let decoded: NumericRecord = ciborium::from_reader(to_cbor(&wire).as_slice()).unwrap();
    assert!(matches!(decoded, NumericRecord::VKey2(ref v) if v.v == integer));
    let reencoded: Value = ciborium::from_reader(to_cbor(&decoded).as_slice()).unwrap();
    assert_eq!(
      reencoded
        .as_map()
        .unwrap()
        .iter()
        .find(|(k, _)| k.as_text() == Some("v"))
        .unwrap()
        .1,
      Value::Integer(integer.into())
    );
  }
}

#[test]
fn routed_groups_keep_tags_and_branch_selection() {
  for key in ["when", "start"] {
    let wire = Value::Map(vec![
      (Value::Text("a".into()), Value::Text("x".into())),
      (Value::Text(key.into()), date()),
    ]);
    let item: Item = round_trip(&wire);
    round_trip::<ScopedItem>(&wire);
    let is_exact = matches!(item.item_group1, ItemGroup1::ExactGroup(_));
    assert_eq!(is_exact, key == "when");
    let json = serde_json::json!({"a": "x", key: DATE});
    let value: Item = serde_json::from_value(json.clone()).unwrap();
    assert_eq!(serde_json::to_value(value).unwrap(), json);
  }
  let combined = Value::Map(vec![
    (Value::Text("a".into()), Value::Text("x".into())),
    (Value::Text("when".into()), date()),
    (Value::Text("start".into()), date()),
  ]);
  assert!(ciborium::from_reader::<Item, _>(to_cbor(&combined).as_slice()).is_err());
}

#[test]
fn literal_and_tagged_alternatives_do_not_steal_each_others_wire_values() {
  let uri = Value::Tag(32, Box::new(Value::Text("never".into())));
  assert!(matches!(round_trip::<Mixed>(&uri), Mixed::Uri(v) if v == "never"));
  assert!(matches!(
    round_trip::<Mixed>(&Value::Text("never".into())),
    Mixed::Never
  ));
  let explicit = Value::Tag(37, Box::new(Value::Bytes(vec![1, 2])));
  assert!(matches!(
    round_trip::<ExplicitChoice>(&explicit),
    ExplicitChoice::Tag37(v) if v == [1, 2]
  ));
  assert!(matches!(
    round_trip::<TextOrTagged>(&Value::Text(DATE.into())),
    TextOrTagged::Tstr(v) if v == DATE
  ));
  assert!(matches!(round_trip::<TextOrTagged>(&date()), TextOrTagged::Tdate(v) if v == DATE));
}

#[test]
fn nested_choices_receive_their_own_tags_through_aliases() {
  for wire in [
    date(),
    Value::Tag(32, Box::new(Value::Text("https://example.com".into()))),
  ] {
    assert!(matches!(round_trip::<Nested>(&wire), Nested::InnerAlias(_)));
    assert!(matches!(
      round_trip::<ScopedNested>(&wire),
      ScopedNested::InnerAlias(_)
    ));
  }
  let epoch = Value::Tag(1, Box::new(Value::Float(1.25)));
  assert!(matches!(round_trip::<Nested>(&epoch), Nested::Time(_)));
  let unrelated = Value::Tag(42, Box::new(Value::Text("plain".into())));
  assert!(ciborium::from_reader::<Nested, _>(to_cbor(&unrelated).as_slice()).is_err());
  let bare = Value::Text(DATE.into());
  assert!(matches!(round_trip::<Nested>(&bare), Nested::Tstr(v) if v == DATE));
  assert!(matches!(
    round_trip::<ScopedNested>(&bare),
    ScopedNested::Tstr(v) if v == DATE
  ));
}

#[test]
fn nullable_alternative_retains_the_outer_tag() {
  round_trip::<Nullable>(&date());
  round_trip::<Nullable>(&Value::Null);
  round_trip::<Nullable>(&Value::Integer(3u8.into()));
}

#[test]
fn configured_any_preserves_unmatched_tags_without_stealing_known_tags() {
  #[cddl(
    path = "tests/fixtures/tagged_choices.cddl",
    rule = "tag-or-any",
    any_type = "ciborium::Value",
    fundamental_aliases = true
  )]
  struct WithAny;

  assert!(matches!(round_trip::<WithAny>(&date()), WithAny::Tdate(v) if v == DATE));
  let unknown = Value::Tag(42, Box::new(Value::Bool(true)));
  round_trip::<WithAny>(&unknown);
  round_trip::<WithAny>(&Value::Text(DATE.into()));
}

#[test]
fn named_choice_and_tuple_keys_keep_their_tags() {
  let epoch = Value::Tag(1, Box::new(Value::Integer(27u8.into())));
  let named = Value::Map(vec![(epoch.clone(), Value::Text("time".into()))]);
  let map: ChoiceMap = round_trip(&named);
  assert_eq!(
    map.entries.get(&NamedKey::Instant(27_i64.into())).unwrap(),
    "time"
  );
  assert_eq!(
    std::collections::HashSet::from([round_trip::<ScopedKey>(&epoch)]).len(),
    1
  );
  let integer = Value::Map(vec![(
    Value::Integer(3u8.into()),
    Value::Text("int".into()),
  )]);
  round_trip::<ChoiceMap>(&integer);
  assert!(matches!(
    round_trip::<NamedD>(&Value::Integer(3u8.into())),
    NamedD::D(3)
  ));
  let tuple_key = Value::Array(vec![date(), Value::Integer(2u8.into())]);
  let tuple = Value::Map(vec![(tuple_key, Value::Text("tuple".into()))]);
  round_trip::<TupleMap>(&tuple);
}

#[test]
fn recursive_tuples_are_boxed_but_recursive_vectors_are_not() {
  let leaf = TupleNode {
    next: Box::new(None),
  };
  let parent = TupleNode {
    next: Box::new(Some((leaf, "edge".into()))),
  };
  let wire: Value = ciborium::from_reader(to_cbor(&parent).as_slice()).unwrap();
  round_trip::<TupleNode>(&wire);
  let list = ListNode {
    next: vec![ListNode { next: Vec::new() }],
  };
  let wire: Value = ciborium::from_reader(to_cbor(&list).as_slice()).unwrap();
  round_trip::<ListNode>(&wire);
}

#[test]
fn recursive_map_choice_round_trips() {
  for leaf in [Value::Null, Value::Integer(3u8.into())] {
    let wire = Value::Map(vec![(
      Value::Text("next".into()),
      Value::Map(vec![(Value::Text("next".into()), leaf)]),
    )]);
    assert!(matches!(
      round_trip::<RecursiveChoice>(&wire),
      RecursiveChoice::Next(_)
    ));
  }
}

#[test]
fn linear_recursive_choice_round_trips_beyond_the_shallow_case() {
  let wire = (0..28).fold(Value::Null, |child, _| {
    Value::Map(vec![(Value::Text("next".into()), child)])
  });
  round_trip::<RecursiveChoice>(&wire);
}

#[test]
fn wide_choice_can_reach_its_last_map_alternative() {
  #[cddl(path = "tests/fixtures/wide_choice.cddl", rule = "wide")]
  struct Wide;

  let wire = Value::Map(vec![(Value::Text("f65".into()), Value::Integer(1.into()))]);
  assert!(matches!(round_trip::<Wide>(&wire), Wide::F65(_)));
}

#[test]
fn typed_time_keys_keep_numeric_kinds_and_tags() {
  let mut wire = vec![
    (Value::Text("version".into()), Value::Integer(1u8.into())),
    (
      Value::Tag(1, Box::new(Value::Integer(1u8.into()))),
      Value::Text("exact".into()),
    ),
    (
      Value::Tag(1, Box::new(Value::Float(1.25))),
      Value::Text("fractional".into()),
    ),
    (
      Value::Tag(1, Box::new(Value::Float(1.0))),
      Value::Text("float".into()),
    ),
  ];
  let value: EpochMap =
    ciborium::from_reader(to_cbor(&Value::Map(wire.clone())).as_slice()).unwrap();
  assert_eq!(value.entries.get(&1_i64.into()).unwrap(), "exact");
  assert_eq!(value.entries.get(&1.0_f64.into()).unwrap(), "float");
  assert_eq!(value.entries.get(&1.25_f64.into()).unwrap(), "fractional");
  let Value::Map(mut actual) = ciborium::from_reader(to_cbor(&value).as_slice()).unwrap() else {
    panic!("expected a map");
  };
  for (key, value) in wire.drain(..) {
    let index = actual
      .iter()
      .position(|(actual_key, _)| actual_key == &key)
      .unwrap();
    assert_eq!(actual.swap_remove(index).1, value);
  }
  assert!(actual.is_empty());
}

#[cddl(
  path = "tests/fixtures/tagged_choices.cddl",
  rule = "boxed-choice",
  substitute("selected" = "Box<Inner>")
)]
struct ScopedBoxedChoice;

#[test]
fn boxed_aliases_and_integer_fields_keep_their_tags() {
  assert!(matches!(
    round_trip::<ScopedBoxedChoice>(&date()),
    ScopedBoxedChoice::Selected(_)
  ));
  let key = Value::Integer(0u8.into());
  let leaf = Value::Map(vec![(key.clone(), Value::Null)]);
  let wire = Value::Map(vec![(key, Value::Array(vec![leaf, date()]))]);
  round_trip::<IntegerNode>(&wire);
}

mod with_any {
  #![deny(warnings)]

  use super::{date, round_trip, DateOrInt, TextOrTagged, Value, DATE};
  use cddl_derive::cddl;

  #[cddl(
    path = "tests/fixtures/tagged_choices.cddl",
    rule = "bare-or-any",
    any_type = "ciborium::Value"
  )]
  struct WithBare;

  #[cddl(
    path = "tests/fixtures/tagged_choices.cddl",
    rule = "number-or-any",
    any_type = "ciborium::Value"
  )]
  struct WithNumber;

  #[cddl(
    path = "tests/fixtures/tagged_choices.cddl",
    rule = "nullable-or-any",
    any_type = "ciborium::Value"
  )]
  struct WithNullable;

  #[cddl(
    path = "tests/fixtures/tagged_choices.cddl",
    rule = "literal-or-any",
    any_type = "ciborium::Value"
  )]
  struct WithLiteral;

  #[test]
  fn typed_bare_choices_precede_the_catch_all_without_adding_tags() {
    let text = Value::Text(DATE.into());
    assert!(matches!(
      round_trip::<WithBare>(&text),
      WithBare::TextOrTagged(_)
    ));
    assert!(matches!(
      round_trip::<WithBare>(&date()),
      WithBare::TextOrTagged(_)
    ));
    assert!(matches!(
      round_trip::<WithNumber>(&text),
      WithNumber::Any(_)
    ));
    let number = Value::Integer(4u8.into());
    assert!(matches!(
      round_trip::<WithNumber>(&number),
      WithNumber::DateOrInt(_)
    ));
    assert!(!matches!(
      round_trip::<WithNullable>(&Value::Null),
      WithNullable::Any(_)
    ));
    assert!(matches!(
      round_trip::<WithLiteral>(&Value::Text("auto".into())),
      WithLiteral::Auto
    ));
  }
}

#[test]
fn buffered_choice_budget_is_shared_by_nested_attempts_and_resets() {
  use __cddl_tag_helpers_ScopedNested::CborChoiceBudget as NestedBudget;
  use __cddl_tag_helpers_ScopedT::CborChoiceBudget as OuterBudget;
  {
    let budget = OuterBudget::enter().unwrap();
    budget.buffer(1, 1).unwrap();
    assert!((0..256).any(|_| {
      NestedBudget::enter()
        .and_then(|nested| nested.buffer(1, 2048))
        .is_err()
    }));
    assert!(budget.check().is_err());
  }
  let fresh = NestedBudget::enter().unwrap();
  fresh.buffer(1, 1).unwrap();
  assert!(fresh.charge(1).is_ok());
  assert!(fresh.check().is_ok());
}

#[test]
fn generated_choices_charge_before_replaying_the_buffer() {
  use cddl_codegen_runtime::CborChoiceBudget;

  let wire = Value::Bytes(vec![1, 2]);
  let bytes = to_cbor(&wire);
  let weight = __cddl_tag_helpers_ScopedT::cbor_weight(&wire);
  {
    let budget = CborChoiceBudget::enter().unwrap();
    budget.buffer(weight, 0).unwrap();
    // Leave just enough work to buffer the nested choice, not to replay it.
    budget.charge((3 * 64 - 1) * weight).unwrap();
    let error = ciborium::from_reader::<BytesOrInt, _>(bytes.as_slice()).unwrap_err();
    assert!(error
      .to_string()
      .contains("CBOR choice decoding limit exceeded"));
    assert!(budget.check().is_err());
  }
  round_trip::<BytesOrInt>(&wire);
}

#[test]
fn byte_choices_preserve_bare_and_tagged_bytes_without_stealing_json_text() {
  let bytes = Value::Bytes(vec![1, 2]);
  let tagged = Value::Tag(37, Box::new(bytes.clone()));
  round_trip::<BareByteChoice>(&bytes);
  round_trip::<BareByteChoice>(&tagged);
  round_trip::<BytesOrInt>(&bytes);
  round_trip::<NestedBytesOrText>(&bytes);

  for original in [serde_json::json!("abc"), serde_json::json!([1, 2])] {
    let decoded: ExplicitChoice = serde_json::from_value(original.clone()).unwrap();
    assert_eq!(serde_json::to_value(decoded).unwrap(), original);
  }
}

#[test]
fn optional_fields_distinguish_absence_from_null() {
  let key = |name: &str| Value::Text(name.into());
  round_trip::<OptionalRecord>(&Value::Map(vec![]));
  round_trip::<OptionalRecord>(&Value::Map(vec![
    (key("k"), Value::Null),
    (key("data"), Value::Null),
    (key("inline"), Value::Null),
  ]));
  round_trip::<OptionalRecord>(&Value::Map(vec![(key("data"), Value::Bytes(vec![1, 2]))]));
  round_trip::<OptionalGroupRecord>(&Value::Map(vec![(key("when"), date())]));
  round_trip::<OptionalGroupRecord>(&Value::Map(vec![
    (key("k"), Value::Null),
    (key("when"), date()),
  ]));
  for json in [
    serde_json::json!({}),
    serde_json::json!({"k":null, "data":null, "inline":null}),
  ] {
    let value: OptionalRecord = serde_json::from_value(json.clone()).unwrap();
    assert_eq!(serde_json::to_value(value).unwrap(), json);
  }
  for json in [
    serde_json::json!({"when":DATE}),
    serde_json::json!({"when":DATE, "k":null}),
  ] {
    let value: OptionalGroupRecord = serde_json::from_value(json.clone()).unwrap();
    assert_eq!(serde_json::to_value(value).unwrap(), json);
  }
}

#[test]
fn non_nullable_optional_fields_reject_present_null() {
  let key = |name: &str| Value::Text(name.into());
  let record = Value::Map(vec![(key("plain"), Value::Null)]);
  let with_group = Value::Map(vec![(key("when"), date()), (key("plain"), Value::Null)]);
  assert!(ciborium::from_reader::<OptionalRecord, _>(to_cbor(&record).as_slice()).is_err());
  assert!(
    ciborium::from_reader::<OptionalGroupRecord, _>(to_cbor(&with_group).as_slice()).is_err()
  );
  assert!(serde_json::from_value::<OptionalRecord>(serde_json::json!({"plain":null})).is_err());
  assert!(serde_json::from_value::<OptionalGroupRecord>(
    serde_json::json!({"when":DATE,"plain":null})
  )
  .is_err());
}

#[test]
fn independently_generated_epoch_fields_and_aliases_interoperate() {
  #[cddl(path = "tests/fixtures/tagged_choices.cddl", rule = "started-at")]
  struct Start;
  #[cddl(path = "tests/fixtures/tagged_choices.cddl", rule = "finished-at")]
  struct Finish;
  #[cddl(path = "tests/fixtures/tagged_choices.cddl", rule = "instant")]
  struct Timestamp;

  for at in [
    Timestamp::Int(-1),
    Timestamp::Uint(u64::MAX),
    Timestamp::Float(-0.0),
  ] {
    let start = Start { at };
    let finish = Finish { at: start.at };
    assert_eq!(finish.at, at);
    assert_eq!(to_cbor(&finish), to_cbor(&start));
  }
}

#[test]
fn positional_choice_adapters_compile_and_preserve_wire_values() {
  let pair = Value::Array(vec![date(), Value::Integer(3u8.into())]);
  assert!(matches!(
    round_trip::<PairOrText>(&pair),
    PairOrText::TaggedPair(_)
  ));
  let array = Value::Array(vec![
    Value::Integer(3u8.into()),
    Value::Text("sample".into()),
  ]);
  round_trip::<TaggedOrBareArray>(&array);
}

#[test]
fn nested_native_integer_choice_precedes_float_coercion() {
  let integer = Value::Integer(9_007_199_254_740_993u64.into());
  assert!(matches!(
    round_trip::<NumberChoice>(&integer),
    NumberChoice::EpochOrUint(EpochOrUint::Uint(9_007_199_254_740_993))
  ));
  let float = Value::Float(1.25);
  assert!(matches!(
    round_trip::<NumberChoice>(&float),
    NumberChoice::Float(_)
  ));
  let bare = Value::Text(DATE.into());
  assert!(matches!(
    round_trip::<NestedBareChoice>(&bare),
    NestedBareChoice::TextOrTagged(TextOrTagged::Tstr(_))
  ));
}

#[test]
fn other_variant_is_a_fallback_after_the_schema() {
  #[cddl(
    path = "tests/fixtures/tagged_choices.cddl",
    rule = "legacy-date-or-int",
    other_variant = true
  )]
  struct WithOther;

  let bare = Value::Text(DATE.into());
  let value: WithOther = ciborium::from_reader(to_cbor(&bare).as_slice()).unwrap();
  assert!(matches!(value, WithOther::Tdate(_)));
}

#[test]
fn map_key_dispatch_keeps_bare_text_and_its_tagged_counterpart_distinct() {
  let bare = (Value::Text(DATE.into()), Value::Integer(2u8.into()));
  let tagged = (date(), Value::Integer(3u8.into()));
  let wire = Value::Map(vec![bare.clone(), tagged.clone()]);
  let value: OrderedKeyMap = ciborium::from_reader(to_cbor(&wire).as_slice()).unwrap();
  let Value::Map(actual) = ciborium::from_reader(to_cbor(&value).as_slice()).unwrap() else {
    panic!("expected a map");
  };
  assert_eq!(actual.len(), 2);
  assert!(actual.contains(&bare) && actual.contains(&tagged));
}
