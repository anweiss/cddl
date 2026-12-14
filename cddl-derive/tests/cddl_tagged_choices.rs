use cddl_derive::{cddl, cddl_typegen};
use ciborium::Value;

cddl_typegen!("tests/fixtures/tagged_choices.cddl");

#[cddl(path = "tests/fixtures/tagged_choices.cddl", rule = "item")]
struct ScopedItem;

#[cddl(path = "tests/fixtures/tagged_choices.cddl", rule = "t")]
struct ScopedT;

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
  for wire in [date(), nested] {
    validate_cbor_from_slice(schema, &to_cbor(&wire), None).unwrap();
  }
  assert!(ciborium::from_reader::<T, _>(&[0xc1, 0x61, b'x'][..]).is_err());
  let json = serde_json::json!({"value": DATE});
  let value: T = serde_json::from_value(json.clone()).unwrap();
  assert_eq!(serde_json::to_value(value).unwrap(), json);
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
