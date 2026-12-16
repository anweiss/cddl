// An independent workspace: cddl-derive's dev-dependencies cannot satisfy these paths.
cddl_derive::cddl_typegen!("schema.cddl");

pub mod fundamental {
  cddl_derive::cddl_typegen!("schema.cddl", fundamental_aliases = true);
}

pub mod generated {
  include!(concat!(env!("OUT_DIR"), "/generated.rs"));
}

pub mod generated_fundamental {
  include!(concat!(env!("OUT_DIR"), "/fundamental.rs"));
}

#[cfg(test)]
mod tests {
  fn decode_and_reencode<T: serde::de::DeserializeOwned + serde::Serialize>(wire: &[u8]) -> T {
    let decoded = ciborium::from_reader(wire).unwrap();
    let mut bytes = Vec::new();
    ciborium::into_writer(&decoded, &mut bytes).unwrap();
    assert_eq!(bytes, wire);
    decoded
  }

  #[test]
  fn epoch_choices_use_the_downstream_runtime() {
    use cddl_codegen_runtime::Epoch;

    let wire = [0xc1, 0xf9, 0x3e, 0x00];
    assert!(matches!(
      decode_and_reencode(&wire),
      super::SelectedTime::Time(Epoch::Float(v)) if v == 1.5
    ));
    assert!(matches!(
      decode_and_reencode(&wire),
      super::generated::SelectedTime::Time(Epoch::Float(v)) if v == 1.5
    ));
    decode_and_reencode::<super::fundamental::SelectedTime>(&wire);
    decode_and_reencode::<super::generated_fundamental::SelectedTime>(&wire);
  }

  #[test]
  fn generated_types_work_in_a_downstream_crate() {
    let record = super::Record {
      hash: vec![1, 2, 3],
      when: "2026-09-24T00:00:00Z".into(),
      payload: serde_json::json!({"value": 1}),
    };
    let mut bytes = Vec::new();
    ciborium::into_writer(&record, &mut bytes).unwrap();
    let decoded: super::Record = ciborium::from_reader(bytes.as_slice()).unwrap();
    assert_eq!(decoded.hash, record.hash);
    assert_eq!(decoded.when, record.when);
    assert_eq!(decoded.payload, record.payload);
    let json = serde_json::to_string(&record).unwrap();
    let decoded: super::Record = serde_json::from_str(&json).unwrap();
    assert_eq!(decoded.hash, record.hash);
    let aliased: super::fundamental::Record = serde_json::from_str(&json).unwrap();
    let mut aliased_bytes = Vec::new();
    ciborium::into_writer(&aliased, &mut aliased_bytes).unwrap();
    assert_eq!(aliased_bytes, bytes);
    let decoded: super::fundamental::Record = ciborium::from_reader(bytes.as_slice()).unwrap();
    assert_eq!(decoded.when, record.when);

    let generated: super::generated::Record = serde_json::from_str(&json).unwrap();
    let mut generated_bytes = Vec::new();
    ciborium::into_writer(&generated, &mut generated_bytes).unwrap();
    assert_eq!(generated_bytes, bytes);
    let decoded: super::generated::Record =
      ciborium::from_reader(generated_bytes.as_slice()).unwrap();
    assert_eq!(decoded.hash, record.hash);

    let generated: super::generated_fundamental::Record = serde_json::from_str(&json).unwrap();
    let mut generated_bytes = Vec::new();
    ciborium::into_writer(&generated, &mut generated_bytes).unwrap();
    assert_eq!(generated_bytes, bytes);
  }
}
