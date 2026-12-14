#![cfg(not(target_arch = "wasm32"))]

use crate::{
  ast::{Rule, Type2},
  cddl_from_str,
};

#[test]
fn hexfloat_literals_preserve_exact_binary_values() {
  for (input, expected) in [
    ("root = -0X1.8P+1", (-3.0f64).to_bits()),
    ("root = 0x4.00000000000000000000p0", 4.0f64.to_bits()),
    ("root = -0x0p99999999999999999999", (-0.0f64).to_bits()),
    ("root = 0x1.fffffffffffffp1023", f64::MAX.to_bits()),
    ("root = 0x1p-1022", f64::MIN_POSITIVE.to_bits()),
    ("root = 0x1.0p-1074", 1),
    ("root = 0x1.8p-1068", 96),
    (
      "root = 0x0.fffffffffffffp-1022",
      f64::MIN_POSITIVE.to_bits() - 1,
    ),
  ] {
    let cddl = cddl_from_str(input, false).unwrap();
    let Rule::Type { rule, .. } = &cddl.rules[0] else {
      panic!("expected a type rule");
    };
    let Type2::FloatValue { value, .. } = rule.value.type_choices[0].type1.type2 else {
      panic!("expected a float literal");
    };
    assert_eq!(value.to_bits(), expected, "{input}");
  }
}

#[test]
fn hexfloat_literals_reject_inexact_binary_values() {
  for input in [
    "root = 0x1p1024",
    "root = 0x1p-1075",
    "root = 0x1.00000000000001p0",
    "root = 0x11111111111111111p0",
    "root = 0x10000000000000001p0",
    "root = 0x1.fffffffffffff8p1023",
    "root = 0x1p99999999999999999999",
  ] {
    let error = cddl_from_str(input, false).unwrap_err();
    assert!(
      error.contains("finite and exactly representable as f64"),
      "{}: {}",
      input,
      error
    );
  }
}
