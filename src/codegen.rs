//! Shared runtime types and decoding support for generated Rust code.

extern crate std;

use core::cell::Cell;
use core::marker::PhantomData;
use std::rc::Rc;

/// Seconds since the Unix epoch, retaining the integer or float wire type.
#[derive(Clone, Copy, Debug, serde::Serialize, serde::Deserialize)]
#[serde(untagged)]
pub enum Epoch {
  /// A signed integer timestamp.
  Int(i64),
  /// An unsigned integer timestamp.
  Uint(u64),
  /// A floating-point timestamp.
  Float(f64),
}

impl Epoch {
  fn key(self) -> (u8, u64) {
    match self {
      Self::Int(value) if value < 0 => (0, value as u64),
      Self::Int(value) => (1, value as u64),
      Self::Uint(value) => (1, value),
      Self::Float(value) => (2, value.to_bits()),
    }
  }
}

impl PartialEq for Epoch {
  fn eq(&self, other: &Self) -> bool {
    self.key() == other.key()
  }
}

impl Eq for Epoch {}

impl core::hash::Hash for Epoch {
  fn hash<H: core::hash::Hasher>(&self, state: &mut H) {
    core::hash::Hash::hash(&self.key(), state)
  }
}

impl From<i64> for Epoch {
  fn from(value: i64) -> Self {
    Self::Int(value)
  }
}

impl From<f64> for Epoch {
  fn from(value: f64) -> Self {
    Self::Float(value)
  }
}

const LIMIT: &str = "CBOR choice decoding limit exceeded";

std::thread_local! {
  static CHOICES: Cell<(usize, usize, bool)> = const { Cell::new((0, 0, false)) };
}

#[doc(hidden)]
pub struct CborChoiceBudget(PhantomData<Rc<()>>);

impl CborChoiceBudget {
  pub fn enter() -> Result<Self, &'static str> {
    CHOICES.with(|state| {
      let (depth, remaining, exceeded) = state.get();
      if depth >= 64 || (depth > 0 && remaining == 0) {
        state.set((depth, remaining, true));
        return Err(LIMIT);
      }
      state.set((depth + 1, remaining, exceeded));
      Ok(Self(PhantomData))
    })
  }

  pub fn charge(&self, weight: usize) -> Result<(), &'static str> {
    CHOICES.with(|state| {
      let (depth, remaining, exceeded) = state.get();
      if depth == 1 {
        // Bound repeat visits by the size of the original buffered value.
        state.set((depth, weight.saturating_mul(32), exceeded));
      } else if let Some(remaining) = remaining.checked_sub(weight) {
        state.set((depth, remaining, exceeded));
      } else {
        state.set((depth, 0, true));
        return Err(LIMIT);
      }
      Ok(())
    })
  }

  pub fn exhausted(&self) -> bool {
    CHOICES.with(|state| state.get().2)
  }
}

impl Drop for CborChoiceBudget {
  fn drop(&mut self) {
    CHOICES.with(|state| {
      let (depth, remaining, exceeded) = state.get();
      state.set(if depth == 1 {
        (0, 0, false)
      } else {
        (depth - 1, remaining, exceeded)
      });
    });
  }
}
