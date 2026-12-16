//! Shared runtime types and decoding support for generated Rust code.

extern crate std;

use core::cell::Cell;
use core::convert::TryFrom;
use core::marker::PhantomData;
use std::rc::Rc;

/// Seconds since the Unix epoch, retaining the integer or float wire type.
#[derive(Clone, Copy, Debug)]
pub enum Epoch {
  /// A signed integer timestamp, including CBOR integers below `i64::MIN`.
  Int(i128),
  /// An unsigned integer timestamp.
  Uint(u64),
  /// A floating-point timestamp.
  Float(f64),
}

impl Epoch {
  fn key(self) -> (u8, u128) {
    match self {
      Self::Int(value) if value < 0 => (0, value as u128),
      Self::Int(value) => (1, value as u128),
      Self::Uint(value) => (1, value.into()),
      Self::Float(value) => (2, value.to_bits().into()),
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
    Self::Int(value.into())
  }
}

impl From<f64> for Epoch {
  fn from(value: f64) -> Self {
    Self::Float(value)
  }
}

fn unsupported_human_epoch_float(value: f64) -> bool {
  !value.is_finite() || value <= i64::MIN as f64 || value >= u64::MAX as f64
}

impl serde::Serialize for Epoch {
  fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
    if serializer.is_human_readable() {
      let unsupported = match self {
        Self::Int(value) => *value < i128::from(i64::MIN) || *value > i128::from(u64::MAX),
        Self::Float(value) => unsupported_human_epoch_float(*value),
        Self::Uint(_) => false,
      };
      if unsupported {
        return Err(serde::ser::Error::custom(
          "epoch exceeds the exact JSON number range for its wire type",
        ));
      }
    }
    match *self {
      Self::Int(value) => serializer.serialize_i128(value),
      Self::Uint(value) => serializer.serialize_u64(value),
      Self::Float(value) => serializer.serialize_f64(value),
    }
  }
}

impl<'de> serde::Deserialize<'de> for Epoch {
  fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
    struct EpochVisitor {
      human_readable: bool,
    }

    impl<'de> serde::de::Visitor<'de> for EpochVisitor {
      type Value = Epoch;

      fn expecting(&self, formatter: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        formatter.write_str("integer or floating-point epoch seconds")
      }

      fn visit_i64<E: serde::de::Error>(self, value: i64) -> Result<Epoch, E> {
        Ok(Epoch::Int(value.into()))
      }

      fn visit_i128<E: serde::de::Error>(self, value: i128) -> Result<Epoch, E> {
        Ok(Epoch::Int(value))
      }

      fn visit_u64<E: serde::de::Error>(self, value: u64) -> Result<Epoch, E> {
        Ok(if let Ok(signed) = i64::try_from(value) {
          Epoch::Int(signed.into())
        } else {
          Epoch::Uint(value)
        })
      }

      fn visit_f64<E: serde::de::Error>(self, value: f64) -> Result<Epoch, E> {
        if self.human_readable && unsupported_human_epoch_float(value) {
          return Err(E::custom(
            "epoch number is non-finite or could be a rounded JSON integer",
          ));
        }
        Ok(Epoch::Float(value))
      }
    }

    let human_readable = deserializer.is_human_readable();
    deserializer.deserialize_any(EpochVisitor { human_readable })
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
