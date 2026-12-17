#![cfg(feature = "std")]
#![cfg(feature = "cbor")]
#![cfg(not(feature = "lsp"))]

use super::*;
use crate::{
  ast::*,
  token,
  visitor::{self, *},
};

use std::{
  borrow::Cow,
  collections::{BTreeSet, HashMap, HashSet},
  convert::TryFrom,
  fmt::{self, Write},
  sync::{
    atomic::{AtomicUsize, Ordering},
    Arc, Mutex,
  },
};

use super::cbor_value::{decode_cbor, has_duplicate_text_keys, Value};
use serde_json;

#[cfg(feature = "additional-controls")]
use crate::validator::control::{
  abnf_from_complex_controller, cat_operation, plus_operation, validate_abnf,
};

/// cbor validation Result
pub type Result<T> = std::result::Result<(), Error<T>>;

fn first_map_unwrap_limit(errors: &[ValidationError]) -> Option<&'static str> {
  errors
    .iter()
    .find_map(|error| map_unwrap_limit_reason(&error.reason))
}

const MAX_MAP_UNWRAP_REPLAYS: usize = 4096;

struct MapUnwrapBudget<'a> {
  remaining: AtomicUsize,
  work: MapUnwrapWork<'a>,
}

impl Default for MapUnwrapBudget<'_> {
  fn default() -> Self {
    Self {
      remaining: AtomicUsize::new(MAX_MAP_UNWRAP_REPLAYS),
      work: MapUnwrapWork::default(),
    }
  }
}

#[derive(Default)]
struct MapUnwrapChoices {
  path: Vec<usize>,
  widths: Vec<usize>,
  suppressed: bool,
  saw_unwrap: bool,
  unwrap_diagnostics: MapUnwrapDiagnostics,
}

impl MapUnwrapChoices {
  fn select(&mut self, width: usize) -> Option<usize> {
    if self.suppressed || width < 2 {
      return None;
    }
    let index = self.widths.len();
    self.widths.push(width);
    Some(self.path.get(index).copied().unwrap_or(0))
  }

  fn advance(&mut self) -> bool {
    self.path.resize(self.widths.len(), 0);
    for (index, width) in self.widths.drain(..).enumerate().rev() {
      if self.path[index] + 1 < width {
        self.path[index] += 1;
        self.path.truncate(index + 1);
        return true;
      }
    }
    false
  }
}

/// cbor validation error
#[derive(Debug)]
pub enum Error<T: std::fmt::Debug> {
  /// Zero or more validation errors
  Validation(Vec<ValidationError>),
  /// cbor parsing error
  CBORParsing(ciborium::de::Error<T>),
  /// json parsing error. Used only for parsing regex controller strings
  JSONParsing(serde_json::Error),
  /// CDDL parsing error
  CDDLParsing(String),
  /// UTF8 parsing error,
  UTF8Parsing(std::str::Utf8Error),
  /// Base16 decoding error
  Base16Decoding(base16::DecodeError),
  /// Base64 decoding error
  Base64Decoding(data_encoding::DecodeError),
  /// No complete match was found before an unwrap limit was reached.
  MapUnwrapLimit {
    /// Limit that prevented completion.
    reason: &'static str,
    /// Diagnostics from attempted matches.
    errors: Vec<ValidationError>,
  },
  /// Validation stopped before completion because active map rule calls were too deep.
  RecursionLimit {
    /// Maximum simultaneously active named-rule calls at one map location.
    limit: usize,
  },
}

impl<T: std::fmt::Debug> fmt::Display for Error<T> {
  fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
    match self {
      Error::Validation(errors) | Error::MapUnwrapLimit { errors, .. } => {
        if let Error::MapUnwrapLimit { reason, .. } = self {
          writeln!(f, "CBOR validation incomplete: {reason}")?;
        }
        let mut error_str = String::new();
        for e in errors.iter() {
          let _ = writeln!(error_str, "{}", e);
        }
        write!(f, "{}", error_str)
      }
      Error::CBORParsing(error) => write!(f, "error parsing cbor: {}", error),
      Error::JSONParsing(error) => write!(f, "error parsing json string: {}", error),
      Error::CDDLParsing(error) => write!(f, "error parsing CDDL: {}", error),
      Error::UTF8Parsing(error) => write!(f, "error parsing utf8: {}", error),
      Error::Base16Decoding(error) => write!(f, "error decoding base16: {}", error),
      Error::Base64Decoding(error) => write!(f, "error decoding base64: {}", error),
      Error::RecursionLimit { limit } => write!(
        f,
        "CBOR validation incomplete: rule recursion exceeded its depth limit of {limit} active calls"
      ),
    }
  }
}

impl<T: std::fmt::Debug + 'static> std::error::Error for Error<T> {
  fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
    match self {
      Error::CBORParsing(error) => Some(error),
      _ => None,
    }
  }
}

/// cbor validation error
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub struct ValidationError {
  /// Error message
  pub reason: String,
  /// Location in CDDL where error occurred
  pub cddl_location: String,
  /// Location in CBOR where error occurred
  pub cbor_location: String,
  /// Whether or not the error is associated with multiple type choices
  pub is_multi_type_choice: bool,
  /// Whether or not the error is associated with multiple group choices
  pub is_multi_group_choice: bool,
  /// Whether or not the error is associated with a group to choice enumeration
  pub is_group_to_choice_enum: bool,
  /// Error is associated with a type/group name group entry
  pub type_group_name_entry: Option<String>,
}

impl fmt::Display for ValidationError {
  fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
    let mut error_str = String::from("error validating");
    if self.is_multi_group_choice {
      error_str.push_str(" group choice");
    }
    if self.is_multi_type_choice {
      error_str.push_str(" type choice");
    }
    if self.is_group_to_choice_enum {
      error_str.push_str(" type choice in group to choice enumeration");
    }
    if let Some(entry) = &self.type_group_name_entry {
      let _ = write!(error_str, " group entry associated with rule \"{}\"", entry);
    }

    write!(
      f,
      "{} at cbor location {}: {}",
      error_str, self.cbor_location, self.reason
    )
  }
}

impl std::error::Error for ValidationError {
  fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
    None
  }
}

impl<T: std::fmt::Debug> Error<T> {
  #[cfg(not(target_arch = "wasm32"))]
  pub(crate) fn from_decode_error(error: super::cbor_value::DecodeError) -> Self {
    match error {
      super::cbor_value::DecodeError::DuplicateTextKey => {
        Self::CBORParsing(ciborium::de::Error::Semantic(None, error.to_string()))
      }
      // Preserve the existing public classification of unrelated decode errors.
      _ => Self::CDDLParsing(error.to_string()),
    }
  }

  fn from_validator(cv: &CBORValidator, reason: String) -> Self {
    Error::Validation(vec![ValidationError {
      cddl_location: cv.state.cddl_location.clone(),
      cbor_location: cv.state.data_location.clone(),
      reason,
      is_multi_type_choice: cv.state.is_multi_type_choice,
      is_group_to_choice_enum: cv.state.is_group_to_choice_enum,
      type_group_name_entry: cv.state.type_group_name_entry.map(|e| e.to_string()),
      is_multi_group_choice: cv.state.is_multi_group_choice,
    }])
  }
}

#[derive(Clone)]
struct GenericEvaluationContext<'a> {
  rule_name: &'a str,
  args: Vec<Type1<'a>>,
}

#[derive(Clone)]
struct SingleMapEntryClaim<'a> {
  entry_index: usize,
  entry: Option<ValueMemberKeyEntry<'a>>,
  generic_context: Option<GenericEvaluationContext<'a>>,
}

#[derive(Clone)]
struct MapEntryCandidates {
  indices: Vec<usize>,
  retry_assignment: bool,
  incomplete: Option<&'static str>,
}

#[derive(Clone, Copy, Eq, Hash, PartialEq)]
enum MapRowDomain {
  Integer,
  Unsigned,
  Negative,
  Text,
  Bytes,
  Bool,
}

impl MapRowDomain {
  fn from_token(token: Token<'_>) -> Option<Self> {
    match token {
      Token::INT => Some(Self::Integer),
      Token::UINT => Some(Self::Unsigned),
      Token::NINT => Some(Self::Negative),
      Token::TEXT | Token::TSTR => Some(Self::Text),
      Token::BYTES | Token::BSTR => Some(Self::Bytes),
      Token::BOOL => Some(Self::Bool),
      _ => None,
    }
  }

  fn overlaps(self, other: Self) -> bool {
    self == other
      || matches!(
        (self, other),
        (Self::Integer, Self::Unsigned | Self::Negative)
          | (Self::Unsigned | Self::Negative, Self::Integer)
      )
  }

  fn from_value(value: &Value, all_integers: bool) -> Option<Self> {
    match value {
      Value::Integer(_) if all_integers => Some(Self::Integer),
      Value::Integer(key) if i128::from(*key) < 0 => Some(Self::Negative),
      Value::Integer(_) => Some(Self::Unsigned),
      Value::Text(_) => Some(Self::Text),
      Value::Bytes(_) => Some(Self::Bytes),
      Value::Bool(_) => Some(Self::Bool),
      _ => None,
    }
  }
}

#[derive(Eq, Hash, PartialEq)]
struct NumericTargetIdentity {
  cddl: usize,
  target: String,
  generic_bindings: String,
  features: String,
}

#[derive(Eq, Hash, PartialEq)]
struct NumericTargetProbeKey {
  identity: NumericTargetIdentity,
  data_location: String,
  is_multi_type_choice: bool,
  is_multi_group_choice: bool,
  is_group_to_choice_enum: bool,
  type_group_name_entry: Option<String>,
}

#[derive(Clone)]
enum NumericTargetProbeResult {
  Match,
  NoMatch(Vec<ValidationError>),
}

#[derive(Eq, Hash, PartialEq)]
enum ControllerOperandKey {
  Integer(String),
  Float(u64),
  Bytes(Vec<u8>),
  Text(String),
  Other(String),
}

impl From<&Value> for ControllerOperandKey {
  fn from(value: &Value) -> Self {
    match value {
      Value::Integer(value) => Self::Integer(format!("{value:?}")),
      Value::Float(value) => Self::Float(value.to_bits()),
      Value::Bytes(value) => Self::Bytes(value.clone()),
      Value::Text(value) => Self::Text(value.clone()),
      _ => Self::Other(format!("{value:?}")),
    }
  }
}

#[derive(Eq, Hash, PartialEq)]
struct ControllerDomainProbeKey {
  operand: ControllerOperandKey,
  target: NumericTargetIdentity,
}

#[derive(Clone)]
struct ControllerDomain<'a> {
  target: Type2<'a>,
  generic_rules: Vec<GenericRule<'a>>,
  generic_rule: Option<&'a str>,
}

/// cbor validator type
#[derive(Clone)]
pub struct CBORValidator<'a> {
  /// Shared validation state (common CDDL tracking fields).
  /// Access shared fields via `self.state.*`.
  pub state: super::ValidationState<'a>,
  pub(super) numeric_context: NumericContext,
  cbor: Value,
  errors: Vec<ValidationError>,
  // Direct map-member value relayed from key validation to its group entry.
  object_value: Option<Value>,
  // Str value of cut detected in current state of AST evaluation
  cut_value: Option<Type1<'a>>,
  // Physical indices into the current decoded map are the authoritative
  // ownership ledger. CBOR key equivalence is a separate validity concern and
  // must never determine whether a pair is available or accounted for.
  claimed_map_entries: BTreeSet<usize>,
  // Incomplete speculative matches do not matter once coverage is proven.
  map_pair_limits: HashMap<usize, &'static str>,
  omitted_map_limit: Option<&'static str>,
  complete_map_choices: bool,
  repeating_map_group: bool,
  map_group_work: Option<Arc<AtomicUsize>>,
  map_unwrap_choices: Option<Arc<Mutex<MapUnwrapChoices>>>,
  map_unwrap_budget: Arc<MapUnwrapBudget<'a>>,
  // Direct non-repeating claims used by physical-pair allocation. Each claim
  // retains the member context needed for transactional reassignment.
  single_entry_claims: Vec<SingleMapEntryClaim<'a>>,
  // Claim created by the member key currently being visited.
  active_single_entry_claim: Option<usize>,
  // Isolated compatibility probes must not recursively start another map
  // assignment search when the tested pair does not match.
  probing_single_entry_assignment: bool,
  // Shared only by validator copies of this immutable CBOR value.
  numeric_target_checks: Arc<Mutex<HashMap<NumericTargetProbeKey, NumericTargetProbeResult>>>,
  numeric_probe_recursions: Arc<Mutex<usize>>,
  controller_domain_checks: Arc<Mutex<HashMap<ControllerDomainProbeKey, NumericTargetProbeResult>>>,
  numeric_controller_checks: Arc<Mutex<HashMap<ControllerDomainProbeKey, bool>>>,
  controller_domains: Vec<ControllerDomain<'a>>,
  // Candidate batch produced while visiting one map member's key.
  // `visit_value_member_key_entry` immediately takes this relay field so the
  // physical indices cannot affect a later group entry.
  map_entry_candidates: Option<MapEntryCandidates>,
  // Whether or not the validator is validating a map entry value
  validating_value: bool,
  range_upper: Option<usize>,
}

impl<'a> CBORValidator<'a> {
  fn visit_enumeration_choice<T: std::fmt::Debug + 'static>(
    &mut self,
    choice: &GroupChoice<'a>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let previous = self.numeric_context.begin_evaluation();
    let result = self.evaluate_enumeration_choice(choice);
    self.numeric_context.work = previous;
    result
  }

  fn evaluate_enumeration_choice<T: std::fmt::Debug + 'static>(
    &mut self,
    choice: &GroupChoice<'a>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    charge_numeric_probe(&self.numeric_context)
      .map_err(|()| Error::from_validator(self, "enumeration work limit exceeded".to_string()))?;
    let choices = enumeration_type_choices(&self.state, choice).map_err(|()| {
      Error::from_validator(self, "enumeration expansion limit exceeded".to_string())
    })?;
    if choices.is_empty() {
      self.add_error("empty group enumeration has no members".to_string());
      return Ok(());
    }
    self.visit_isolated_alternatives::<T, _, _>(&choices, |candidate, choice| {
      let previous = std::mem::replace(&mut candidate.state.is_group_to_choice_enum, true);
      let mut result = candidate.visit_type_choice(choice);
      for error in &mut candidate.errors {
        error.is_group_to_choice_enum = true;
      }
      if let Err(Error::Validation(errors)) = &mut result {
        for error in errors {
          error.is_group_to_choice_enum = true;
        }
      }
      candidate.state.is_group_to_choice_enum = previous;
      result
    })?;
    Ok(())
  }

  fn record_numeric_cycle<T: std::fmt::Debug + 'static>(
    &mut self,
    marker: &str,
    message: String,
  ) -> visitor::Result<Error<T>> {
    self.note_numeric_probe_recursion();
    match self.numeric_context.recursion(marker) {
      NumericRecursion::Cut => {
        self.add_error(message);
        Ok(())
      }
      NumericRecursion::InvalidConstraint => Err(Error::from_validator(
        self,
        "recursive constraint depends on its own negation".to_string(),
      )),
    }
  }

  fn visit_named_rule_path<T: std::fmt::Debug + 'static>(
    &mut self,
    ident: &Identifier<'a>,
    visit: impl FnOnce(&mut Self) -> visitor::Result<Error<T>>,
  ) -> visitor::Result<Error<T>> {
    self.visit_rule_instance_path(ident, qualified_ident_key(ident), false, visit)
  }

  fn visit_rule_instance_path<T: std::fmt::Debug + 'static>(
    &mut self,
    ident: &Identifier<'a>,
    rule: String,
    generic_group: bool,
    visit: impl FnOnce(&mut Self) -> visitor::Result<Error<T>>,
  ) -> visitor::Result<Error<T>> {
    let location = &self.state.data_location;
    let scope = (generic_group || matches!(self.cbor, Value::Map(_)))
      .then(|| format!("#map-rule\0{}\0{location}\0", location.len()));
    let marker = if let Some(scope) = &scope {
      format!("{scope}{rule}\0{}", self.claimed_map_entries.len())
    } else {
      format!("{rule}\0{location}")
    };
    if self.state.visited_rules.contains(&marker) {
      return self.record_numeric_cycle(
        &marker,
        format!("Recursive rule reference detected: {}", ident),
      );
    }
    if scope.is_some_and(|scope| {
      self
        .state
        .visited_rules
        .iter()
        .filter(|rule| rule.starts_with(&scope))
        .take(MAX_ACTIVE_MAP_RULE_CALLS)
        .count()
        == MAX_ACTIVE_MAP_RULE_CALLS
    }) {
      return Err(Error::RecursionLimit {
        limit: MAX_ACTIVE_MAP_RULE_CALLS,
      });
    }
    self.state.visited_rules.insert(marker.clone());
    let result = visit(self);
    self.state.visited_rules.remove(&marker);
    result
  }

  fn validate_base64_url_tag(&mut self) {
    if let Value::Tag(33, value) = &self.cbor {
      if let Value::Text(text) = value.as_ref() {
        if let Err(error) = base64_url::decode(text) {
          self.add_error(format!(
            "expected base64 URL data type, decoding error: {}",
            error
          ));
        }
        return;
      }
    }
    self.add_error("expected b64url tag 33 with a text payload".into());
  }

  fn visit_structural_prelude<T: std::fmt::Debug + 'static>(
    &mut self,
    token: &Token,
  ) -> Option<visitor::Result<Error<T>>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if self.state.is_member_key && matches!(self.cbor, Value::Map(_)) {
      return None;
    }
    structural_prelude_type(token, &self.cbor)
      .map(|tagged_data_type| self.visit_type2(&tagged_data_type))
  }

  #[cfg(not(target_arch = "wasm32"))]
  #[cfg(feature = "additional-controls")]
  /// New cborValidation from CDDL AST and cbor value
  pub fn new(cddl: &'a CDDL<'a>, cbor: Value, enabled_features: Option<&'a [&'a str]>) -> Self {
    CBORValidator {
      state: super::ValidationState::new(cddl, enabled_features),
      numeric_context: Default::default(),
      cbor,
      errors: Vec::default(),
      object_value: None,
      cut_value: None,
      claimed_map_entries: BTreeSet::new(),
      map_pair_limits: HashMap::new(),
      omitted_map_limit: None,
      complete_map_choices: false,
      repeating_map_group: false,
      map_group_work: None,
      map_unwrap_choices: None,
      map_unwrap_budget: Arc::default(),
      single_entry_claims: Vec::new(),
      active_single_entry_claim: None,
      probing_single_entry_assignment: false,
      numeric_target_checks: Arc::default(),
      numeric_probe_recursions: Arc::default(),
      controller_domain_checks: Arc::default(),
      numeric_controller_checks: Arc::default(),
      controller_domains: Vec::new(),
      map_entry_candidates: None,
      validating_value: false,
      range_upper: None,
    }
  }

  #[cfg(not(target_arch = "wasm32"))]
  #[cfg(not(feature = "additional-controls"))]
  /// New cborValidation from CDDL AST and cbor value
  pub fn new(cddl: &'a CDDL<'a>, cbor: Value) -> Self {
    CBORValidator {
      state: super::ValidationState::new(cddl),
      numeric_context: Default::default(),
      cbor,
      errors: Vec::default(),
      object_value: None,
      cut_value: None,
      claimed_map_entries: BTreeSet::new(),
      map_pair_limits: HashMap::new(),
      omitted_map_limit: None,
      complete_map_choices: false,
      repeating_map_group: false,
      map_group_work: None,
      map_unwrap_choices: None,
      map_unwrap_budget: Arc::default(),
      single_entry_claims: Vec::new(),
      active_single_entry_claim: None,
      probing_single_entry_assignment: false,
      numeric_target_checks: Arc::default(),
      numeric_probe_recursions: Arc::default(),
      controller_domain_checks: Arc::default(),
      numeric_controller_checks: Arc::default(),
      controller_domains: Vec::new(),
      map_entry_candidates: None,
      validating_value: false,
      range_upper: None,
    }
  }

  #[cfg(target_arch = "wasm32")]
  #[cfg(feature = "additional-controls")]
  /// New cborValidation from CDDL AST and cbor value
  pub fn new(cddl: &'a CDDL<'a>, cbor: Value, enabled_features: Option<Box<[JsValue]>>) -> Self {
    CBORValidator {
      state: super::ValidationState::new(cddl, enabled_features),
      numeric_context: Default::default(),
      cbor,
      errors: Vec::default(),
      object_value: None,
      cut_value: None,
      claimed_map_entries: BTreeSet::new(),
      map_pair_limits: HashMap::new(),
      omitted_map_limit: None,
      complete_map_choices: false,
      repeating_map_group: false,
      map_group_work: None,
      map_unwrap_choices: None,
      map_unwrap_budget: Arc::default(),
      single_entry_claims: Vec::new(),
      active_single_entry_claim: None,
      probing_single_entry_assignment: false,
      numeric_target_checks: Arc::default(),
      numeric_probe_recursions: Arc::default(),
      controller_domain_checks: Arc::default(),
      numeric_controller_checks: Arc::default(),
      controller_domains: Vec::new(),
      map_entry_candidates: None,
      validating_value: false,
      range_upper: None,
    }
  }

  #[cfg(target_arch = "wasm32")]
  #[cfg(not(feature = "additional-controls"))]
  /// New cborValidation from CDDL AST and cbor value
  pub fn new(cddl: &'a CDDL<'a>, cbor: Value) -> Self {
    CBORValidator {
      state: super::ValidationState::new(cddl),
      numeric_context: Default::default(),
      cbor,
      errors: Vec::default(),
      object_value: None,
      cut_value: None,
      claimed_map_entries: BTreeSet::new(),
      map_pair_limits: HashMap::new(),
      omitted_map_limit: None,
      complete_map_choices: false,
      repeating_map_group: false,
      map_group_work: None,
      map_unwrap_choices: None,
      map_unwrap_budget: Arc::default(),
      single_entry_claims: Vec::new(),
      active_single_entry_claim: None,
      probing_single_entry_assignment: false,
      numeric_target_checks: Arc::default(),
      numeric_probe_recursions: Arc::default(),
      controller_domain_checks: Arc::default(),
      numeric_controller_checks: Arc::default(),
      controller_domains: Vec::new(),
      map_entry_candidates: None,
      validating_value: false,
      range_upper: None,
    }
  }

  /// Extract the underlying CBOR Value.
  pub fn extract_cbor(self) -> Value {
    self.cbor
  }

  fn numeric_target_probe_key(&self, target: &Type2<'a>) -> NumericTargetProbeKey {
    #[cfg(feature = "additional-controls")]
    let features = format!("{:?}", self.state.enabled_features);
    #[cfg(not(feature = "additional-controls"))]
    let features = String::new();
    let generic_bindings = match target {
      Type2::Typename {
        ident,
        generic_args,
        ..
      } => generic_args
        .as_ref()
        .map(|args| format!("{:?}", resolved_generic_args(&self.state, args)))
        .or_else(|| {
          super::generic_argument_for_param(&self.state, ident.ident)
            .map(|arg| format!("{:?}", resolve_generic_argument(&self.state, &arg)))
        })
        .unwrap_or_default(),
      _ => String::new(),
    };
    NumericTargetProbeKey {
      identity: NumericTargetIdentity {
        cddl: self.state.cddl as *const CDDL<'a> as usize,
        target: format!("{target:?}"),
        generic_bindings,
        features,
      },
      data_location: self.state.data_location.clone(),
      is_multi_type_choice: self.state.is_multi_type_choice,
      is_multi_group_choice: self.state.is_multi_group_choice,
      is_group_to_choice_enum: self.state.is_group_to_choice_enum,
      type_group_name_entry: self.state.type_group_name_entry.map(str::to_owned),
    }
  }

  fn extend_unique_errors(&mut self, errors: Vec<ValidationError>) {
    let mut seen: HashSet<_> = self.errors.iter().cloned().collect();
    self.errors.extend(
      errors
        .into_iter()
        .filter(|error| seen.insert(error.clone())),
    );
  }

  fn probe_numeric_target<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &Type2<'a>,
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let key = self.numeric_target_probe_key(target);
    let cached = self
      .numeric_target_checks
      .lock()
      .ok()
      .and_then(|checks| checks.get(&key).cloned());
    match cached {
      Some(NumericTargetProbeResult::Match) => return Ok(true),
      Some(NumericTargetProbeResult::NoMatch(errors)) => {
        self.extend_unique_errors(errors);
        return Ok(false);
      }
      None => {}
    }

    #[cfg(all(test, not(target_arch = "wasm32")))]
    tests::NUMERIC_TARGET_PROBE_MISSES.with(|count| count.set(count.get() + 1));
    let mut probe = self.new_with_recursion_state(self.cbor.clone());
    probe.numeric_target_checks = Arc::clone(&self.numeric_target_checks);
    probe.state.data_location = self.state.data_location.clone();
    probe.state.is_multi_type_choice = self.state.is_multi_type_choice;
    probe.state.is_multi_group_choice = self.state.is_multi_group_choice;
    probe.state.is_group_to_choice_enum = self.state.is_group_to_choice_enum;
    probe.state.type_group_name_entry = self.state.type_group_name_entry;
    let recursion_count = self
      .numeric_probe_recursions
      .lock()
      .ok()
      .map(|count| *count);
    probe.visit_type2(target)?;
    let cacheable_match = first_map_unwrap_limit(&probe.errors).is_none()
      && recursion_count.is_some_and(|count| {
        count != usize::MAX
          && self
            .numeric_probe_recursions
            .lock()
            .is_ok_and(|current| *current == count)
      });
    if !probe.errors.is_empty() {
      // A cycle cut can reject a branch that succeeds from another entry path.
      if cacheable_match {
        if let Ok(mut checks) = self.numeric_target_checks.lock() {
          checks.insert(key, NumericTargetProbeResult::NoMatch(probe.errors.clone()));
        }
      }
      self.extend_unique_errors(probe.errors);
      return Ok(false);
    }
    // Neither successful nor failed cycle-dependent probes are complete proofs.
    if cacheable_match {
      if let Ok(mut checks) = self.numeric_target_checks.lock() {
        checks.insert(key, NumericTargetProbeResult::Match);
      }
    }
    Ok(true)
  }

  fn note_numeric_probe_recursion(&self) {
    if let Ok(mut count) = self.numeric_probe_recursions.lock() {
      *count = count.saturating_add(1);
    }
  }

  fn visit_numeric_controller<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &Type2<'a>,
    controller: &Type2<'a>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    self.controller_domains.push(ControllerDomain {
      target: target.clone(),
      generic_rules: self.state.generic_rules.clone(),
      generic_rule: self.state.eval_generic_rule,
    });
    let result = self.visit_type2(controller);
    self.controller_domains.pop();
    result
  }

  fn controller_value_matches_domains<T: std::fmt::Debug + 'static>(
    &mut self,
    value: &token::Value<'a>,
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    for domain in self.controller_domains.clone() {
      let value = token_value_into_cbor_value(value.clone());
      let mut probe = self.new_with_recursion_state(value.clone());
      probe.state.generic_rules = domain.generic_rules;
      probe.state.eval_generic_rule = domain.generic_rule;
      probe.state.data_location = self.state.data_location.clone();
      let key = ControllerDomainProbeKey {
        operand: ControllerOperandKey::from(&value),
        target: probe.numeric_target_probe_key(&domain.target).identity,
      };
      let cached = probe
        .controller_domain_checks
        .lock()
        .ok()
        .and_then(|checks| checks.get(&key).cloned());
      match cached {
        Some(NumericTargetProbeResult::Match) => continue,
        Some(NumericTargetProbeResult::NoMatch(errors)) => {
          self.replay_controller_errors(errors);
          return Ok(false);
        }
        None => {}
      }
      let recursion_count = probe
        .numeric_probe_recursions
        .lock()
        .ok()
        .map(|count| *count);
      probe.visit_type2(&domain.target)?;
      let cacheable = first_map_unwrap_limit(&probe.errors).is_none()
        && recursion_count.is_some_and(|count| {
          count != usize::MAX
            && probe
              .numeric_probe_recursions
              .lock()
              .is_ok_and(|current| *current == count)
        });
      if !probe.errors.is_empty() {
        for error in &mut probe.errors {
          if map_unwrap_limit_reason(&error.reason).is_none() {
            error.reason = format!("numeric controller: {}", error.reason);
          }
          error.cbor_location = error
            .cbor_location
            .strip_prefix(&self.state.data_location)
            .unwrap_or(&error.cbor_location)
            .to_owned();
        }
        if cacheable {
          if let Ok(mut checks) = probe.controller_domain_checks.lock() {
            checks.insert(key, NumericTargetProbeResult::NoMatch(probe.errors.clone()));
          }
        }
        self.replay_controller_errors(probe.errors);
        return Ok(false);
      }
      if cacheable {
        if let Ok(mut checks) = probe.controller_domain_checks.lock() {
          checks.insert(key, NumericTargetProbeResult::Match);
        }
      }
    }
    Ok(true)
  }

  fn replay_controller_errors(&mut self, mut errors: Vec<ValidationError>) {
    for error in &mut errors {
      error.cbor_location = format!("{}{}", self.state.data_location, error.cbor_location);
      error.is_multi_type_choice = self.state.is_multi_type_choice;
      error.is_multi_group_choice = self.state.is_multi_group_choice;
      error.is_group_to_choice_enum = self.state.is_group_to_choice_enum;
      error.type_group_name_entry = self.state.type_group_name_entry.map(str::to_owned);
    }
    self.extend_unique_errors(errors);
  }

  fn visit_group_entry_alternatives<T: std::fmt::Debug + 'static>(
    &mut self,
    entries: &[&GroupEntry<'a>],
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if entries.is_empty() {
      return Ok(false);
    }
    self.visit_isolated_alternatives::<T, _, _>(entries, |candidate, entry| {
      candidate.visit_group_entry(entry)
    })
  }

  fn visit_incremental_group_reference<T: std::fmt::Debug + 'static>(
    &mut self,
    entry: &TypeGroupnameEntry<'a>,
    alternates: &[&GroupEntry<'a>],
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let has_base_rule = rule_from_ident(self.state.cddl, &entry.name).is_some();
    if !has_base_rule && !alternates.is_empty() {
      self.visit_named_rule_path(&entry.name, |candidate| {
        let Some(index) = candidate.planned_map_choice(alternates.len()) else {
          return candidate
            .visit_group_entry_alternatives(alternates)
            .map(|_| ());
        };
        let alternate = alternates.get(index).ok_or_else(|| {
          Error::from_validator(
            candidate,
            "invalid named map group-choice replay index".into(),
          )
        })?;
        candidate.visit_group_entry(alternate)
      })?;
    } else if has_base_rule && self.map_unwrap_choices.is_some() {
      // The rule visitor records the incremental choices together with the base.
      walk_type_groupname_entry(self, entry)?;
    } else if !alternates.is_empty() {
      let mut matched = false;
      self.visit_named_rule_path(&entry.name, |candidate| {
        matched = candidate.visit_group_entry_alternatives(alternates)?;
        Ok(())
      })?;
      if !matched {
        return Ok(false);
      }
    } else {
      return Ok(false);
    }
    self.state.type_group_name_entry = None;
    Ok(true)
  }

  fn visit_isolated_alternatives<T: std::fmt::Debug + 'static, A, F>(
    &mut self,
    entries: &[A],
    mut visit: F,
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
    F: FnMut(&mut Self, &A) -> visitor::Result<Error<T>>,
  {
    if entries.is_empty() {
      return Ok(false);
    }
    let checkpoint = self.clone();
    let mut errors = Vec::new();
    let mut pair_limits = HashMap::new();
    let mut incomplete = None;
    for entry in entries {
      let mut candidate = checkpoint.clone();
      candidate.errors.clear();
      let result = visit(&mut candidate, entry);
      candidate.retain_choice_depth_error(result)?;
      if candidate.errors.is_empty() {
        candidate.errors = checkpoint.errors;
        *self = candidate;
        return Ok(true);
      }
      pair_limits.extend(candidate.map_pair_limits);
      incomplete = incomplete.or(candidate.omitted_map_limit);
      errors.extend(candidate.errors);
    }
    self.map_pair_limits.extend(pair_limits);
    self.omitted_map_limit = self.omitted_map_limit.or(incomplete);
    self.extend_unique_errors(errors);
    Ok(false)
  }

  fn retain_choice_depth_error<T: std::fmt::Debug>(
    &mut self,
    result: visitor::Result<Error<T>>,
  ) -> visitor::Result<Error<T>> {
    if matches!(result, Err(Error::RecursionLimit { .. })) {
      self.add_error(MAP_RULE_DEPTH_ERROR.into());
      return Ok(());
    }
    result
  }

  #[cfg(feature = "additional-controls")]
  fn visit_computed_alternatives<T: std::fmt::Debug + 'static>(
    &mut self,
    values: &[Type2<'a>],
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    self.visit_isolated_alternatives::<T, _, _>(values, |candidate, value| {
      candidate.visit_type2(value)
    })?;
    Ok(())
  }

  #[cfg(feature = "additional-controls")]
  fn visit_feature_control<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &Type2<'a>,
    controller: &Type2<'a>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let Some(features) = &self.state.enabled_features else {
      return Ok(());
    };
    let feature = match text_value_from_type2(self.state.cddl, controller) {
      Some(Type2::TextValue { value, .. }) => value.to_string(),
      Some(Type2::UTF8ByteString { value, .. }) => std::str::from_utf8(value)
        .map_err(Error::UTF8Parsing)?
        .to_owned(),
      _ => return Ok(()),
    };
    #[cfg(not(target_arch = "wasm32"))]
    let enabled = features.contains(&feature.as_str());
    #[cfg(target_arch = "wasm32")]
    let enabled = features.contains(&JsValue::from_str(&feature));
    if !enabled {
      self
        .state
        .disabled_features
        .get_or_insert_with(Vec::new)
        .push(feature);
      return Ok(());
    }

    // A feature gate changes availability, not an inherited operand operation.
    let previous_ctrl = self.state.ctrl;
    if previous_ctrl.is_none() || is_target_validating_context(previous_ctrl.as_ref()) {
      self.state.ctrl = Some(ControlOperator::FEATURE);
    }
    let error_count = self.errors.len();
    let result = self.visit_type2(target);
    self.state.ctrl = previous_ctrl;
    if self.errors.len() > error_count {
      self.state.has_feature_errors = true;
    }
    result
  }

  fn validate_equality_control<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &Type2<'a>,
    controller: &Type2<'a>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    match target {
      Type2::Typename { ident, .. } => {
        if is_ident_string_data_type(self.state.cddl, ident)
          || is_ident_numeric_data_type(self.state.cddl, ident)
        {
          if is_numeric_controller_context(self.state.ctrl.as_ref()) {
            if is_ident_numeric_data_type(self.state.cddl, ident) {
              return self.visit_numeric_controller::<T>(target, controller);
            }
            return self.visit_type2(controller);
          }
          let previous_ctrl = self.state.ctrl;
          if is_target_validating_context(previous_ctrl.as_ref()) {
            self.state.ctrl = None;
          }
          let result = self.visit_type2(controller);
          self.state.ctrl = previous_ctrl;
          return result;
        }
      }
      Type2::Array { .. } => {
        if let Value::Array(_) = &self.cbor {
          self.visit_type2(controller)?;
          return Ok(());
        }
      }
      Type2::Map { .. } => {
        if let Value::Map(_) = &self.cbor {
          if self.state.is_member_key {
            return self.validate_map_control_keys::<T>(target, controller, ControlOperator::EQ);
          }
          let mut probe = self.clone();
          probe.errors.clear();
          probe.state.ctrl = None;
          probe.state.is_ctrl_map_equality = false;
          probe.complete_map_choices = true;
          probe.visit_type2(target)?;
          if !probe.errors.is_empty() {
            self.errors.append(&mut probe.errors);
            return Ok(());
          }
          let ctrl = self.state.ctrl.replace(ControlOperator::EQ);
          // Closed-map matching checks actual coverage, including repetitions.
          let equality = std::mem::replace(&mut self.state.is_ctrl_map_equality, false);
          let complete = std::mem::replace(&mut self.complete_map_choices, true);
          let result = self.visit_type2(controller);
          self.complete_map_choices = complete;
          self.state.ctrl = ctrl;
          self.state.is_ctrl_map_equality = equality;
          return result;
        }
        self.add_error(format!(
          "expected map object {}, got {:?}",
          target, self.cbor
        ));
      }
      _ => self.add_error(format!(
        "target for .eq operator must be a string, numerical, array or map data type, got {}",
        target
      )),
    }
    Ok(())
  }

  fn validate_map_inequality<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &Type2<'a>,
    controller: &Type2<'a>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if self.state.is_member_key && matches!(self.cbor, Value::Map(_)) {
      return self.validate_map_control_keys::<T>(target, controller, ControlOperator::NE);
    }
    let mut target_validator = self.clone();
    target_validator.errors.clear();
    target_validator.state.ctrl = None;
    target_validator.state.is_ctrl_map_equality = false;
    target_validator.complete_map_choices = true;
    target_validator.visit_type2(target)?;
    if !target_validator.errors.is_empty() {
      self.errors.append(&mut target_validator.errors);
      return Ok(());
    }

    let mut candidate = self.clone();
    candidate.errors.clear();
    candidate.state.ctrl = Some(ControlOperator::EQ);
    candidate.state.is_ctrl_map_equality = false;
    candidate.complete_map_choices = true;
    candidate.numeric_context.enter_negative(&self.state);
    candidate.visit_type2(controller)?;
    if candidate.errors.is_empty() {
      self.add_error("map must not match the .ne controller".into());
    } else if let Some(reason) = candidate
      .errors
      .iter()
      .find_map(|e| map_unwrap_limit_reason(&e.reason))
    {
      self.add_error(reason.into());
    }
    Ok(())
  }

  fn visit_intersection_operand<T: std::fmt::Debug + 'static>(
    &mut self,
    operand: &Type2<'a>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if !matches!(self.cbor, Value::Map(_)) || self.state.is_member_key {
      return self.visit_type2(operand);
    }
    let mut probe = self.new_with_recursion_state(self.cbor.clone());
    probe.state = self.state.clone();
    probe.visit_type2(operand)?;
    self.state = probe.state;
    self.errors.extend(probe.errors);
    Ok(())
  }

  fn validate_map_control_keys<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &Type2<'a>,
    controller: &Type2<'a>,
    control: ControlOperator,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let Value::Map(entries) = &self.cbor else {
      return Ok(());
    };
    let (min, max) = occurrence_bounds(self.state.occurrence);
    let single_cut = max == Some(1) && self.state.is_cut_present;
    let mut candidates = Vec::new();
    let mut key_limit = None;
    for (index, (key, value)) in entries.iter().enumerate() {
      if !Self::is_unconsumed_map_entry(index, &self.claimed_map_entries) {
        continue;
      }
      let (matched, incomplete) =
        self.probe_map_control_key::<T>(key, target, controller, control)?;
      if matched {
        if single_cut {
          let entry = (index, key.clone(), value.clone());
          self.claim_single_map_entry(Some(entry), false);
          return Ok(());
        }
        candidates.push(index);
      } else if let Some(reason) = incomplete {
        key_limit = key_limit.or(Some(reason));
        self.map_pair_limits.entry(index).or_insert(reason);
      }
    }
    if !single_cut {
      self.map_entry_candidates = Some(MapEntryCandidates {
        indices: candidates,
        retry_assignment: true,
        incomplete: key_limit,
      });
    } else if self.claim_held_map_control_key::<T>(target, controller, control)? {
      return Ok(());
    } else if min != 0 {
      if let Some(reason) = key_limit {
        self.add_error(reason.into());
      }
      self.add_error(format!(
        "map requires entry key matching {} {} {}",
        target, control, controller
      ));
    } else {
      self.claim_single_map_entry(None, true);
    }
    Ok(())
  }

  fn probe_map_control_key<T: std::fmt::Debug + 'static>(
    &self,
    key: &Value,
    target: &Type2<'a>,
    controller: &Type2<'a>,
    control: ControlOperator,
  ) -> std::result::Result<(bool, Option<&'static str>), Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if matches!(control, ControlOperator::EQ | ControlOperator::NE) && !matches!(key, Value::Map(_))
    {
      return Ok((false, None));
    }
    let mut probe = self.new_with_recursion_state(key.clone());
    probe.state.data_location = key_probe_location(&self.state.data_location, key);
    match control {
      ControlOperator::EQ => probe.validate_equality_control::<T>(target, controller)?,
      ControlOperator::NE => probe.validate_map_inequality::<T>(target, controller)?,
      _ => probe.visit_control_operator(target, control, controller)?,
    }
    Ok((
      probe.errors.is_empty(),
      first_map_unwrap_limit(&probe.errors),
    ))
  }

  fn claim_held_map_control_key<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &Type2<'a>,
    controller: &Type2<'a>,
    control: ControlOperator,
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if self.probing_single_entry_assignment {
      return Ok(false);
    }
    let held: BTreeSet<_> = self
      .single_entry_claims
      .iter()
      .filter(|claim| {
        claim
          .entry
          .as_ref()
          .is_some_and(|entry| !Self::member_key_has_cut(entry))
      })
      .map(|claim| claim.entry_index)
      .collect();
    for index in held {
      let Value::Map(entries) = &self.cbor else {
        return Ok(false);
      };
      let (key, value) = &entries[index];
      let (matched, incomplete) =
        self.probe_map_control_key::<T>(key, target, controller, control)?;
      self.omitted_map_limit = self.omitted_map_limit.or(incomplete);
      if matched {
        let pair = (index, key.clone(), value.clone());
        if self.release_single_map_entry::<T>(index)? {
          self.claim_single_map_entry(Some(pair), false);
          return Ok(true);
        }
      }
    }
    Ok(false)
  }

  /// Claim one map entry for a member-key type that has no repeating
  /// occurrence. A missing optional entry skips its value type entirely.
  fn claim_single_map_entry(
    &mut self,
    entry: Option<(usize, Value, Value)>,
    entry_optional: bool,
  ) -> bool {
    if let Some((entry_index, key, value)) = entry {
      self.claim_single_map_key(entry_index);
      let _ = write!(self.state.data_location, "/{:?}", key);
      self.object_value = Some(value);
      true
    } else {
      if entry_optional {
        self.state.occurrence = None;
        self.state.advance_to_next_entry = true;
      }
      false
    }
  }

  fn claim_single_map_key(&mut self, entry_index: usize) {
    let generic_context = self.current_generic_evaluation_context();
    let inserted = self.claimed_map_entries.insert(entry_index);
    debug_assert!(inserted);
    self.single_entry_claims.push(SingleMapEntryClaim {
      entry_index,
      entry: None,
      generic_context,
    });
    self.active_single_entry_claim = Some(self.single_entry_claims.len() - 1);
  }

  fn remove_single_map_entry_claim(&mut self, claim_position: usize) {
    let claim = self.single_entry_claims.remove(claim_position);
    self.claimed_map_entries.remove(&claim.entry_index);
  }

  fn member_key_has_cut(entry: &ValueMemberKeyEntry<'a>) -> bool {
    matches!(
      entry.member_key.as_ref(),
      Some(MemberKey::Bareword { .. } | MemberKey::Value { .. })
        | Some(MemberKey::Type1 { is_cut: true, .. })
    )
  }

  fn current_generic_evaluation_context(&self) -> Option<GenericEvaluationContext<'a>> {
    let rule_name = self.state.eval_generic_rule?;
    let rule = self
      .state
      .generic_rules
      .iter()
      .find(|rule| rule.name == rule_name)?;
    let current_args_start = rule.args.len().checked_sub(rule.params.len())?;

    Some(GenericEvaluationContext {
      rule_name,
      args: rule.args[current_args_start..].to_vec(),
    })
  }

  fn probe_single_pair<T: std::fmt::Debug + 'static>(
    &self,
    entry: &ValueMemberKeyEntry<'a>,
    generic_context: Option<&GenericEvaluationContext<'a>>,
    key: Value,
    value: Value,
  ) -> std::result::Result<(bool, Option<&'static str>), Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let mut candidate = self.new_with_recursion_state(Value::Map(vec![(key, value)]));
    candidate.state.eval_generic_rule = generic_context.map(|context| context.rule_name);
    if let Some(context) = generic_context {
      if let Some(rule) = candidate
        .state
        .generic_rules
        .iter_mut()
        .find(|rule| rule.name == context.rule_name)
      {
        rule.args = context.args.clone();
      }
    }
    candidate.state.is_multi_type_choice = self.state.is_multi_type_choice;
    candidate.state.is_multi_group_choice = self.state.is_multi_group_choice;
    candidate.state.type_group_name_entry = self.state.type_group_name_entry;
    // The candidate inherits the recursion guard, so it validates at the
    // map's own location; at the root location an ancestor's guard would
    // accept nested values without validating them.
    candidate.state.data_location = self.state.data_location.clone();
    candidate.probing_single_entry_assignment = true;

    // A pair assigned to this member must satisfy it. Do not let an optional
    // occurrence turn a failed key match into a successful absence.
    let mut required_entry = entry.clone();
    required_entry.occur = None;
    match choice_member_key_for_depth(
      &candidate.state,
      &required_entry,
      map_key_depth(&candidate.cbor),
    ) {
      Some((key_type, alternatives, is_cut)) => {
        candidate.visit_choice_key_entry::<T>(&required_entry, key_type, &alternatives, is_cut)?
      }
      None => candidate.visit_value_member_key_entry(&required_entry)?,
    }

    let matched = candidate.errors.is_empty() && candidate.claimed_map_entries.contains(&0);
    let incomplete = (!matched)
      .then(|| {
        first_map_unwrap_limit(&candidate.errors)
          .or_else(|| candidate.map_pair_limits.get(&0).copied())
          .or(candidate.omitted_map_limit)
      })
      .flatten();
    Ok((matched, incomplete))
  }

  /// Finds an augmenting path in the member-to-map-pair compatibility graph.
  ///
  /// This is the DFS form of maximum bipartite matching, often called Kuhn's
  /// algorithm:
  /// <https://cp-algorithms.com/graph/kuhn_maximum_bipartite_matching.html>
  fn augment_single_entry_assignment(
    claim_slot: usize,
    compatibility: &[Vec<bool>],
    visited_entries: &mut [bool],
    entry_owners: &mut [Option<usize>],
  ) -> bool {
    for entry_slot in 0..compatibility[claim_slot].len() {
      if !compatibility[claim_slot][entry_slot] || visited_entries[entry_slot] {
        continue;
      }
      visited_entries[entry_slot] = true;

      if entry_owners[entry_slot].is_none_or(|owner| {
        Self::augment_single_entry_assignment(owner, compatibility, visited_entries, entry_owners)
      }) {
        entry_owners[entry_slot] = Some(claim_slot);
        return true;
      }
    }

    false
  }

  /// Reassign the direct single-entry claims after the current member's
  /// initially selected pair fails value validation. Pair compatibility is
  /// evaluated from complete member schemas, and a new allocation is
  /// committed only when every participating claim has a distinct pair.
  fn try_reassign_failed_single_entries<T: std::fmt::Debug + 'static>(
    &mut self,
    current_claim_position: usize,
    current_entry: &ValueMemberKeyEntry<'a>,
    current_generic_context: Option<GenericEvaluationContext<'a>>,
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let entries = match &self.cbor {
      Value::Map(entries) => entries.clone(),
      _ => return Ok(false),
    };

    let mut claim_positions = Vec::new();
    let mut claim_entries = Vec::new();
    let mut claim_generic_contexts = Vec::new();
    let mut entry_indices = Vec::new();
    for (claim_position, claim) in self.single_entry_claims.iter().enumerate() {
      // A claim recorded by a cut member stays committed to its pair.
      let entry = if claim_position == current_claim_position {
        current_entry.clone()
      } else if let Some(entry) = claim.entry.as_ref().and_then(Self::movable_claim_entry) {
        entry
      } else {
        continue;
      };

      if entries.get(claim.entry_index).is_none() || entry_indices.contains(&claim.entry_index) {
        return Ok(false);
      }
      claim_positions.push(claim_position);
      claim_entries.push(entry);
      claim_generic_contexts.push(if claim_position == current_claim_position {
        current_generic_context.clone()
      } else {
        claim.generic_context.clone()
      });
      entry_indices.push(claim.entry_index);
    }

    if !claim_positions.contains(&current_claim_position) || claim_positions.len() < 2 {
      return Ok(false);
    }

    let mut compatibility = vec![vec![false; entry_indices.len()]; claim_positions.len()];
    let mut incomplete = None;
    for (claim_slot, entry) in claim_entries.iter().enumerate() {
      for (entry_slot, entry_index) in entry_indices.iter().enumerate() {
        let (key, value) = entries[*entry_index].clone();
        let (matched, limit) = self.probe_single_pair::<T>(
          entry,
          claim_generic_contexts[claim_slot].as_ref(),
          key,
          value,
        )?;
        compatibility[claim_slot][entry_slot] = matched;
        incomplete = incomplete.or(limit);
      }
    }

    let mut entry_owners = vec![None; entry_indices.len()];
    for claim_slot in 0..claim_positions.len() {
      let mut visited_entries = vec![false; entry_indices.len()];
      if !Self::augment_single_entry_assignment(
        claim_slot,
        &compatibility,
        &mut visited_entries,
        &mut entry_owners,
      ) {
        self.omitted_map_limit = self.omitted_map_limit.or(incomplete);
        return Ok(false);
      }
    }

    let mut assigned_entry_slots = vec![None; claim_positions.len()];
    for (entry_slot, claim_slot) in entry_owners.into_iter().enumerate() {
      if let Some(claim_slot) = claim_slot {
        assigned_entry_slots[claim_slot] = Some(entry_slot);
      }
    }

    for (claim_slot, claim_position) in claim_positions.into_iter().enumerate() {
      let entry_slot = match assigned_entry_slots[claim_slot] {
        Some(entry_slot) => entry_slot,
        None => return Ok(false),
      };
      let entry_index = entry_indices[entry_slot];
      let claim = &mut self.single_entry_claims[claim_position];
      claim.entry_index = entry_index;
      claim.entry = Self::movable_claim_entry(&claim_entries[claim_slot]);
      claim.generic_context = claim_generic_contexts[claim_slot].clone();
    }

    Ok(true)
  }

  /// The entry a reassigned claim keeps for later retries. A cut member's
  /// pair stays committed once assigned, as it does when the member matches
  /// directly.
  fn movable_claim_entry(entry: &ValueMemberKeyEntry<'a>) -> Option<ValueMemberKeyEntry<'a>> {
    (!matches!(
      entry.member_key,
      Some(MemberKey::Type1 { is_cut: true, .. })
    ))
    .then(|| entry.clone())
  }

  fn is_unconsumed_map_entry(entry_index: usize, claimed_entries: &BTreeSet<usize>) -> bool {
    !claimed_entries.contains(&entry_index)
  }

  fn find_unconsumed_map_entry<'m>(
    entries: &'m [(Value, Value)],
    claimed_entries: &BTreeSet<usize>,
    predicate: impl Fn(&Value) -> bool,
  ) -> Option<(usize, &'m (Value, Value))> {
    entries.iter().enumerate().find(|(entry_index, (key, _))| {
      predicate(key) && Self::is_unconsumed_map_entry(*entry_index, claimed_entries)
    })
  }

  fn find_single_map_entry_matching(
    &self,
    entries: &[(Value, Value)],
    predicate: impl Fn(&Value) -> bool,
  ) -> Option<(usize, Value, Value)> {
    // Map-entry lookup is meaningful only while visiting a member key. An
    // ordinary map value cannot match a primitive type by exposing a key in
    // that primitive's domain (RFC 8610 Appendix C).
    if !self.state.is_member_key {
      return None;
    }

    Self::find_unconsumed_map_entry(entries, &self.claimed_map_entries, predicate)
      .map(|(entry_index, (key, value))| (entry_index, key.clone(), value.clone()))
  }

  fn collect_unconsumed_map_entries_matching(
    entries: &[(Value, Value)],
    claimed_entries: &BTreeSet<usize>,
    predicate: impl Fn(&Value) -> bool,
  ) -> Vec<usize> {
    entries
      .iter()
      .enumerate()
      .filter_map(|(entry_index, (key, _))| {
        (predicate(key) && Self::is_unconsumed_map_entry(entry_index, claimed_entries))
          .then_some(entry_index)
      })
      .collect()
  }

  /// Match a member whose key type is a choice against complete map pairs.
  /// Different keys may satisfy different alternatives, and a pair is claimed
  /// only when its value also validates, leaving other pairs to later
  /// members. Occurrence bounds count pairs across all alternatives. Without
  /// its own indicator, a member repeats with its enclosing group reference.
  fn visit_choice_key_entry<T: std::fmt::Debug + 'static>(
    &mut self,
    entry: &ValueMemberKeyEntry<'a>,
    key_type: &Type1<'a>,
    alternatives: &[Type1<'a>],
    is_cut: bool,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let Value::Map(entries) = self.cbor.clone() else {
      return Ok(());
    };
    let (occurrence, min, max) = choice_member_occurrence(entry, self.state.occurrence);
    let single = max == Some(1);
    let mut count = 0;
    let mut cut_committed = false;
    let mut value_errors = Vec::new();
    let mut fallback = None;
    let mut incomplete_attempt = None;
    for (index, (key, value)) in entries.iter().enumerate() {
      if max.is_some_and(|max| count >= max) {
        break;
      }
      if !Self::is_unconsumed_map_entry(index, &self.claimed_map_entries) {
        continue;
      }
      let (matched, incomplete) = self.probe_choice_key::<T>(key, alternatives)?;
      if let Some(reason) = incomplete {
        incomplete_attempt = incomplete_attempt.or(Some(reason));
        self.map_pair_limits.entry(index).or_insert(reason);
      }
      if !matched {
        continue;
      }
      let errors = self.map_value_errors::<T>(&entry.entry_type, key, value)?;
      if errors.is_empty() || is_cut {
        // A cut commits a matching key to this member, so its failing value
        // rejects the map rather than falling through (RFC 8610 §3.5.4).
        count += usize::from(errors.is_empty());
        cut_committed |= is_cut;
        self.claim_choice_key_pair(index, entry, single, is_cut);
        self.errors.extend(errors);
      } else {
        fallback.get_or_insert(index);
        incomplete_attempt = incomplete_attempt.or_else(|| first_map_unwrap_limit(&errors));
        self.defer_map_pair_limit(index, &errors);
        value_errors = errors;
      }
    }

    if count == 0
      && single
      && !cut_committed
      && self.retry_choice_key_entry::<T>(entry, &entries, alternatives, fallback, min > 0)?
    {
      count += 1;
    }
    if count < min {
      self.report_missing_choice_key(key_type, value_errors, incomplete_attempt);
    }
    if occurrence.is_some() {
      self.state.occurrence = None;
    }
    Ok(())
  }

  fn report_missing_choice_key(
    &mut self,
    key_type: &Type1<'a>,
    value_errors: Vec<ValidationError>,
    incomplete: Option<&'static str>,
  ) {
    if let Some(reason) = incomplete.filter(|_| first_map_unwrap_limit(&value_errors).is_none()) {
      self.add_error(reason.into());
    }
    if value_errors.is_empty() {
      self.add_error(format!("map requires entry key of type {}", key_type));
    } else {
      self.errors.extend(value_errors);
    }
  }

  /// Retry a single-occurrence member that matched no pair through the
  /// one-to-one reassignment. An optional member retries only when a pair it
  /// could take is held elsewhere or failed its value.
  fn retry_choice_key_entry<T: std::fmt::Debug + 'static>(
    &mut self,
    entry: &ValueMemberKeyEntry<'a>,
    entries: &[(Value, Value)],
    alternatives: &[Type1<'a>],
    fallback: Option<usize>,
    required: bool,
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if !required && fallback.is_none() && !self.choice_key_held::<T>(entries, alternatives)? {
      return Ok(false);
    }
    // Prefer the key-matching pair whose value failed; otherwise seed the
    // reassignment with any unclaimed pair, so the one-to-one allocator can
    // hand an earlier member a replacement.
    let mut candidates: Vec<usize> = fallback.into_iter().collect();
    candidates.extend(
      (0..entries.len())
        .filter(|index| Self::is_unconsumed_map_entry(*index, &self.claimed_map_entries)),
    );
    for index in candidates {
      if self.reassign_choice_key_pair::<T>(index, entry)? {
        return Ok(true);
      }
    }
    Ok(false)
  }

  /// Whether another member holds a pair whose key this member's
  /// alternatives match, so an optional member that matched nothing may
  /// still win it through reassignment.
  fn choice_key_held<T: std::fmt::Debug + 'static>(
    &self,
    entries: &[(Value, Value)],
    alternatives: &[Type1<'a>],
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    for (index, (key, _)) in entries.iter().enumerate() {
      if !Self::is_unconsumed_map_entry(index, &self.claimed_map_entries)
        && self.probe_choice_key::<T>(key, alternatives)?.0
      {
        return Ok(true);
      }
    }
    Ok(false)
  }

  /// Single-occurrence claims join the one-to-one pair assignment so an
  /// earlier member can give up a pair that a later member needs.
  fn claim_choice_key_pair(
    &mut self,
    index: usize,
    entry: &ValueMemberKeyEntry<'a>,
    single: bool,
    is_cut: bool,
  ) {
    if !single {
      self.claimed_map_entries.insert(index);
      return;
    }
    self.claim_single_map_key(index);
    self.active_single_entry_claim = None;
    // A cut commits the pair to this member; a claim without an entry stays
    // out of the one-to-one reassignment pool.
    if is_cut {
      return;
    }
    if let Some(claim) = self.single_entry_claims.last_mut() {
      claim.entry = Some(entry.clone());
    }
  }

  /// Try to satisfy a single-occurrence member whose only matching keys are
  /// held by other members, by reassigning the direct claims one-to-one.
  fn reassign_choice_key_pair<T: std::fmt::Debug + 'static>(
    &mut self,
    index: usize,
    entry: &ValueMemberKeyEntry<'a>,
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if self.probing_single_entry_assignment {
      return Ok(false);
    }
    self.claim_single_map_key(index);
    self.active_single_entry_claim = None;
    let position = self.single_entry_claims.len() - 1;
    let generic_context = self.current_generic_evaluation_context();
    if self.try_reassign_failed_single_entries::<T>(position, entry, generic_context)? {
      return Ok(true);
    }
    self.remove_single_map_entry_claim(position);
    Ok(false)
  }

  /// Claim the pair whose key is the literal `value` and return a missing
  /// key error unless the member is optional or under `.ne`/`.default`.
  fn lookup_literal_map_key<T: std::fmt::Debug + 'static>(
    &mut self,
    entries: &[(Value, Value)],
    value: &token::Value<'a>,
  ) -> std::result::Result<Option<String>, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let key = token_value_into_cbor_value(value.clone());
    if let Some((entry_index, _, v)) = self.find_or_release_map_entry::<T>(entries, &key)? {
      self.claim_single_map_key(entry_index);
      self.object_value = Some(v);
      self.state.data_location.push_str(&format!("/{}", value));
      return Ok(None);
    }
    if let Some(Occur::Optional { .. } | Occur::ZeroOrMore { .. }) = self.state.occurrence.take() {
      self.state.advance_to_next_entry = true;
      return Ok(None);
    }
    if let Some(ControlOperator::NE | ControlOperator::DEFAULT) = &self.state.ctrl {
      return Ok(None);
    }
    Ok(Some(format!("object missing key: {}", value)))
  }

  /// Find the unclaimed pair with a fixed key. When a movable claim holds
  /// it, first try to move the movable claims onto other pairs.
  fn find_or_release_map_entry<T: std::fmt::Debug + 'static>(
    &mut self,
    entries: &[(Value, Value)],
    key: &Value,
  ) -> std::result::Result<Option<(usize, Value, Value)>, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let found = self.find_single_map_entry_matching(entries, |candidate| candidate == key);
    if found.is_some() || !self.state.is_member_key || self.probing_single_entry_assignment {
      return Ok(found);
    }
    let Some(index) = entries.iter().position(|(candidate, _)| candidate == key) else {
      return Ok(None);
    };
    if !self.release_single_map_entry::<T>(index)? {
      return Ok(None);
    }
    Ok(self.find_single_map_entry_matching(entries, |candidate| candidate == key))
  }

  /// Move every movable single-entry claim one-to-one onto the pairs other
  /// than `released`, so a fixed member can take it. Only claims recorded
  /// with a member that has no cut take part; committed claims keep their
  /// pairs.
  fn release_single_map_entry<T: std::fmt::Debug + 'static>(
    &mut self,
    released: usize,
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let Value::Map(entries) = &self.cbor else {
      return Ok(false);
    };
    let movable: Vec<usize> = (0..self.single_entry_claims.len())
      .filter(|position| {
        self.single_entry_claims[*position]
          .entry
          .as_ref()
          .and_then(Self::movable_claim_entry)
          .is_some()
      })
      .collect();
    if !movable
      .iter()
      .any(|position| self.single_entry_claims[*position].entry_index == released)
    {
      return Ok(false);
    }
    if self.repeating_map_group && !self.charge_map_reassignment(entries.len()) {
      self.omitted_map_limit = self
        .omitted_map_limit
        .or(Some(self.map_group_limit_reason()));
      return Ok(false);
    }
    let held: BTreeSet<usize> = movable
      .iter()
      .map(|position| self.single_entry_claims[*position].entry_index)
      .collect();
    let candidates: Vec<usize> = (0..entries.len())
      .filter(|index| {
        *index != released
          && (held.contains(index)
            || Self::is_unconsumed_map_entry(*index, &self.claimed_map_entries))
      })
      .collect();
    let mut compatibility = vec![vec![false; candidates.len()]; movable.len()];
    let mut incomplete = None;
    for (claim_slot, position) in movable.iter().enumerate() {
      let claim = &self.single_entry_claims[*position];
      let Some(entry) = claim.entry.clone() else {
        continue;
      };
      for (entry_slot, index) in candidates.iter().enumerate() {
        let (key, value) = entries[*index].clone();
        let (matched, limit) =
          self.probe_single_pair::<T>(&entry, claim.generic_context.as_ref(), key, value)?;
        compatibility[claim_slot][entry_slot] = matched;
        incomplete = incomplete.or(limit);
      }
    }
    let mut entry_owners = vec![None; candidates.len()];
    for claim_slot in 0..movable.len() {
      let mut visited_entries = vec![false; candidates.len()];
      if !Self::augment_single_entry_assignment(
        claim_slot,
        &compatibility,
        &mut visited_entries,
        &mut entry_owners,
      ) {
        self.omitted_map_limit = self.omitted_map_limit.or(incomplete);
        return Ok(false);
      }
    }
    for index in held {
      self.claimed_map_entries.remove(&index);
    }
    for (entry_slot, owner) in entry_owners.into_iter().enumerate() {
      if let Some(claim_slot) = owner {
        self.single_entry_claims[movable[claim_slot]].entry_index = candidates[entry_slot];
        self.claimed_map_entries.insert(candidates[entry_slot]);
      }
    }
    Ok(true)
  }

  fn probe_choice_key<T: std::fmt::Debug + 'static>(
    &self,
    key: &Value,
    alternatives: &[Type1<'a>],
  ) -> std::result::Result<(bool, Option<&'static str>), Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let mut incomplete = None;
    for alternative in alternatives {
      if !key_domain_admits(&self.state, alternative, key) {
        continue;
      }
      let mut probe = self.new_with_recursion_state(key.clone());
      probe.state.data_location = key_probe_location(&self.state.data_location, key);
      probe.visit_type1(alternative)?;
      if probe.errors.is_empty() {
        return Ok((true, None));
      }
      incomplete = incomplete.or_else(|| first_map_unwrap_limit(&probe.errors));
    }
    Ok((false, incomplete))
  }

  fn map_value_errors<T: std::fmt::Debug + 'static>(
    &self,
    entry_type: &Type<'a>,
    key: &Value,
    value: &Value,
  ) -> std::result::Result<Vec<ValidationError>, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let mut cv = self.new_with_recursion_state(value.clone());
    cv.state.is_multi_type_choice = self.state.is_multi_type_choice;
    cv.state.is_multi_group_choice = self.state.is_multi_group_choice;
    cv.state.type_group_name_entry = self.state.type_group_name_entry;
    cv.state.data_location = format!("{}/{:?}", self.state.data_location, key);
    cv.visit_type(entry_type)?;
    Ok(cv.errors)
  }

  fn validate_member_candidate_values<T: std::fmt::Debug + 'static>(
    &mut self,
    entry: &ValueMemberKeyEntry<'a>,
    candidates: MapEntryCandidates,
    current_location: String,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let (_, min, max) = choice_member_occurrence(entry, self.state.occurrence);
    if max != Some(1) {
      return self.validate_repeating_member_values::<T>(
        entry,
        candidates,
        current_location,
        (min, max),
      );
    }
    self.state.occurrence = None;
    let is_cut = Self::member_key_has_cut(entry);
    let mut value_errors = Vec::new();
    let mut incomplete = candidates.incomplete;
    for index in candidates.indices {
      let Value::Map(entries) = &self.cbor else {
        return Ok(());
      };
      let (key, value) = &entries[index];
      let errors = self.map_value_errors::<T>(&entry.entry_type, key, value)?;
      if errors.is_empty() || is_cut {
        self.claim_choice_key_pair(index, entry, true, is_cut);
        self.errors.extend(errors);
        return Ok(());
      }
      incomplete = incomplete.or_else(|| first_map_unwrap_limit(&errors));
      self.defer_map_pair_limit(index, &errors);
      if value_errors.is_empty() {
        value_errors = errors;
      }
    }
    if candidates.retry_assignment && self.retry_map_candidate_assignment::<T>(entry)? {
      return Ok(());
    }
    if min != 0 {
      if let Some(reason) = incomplete.filter(|_| first_map_unwrap_limit(&value_errors).is_none()) {
        self.add_error(reason.into());
      }
      if value_errors.is_empty() {
        self.add_error(format!("map requires entry matching {}", entry.entry_type));
      } else {
        self.errors.append(&mut value_errors);
      }
    }
    Ok(())
  }

  fn retry_map_candidate_assignment<T: std::fmt::Debug + 'static>(
    &mut self,
    entry: &ValueMemberKeyEntry<'a>,
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if self.probing_single_entry_assignment
      || Self::member_key_has_cut(entry)
      || !self.single_entry_claims.iter().any(|claim| {
        claim
          .entry
          .as_ref()
          .is_some_and(|entry| !Self::member_key_has_cut(entry))
      })
    {
      return Ok(false);
    }
    let Value::Map(entries) = &self.cbor else {
      return Ok(false);
    };
    let pairs = entries.len();
    for index in 0..pairs {
      if self.claimed_map_entries.contains(&index) {
        continue;
      }
      if self.repeating_map_group && !self.charge_map_reassignment(pairs) {
        self.omitted_map_limit = self
          .omitted_map_limit
          .or(Some(self.map_group_limit_reason()));
        return Ok(false);
      }
      if self.reassign_choice_key_pair::<T>(index, entry)? {
        return Ok(true);
      }
    }
    Ok(false)
  }

  fn defer_map_pair_limit(&mut self, index: usize, errors: &[ValidationError]) {
    if let Some(reason) = first_map_unwrap_limit(errors) {
      self.map_pair_limits.entry(index).or_insert(reason);
    }
  }

  fn validate_repeating_member_values<T: std::fmt::Debug + 'static>(
    &mut self,
    entry: &ValueMemberKeyEntry<'a>,
    candidates: MapEntryCandidates,
    current_location: String,
    (min, max): (usize, Option<usize>),
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let max_matches = max.unwrap_or(usize::MAX);
    let mut match_count = 0;
    let mut incomplete = candidates.incomplete;

    for entry_index in candidates.indices {
      if match_count == max_matches {
        break;
      }

      // Look the pair up lazily so candidate collection does not clone the
      // key and value of every matching entry.
      let candidate = match &self.cbor {
        Value::Map(entries) => entries.get(entry_index).map(|(key, value)| {
          let mut data_location = self.state.data_location.clone();
          // The child inherits the recursion guard, so advance to this
          // pair's value before resolving recursive table types (as JSON
          // does).
          let _ = write!(data_location, "/{:?}", key);
          (data_location, value.clone())
        }),
        _ => None,
      };

      let Some((data_location, value)) = candidate else {
        continue;
      };

      let mut cv = self.new_with_recursion_state(value);
      cv.state.is_multi_type_choice = self.state.is_multi_type_choice;
      cv.state.is_multi_group_choice = self.state.is_multi_group_choice;
      cv.state.data_location = data_location;
      cv.state.type_group_name_entry = self.state.type_group_name_entry;
      cv.validating_value = true;
      cv.visit_type(&entry.entry_type)?;

      self.state.data_location = current_location.clone();

      if cv.errors.is_empty() {
        self.claimed_map_entries.insert(entry_index);
        match_count += 1;
      } else if Self::member_key_has_cut(entry) {
        self.claimed_map_entries.insert(entry_index);
        self.errors.append(&mut cv.errors);
        break;
      } else {
        incomplete = incomplete.or_else(|| first_map_unwrap_limit(&cv.errors));
        self.defer_map_pair_limit(entry_index, &cv.errors);
      }
    }

    if match_count < min {
      if let Some(reason) = incomplete {
        self.add_error(reason.into());
      }
      let key = entry.member_key.as_ref().map(ToString::to_string);
      let key = key.as_deref().unwrap_or("member");
      self.add_error(format!("expected at least {min} entries matching {key}"));
    }
    self.state.occurrence = None;
    Ok(())
  }

  /// Find the first unconsumed map entry for a primitive identifier used as a
  /// non-repeating member key. The outer option indicates whether the
  /// identifier is one of the key domains handled by this fast path.
  fn find_single_map_entry(
    &self,
    entries: &[(Value, Value)],
    ident: &Identifier<'a>,
  ) -> Option<Option<(usize, Value, Value)>> {
    if !self.state.is_member_key {
      return None;
    }

    let entry = if is_ident_any_type(self.state.cddl, ident) {
      self.find_single_map_entry_matching(entries, |_| true)
    } else if is_ident_string_data_type(self.state.cddl, ident) {
      self.find_single_map_entry_matching(entries, |key| matches!(key, Value::Text(_)))
    } else if ident_numeric_kind(self.state.cddl, ident).is_some() {
      let cddl = self.state.cddl;
      self.find_single_map_entry_matching(entries, |key| {
        numeric_ident_matches_cbor_value(cddl, ident, key) || is_bignum_value(cddl, ident, key)
      })
    } else if is_ident_bool_data_type(self.state.cddl, ident) {
      self.find_single_map_entry_matching(entries, |key| matches!(key, Value::Bool(_)))
    } else if is_ident_null_data_type(self.state.cddl, ident) {
      self.find_single_map_entry_matching(entries, |key| matches!(key, Value::Null))
    } else if matches!(lookup_ident(ident.ident), Token::UNDEFINED) {
      self.find_single_map_entry_matching(entries, |key| matches!(key, Value::Simple(23)))
    } else if is_ident_byte_string_data_type(self.state.cddl, ident) {
      self.find_single_map_entry_matching(entries, |key| matches!(key, Value::Bytes(_)))
    } else if is_ident_bignum_data_type(self.state.cddl, ident) {
      let cddl = self.state.cddl;
      self.find_single_map_entry_matching(entries, |key| is_bignum_value(cddl, ident, key))
    } else {
      return None;
    };

    Some(entry)
  }

  fn new_child_validator(&self, cbor: Value) -> CBORValidator<'a> {
    #[cfg(all(feature = "additional-controls", target_arch = "wasm32"))]
    let mut cv = CBORValidator::new(self.state.cddl, cbor, self.state.enabled_features.clone());
    #[cfg(all(feature = "additional-controls", not(target_arch = "wasm32")))]
    let mut cv = CBORValidator::new(self.state.cddl, cbor, self.state.enabled_features);
    #[cfg(not(feature = "additional-controls"))]
    let mut cv = CBORValidator::new(self.state.cddl, cbor);
    cv.map_unwrap_budget = Arc::clone(&self.map_unwrap_budget);
    cv.complete_map_choices = self.complete_map_choices;
    cv
  }

  /// Create a validator copy that shares recursion and proof-cache state.
  fn new_with_recursion_state(&self, cbor: Value) -> CBORValidator<'a> {
    let mut cv = self.new_child_validator(cbor);
    cv.state.generic_rules = self.state.generic_rules.clone();
    cv.state.eval_generic_rule = self.state.eval_generic_rule;
    cv.state.visited_rules = self.state.visited_rules.clone();
    cv.numeric_probe_recursions = Arc::clone(&self.numeric_probe_recursions);
    cv.controller_domain_checks = Arc::clone(&self.controller_domain_checks);
    cv.numeric_controller_checks = Arc::clone(&self.numeric_controller_checks);
    cv.state.is_group_to_choice_enum = self.state.is_group_to_choice_enum;
    cv.numeric_context = self.numeric_context.clone();
    cv
  }

  fn validate_numeric_control<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &Type2<'a>,
    ctrl: ControlOperator,
    controller: &Type2<'a>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let previous = self.numeric_context.begin_evaluation();
    let result = self.evaluate_numeric_control(target, ctrl, controller);
    self.numeric_context.work = previous;
    result
  }

  fn evaluate_numeric_control<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &Type2<'a>,
    ctrl: ControlOperator,
    controller: &Type2<'a>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let ordering_value = if matches!(ctrl, ControlOperator::EQ | ControlOperator::NE) {
      None
    } else {
      Some(
        self
          .resolve_numeric_controller(controller)?
          .ok_or_else(|| {
            Error::from_validator(
              self,
              "numeric comparison controller must denote a singleton".to_string(),
            )
          })?,
      )
    };
    // Use the ordinary evaluator rather than classifying an alias by its
    // first primitive: choices, literals, inner controls and generics all
    // contribute to the target's complete value domain.
    if !self.probe_numeric_target::<T>(target)? {
      return Ok(());
    }

    if matches!(ctrl, ControlOperator::EQ | ControlOperator::NE) {
      let mut probe = self.new_with_recursion_state(self.cbor.clone());
      probe.numeric_target_checks = Arc::clone(&self.numeric_target_checks);
      probe.state.data_location = self.state.data_location.clone();
      if ctrl == ControlOperator::NE {
        probe.numeric_context.enter_negative(&self.state);
      }
      let matches = probe.probe_numeric_target::<T>(controller)?;
      if let Some(reason) = first_map_unwrap_limit(&probe.errors) {
        self.add_error(reason.into());
      } else if matches == (ctrl == ControlOperator::NE) {
        self.add_error(format!(
          "expected {} {}, got {:?}",
          ctrl, controller, self.cbor
        ));
      }
      return Ok(());
    }

    let value = ordering_value.expect("ordering controller is proved before target membership");
    let matches = match &self.cbor {
      Value::Integer(actual) => NumericValue::Integer(i128::from(*actual)).compare(ctrl, &value),
      Value::Float(actual) => NumericValue::Float(*actual).compare(ctrl, &value),
      _ => false,
    };
    if !matches {
      self.add_error(format!(
        "expected value {} {}, got {:?}",
        ctrl, value, self.cbor
      ));
    }
    Ok(())
  }

  fn resolve_numeric_controller<T: std::fmt::Debug + 'static>(
    &mut self,
    controller: &Type2<'a>,
  ) -> std::result::Result<Option<token::Value<'a>>, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    self
      .resolve_numeric_values::<T>(controller, false)
      .map(|values| values.and_then(|mut values| values.pop()))
  }

  fn resolve_numeric_values<T: std::fmt::Debug + 'static>(
    &mut self,
    controller: &Type2<'a>,
    all: bool,
  ) -> std::result::Result<Option<Vec<token::Value<'a>>>, Error<T>>
  where
    Error<T>: From<Error<std::io::Error>>,
  {
    let work = self.numeric_context.work.clone().unwrap_or_else(|| {
      std::sync::Arc::new(std::sync::atomic::AtomicUsize::new(
        MAX_NUMERIC_RESOLUTION_WORK,
      ))
    });
    let result =
      numeric_controller_result(&self.state, controller, all, |alternative, candidate| {
        let mut probe =
          self.new_with_recursion_state(token_value_into_cbor_value(candidate.clone()));
        probe.numeric_context = self.numeric_context.candidate();
        probe.state.is_group_to_choice_enum = false;
        probe.state.eval_generic_rule = None;
        probe
          .state
          .visited_rules
          .retain(|key| key.starts_with("#numeric-controller\u{0}"));
        probe.numeric_context.work = Some(work.clone());
        probe.state.data_location = self.state.data_location.clone();
        let marker = numeric_recursion_marker(
          &self.state,
          &self.numeric_context,
          "#numeric-controller",
          &(alternative, candidate),
        )
        .ok_or_else(|| {
          Error::from_validator(self, "numeric controller proof limit exceeded".to_string())
        })?;
        if !probe.state.visited_rules.insert(marker) {
          return Err(Error::from_validator(
            self,
            "recursive numeric controller proof".to_string(),
          ));
        }
        probe.probe_numeric_controller(alternative, candidate)
      });
    match result {
      Ok(value) => Ok(value),
      Err(NumericControllerError::Validation(error)) => Err(error),
      Err(NumericControllerError::Proof(failure)) => {
        Err(Error::from_validator(self, failure.message()))
      }
      Err(NumericControllerError::ResourceLimit) => Err(Error::from_validator(
        self,
        "numeric controller resolution limit exceeded".to_string(),
      )),
    }
  }

  fn probe_numeric_controller<T: std::fmt::Debug + 'static>(
    &mut self,
    alternative: &Type1<'a>,
    candidate: &token::Value<'a>,
  ) -> std::result::Result<bool, Error<T>>
  where
    Error<T>: From<Error<std::io::Error>>,
  {
    let key = ControllerDomainProbeKey {
      operand: ControllerOperandKey::from(&token_value_into_cbor_value(candidate.clone())),
      target: self
        .numeric_target_probe_key(&bound_type2(alternative))
        .identity,
    };
    if let Some(matches) = self
      .numeric_controller_checks
      .lock()
      .ok()
      .and_then(|checks| checks.get(&key).copied())
    {
      return Ok(matches);
    }
    let before = self
      .numeric_probe_recursions
      .lock()
      .ok()
      .map(|count| *count);
    self.visit_type1(alternative)?;
    if let Some(reason) = first_map_unwrap_limit(&self.errors) {
      return Err(Error::MapUnwrapLimit {
        reason,
        errors: std::mem::take(&mut self.errors),
      });
    }
    let matches = self.errors.is_empty();
    if before.is_some_and(|count| {
      count != usize::MAX
        && self
          .numeric_probe_recursions
          .lock()
          .is_ok_and(|after| *after == count)
    }) {
      if let Ok(mut checks) = self.numeric_controller_checks.lock() {
        checks.insert(key, matches);
      }
    }
    Ok(matches)
  }

  #[cfg(feature = "additional-controls")]
  fn visit_numeric_sum<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &Type2<'a>,
    controller: &Type2<'a>,
  ) -> std::result::Result<bool, Error<T>>
  where
    Error<T>: From<Error<std::io::Error>>,
  {
    let computed = constrained_controller(target, ControlOperator::PLUS, controller);
    let Some(values) = self.resolve_numeric_values::<T>(&computed, true)? else {
      return Err(Error::from_validator(
        self,
        "numeric arithmetic operands must denote finite numeric values".to_string(),
      ));
    };
    let previous = self.state.ctrl;
    self.state.ctrl = match previous {
      Some(ControlOperator::SIZE | ControlOperator::BITS) => previous,
      _ => Some(ControlOperator::PLUS),
    };
    let before = self.errors.len();
    let result: std::result::Result<(), Error<T>> = (|| {
      if values.is_empty() {
        self.add_error("computed numeric domain is empty".to_string());
      }
      for value in values {
        let current = self.errors.len();
        self.visit_value(&value)?;
        if self.errors.len() == current {
          self.errors.truncate(before);
          break;
        }
      }
      Ok(())
    })();
    self.state.ctrl = previous;
    result.map(|_| true)
  }

  #[cfg(feature = "additional-controls")]
  fn visit_addition_control<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &Type2<'a>,
    controller: &Type2<'a>,
  ) -> std::result::Result<(), Error<T>>
  where
    Error<T>: From<Error<std::io::Error>>,
  {
    if self.visit_numeric_sum::<T>(target, controller)? {
      return Ok(());
    }
    let values = plus_operation(self.state.cddl, target, controller)
      .map_err(|error| Error::from_validator(self, error))?;
    let previous = self.state.ctrl;
    self.state.ctrl = match previous {
      Some(ControlOperator::SIZE | ControlOperator::BITS) => previous,
      _ => Some(ControlOperator::PLUS),
    };
    let initial_errors = self.errors.len();
    for value in values {
      let before = self.errors.len();
      if let Err(error) = self.visit_type2(&value) {
        self.state.ctrl = previous;
        return Err(error);
      }
      if self.errors.len() == before {
        self.errors.truncate(initial_errors);
        break;
      }
    }
    self.state.ctrl = previous;
    Ok(())
  }

  fn visit_integer_range(&mut self, lower: i128, upper: i128, inclusive: bool) {
    let actual = match &self.cbor {
      Value::Integer(value) => Some(i128::from(*value)),
      Value::Bytes(value) => Some(value.len() as i128),
      Value::Text(value) if self.state.ctrl == Some(ControlOperator::SIZE) => {
        Some(value.len() as i128)
      }
      _ => None,
    };
    if !actual.is_some_and(|value| {
      lower <= value
        && if inclusive {
          value <= upper
        } else {
          value < upper
        }
    }) {
      self.add_error(format!(
        "expected integer or length to be in range {} <= value {} {}, got {:?}",
        lower,
        if inclusive { "<=" } else { "<" },
        upper,
        self.cbor
      ));
    }
  }

  fn visit_resolved_range<T: std::fmt::Debug + 'static>(
    &mut self,
    lower: &Type2<'a>,
    upper: &Type2<'a>,
    inclusive: bool,
  ) -> std::result::Result<(), Error<T>>
  where
    Error<T>: From<Error<std::io::Error>>,
  {
    let lower = numeric_literal(lower).or(self.resolve_numeric_controller::<T>(lower)?);
    let upper = numeric_literal(upper).or(self.resolve_numeric_controller::<T>(upper)?);
    let (Some(lower), Some(upper)) = (lower, upper) else {
      return Err(Error::from_validator(
        self,
        "range endpoints must denote numeric singletons".to_string(),
      ));
    };
    self.visit_range(
      &Type1::from(lower).type2,
      &Type1::from(upper).type2,
      inclusive,
    )
  }

  fn validate_array_items<T: std::fmt::Debug + 'static>(
    &mut self,
    token: &ArrayItemToken,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    // Arrays are matched against array-shaped types by the sequence matcher
    // (seq_match_group); reaching this point means an array value is being
    // validated against a non-array type
    if let Value::Array(_) = &self.cbor {
      // Member keys are annotation only in an array context
      if self.state.is_member_key {
        return Ok(());
      }

      self.add_error(format!("{}, got {:?}", token.error_msg(None), self.cbor));
    }

    Ok(())
  }

  /// Validate named type contributions from isolated checkpoints, committing
  /// the successful arm's state or deduplicating diagnostics if every arm fails.
  fn visit_named_type_choice<T: std::fmt::Debug + 'static>(
    &mut self,
    ident: &Identifier<'a>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let choices = instantiated_type_choices(&self.state, ident).map_err(|()| {
      Error::from_validator(self, "generic body expansion limit exceeded".to_string())
    })?;
    let previous = self.state.eval_generic_rule.take();
    let result = self.visit_closed_type_choices(&choices);
    self.state.eval_generic_rule = previous;
    result
  }

  fn visit_closed_type_choices<T: std::fmt::Debug + 'static>(
    &mut self,
    choices: &[std::borrow::Cow<'a, Type<'a>>],
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if choices.len() > 1 {
      self.state.is_multi_type_choice = true;

      if self.cbor.is_array() {
        self.state.is_multi_type_choice_type_rule_validating_array = true;
      }

      let alternatives: Vec<_> = choices
        .iter()
        .flat_map(|choice| choice.type_choices.iter())
        .collect();
      self.visit_isolated_alternatives::<T, _, _>(&alternatives, |candidate, choice| {
        candidate.visit_type_choice(choice)
      })?;
      return Ok(());
    }

    if let Some(choice) = choices.first() {
      if choice.type_choices.len() > 1 && self.cbor.is_array() {
        self.state.is_multi_type_choice_type_rule_validating_array = true;
      }

      return self.visit_type(choice);
    }

    Ok(())
  }

  fn resolve_generic_arguments<T: std::fmt::Debug + 'static>(
    &self,
    args: &GenericArgs<'a>,
  ) -> std::result::Result<Vec<Type1<'a>>, Error<T>> {
    resolved_generic_args(&self.state, args).map_err(|()| {
      Error::from_validator(
        self,
        "generic argument resolution limit exceeded".to_string(),
      )
    })
  }

  fn validate_generic_instantiation<T: std::fmt::Debug + 'static>(
    &mut self,
    ident: &Identifier<'a>,
    args: &GenericArgs<'a>,
    rule: &Rule<'a>,
    group_choice: bool,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let resolved_args = self.resolve_generic_arguments(args)?;
    let recursion_key = numeric_recursion_marker(
      &self.state,
      &self.numeric_context,
      "#generic",
      &(ident, &resolved_args),
    )
    .ok_or_else(|| {
      Error::from_validator(
        self,
        "generic instantiation depth limit exceeded".to_string(),
      )
    })?;
    let mut child = self.new_with_recursion_state(self.cbor.clone());
    child.numeric_target_checks = Arc::clone(&self.numeric_target_checks);
    child.controller_domains = self.controller_domains.clone();
    child.state.ctrl = self
      .state
      .ctrl
      .filter(|ctrl| !is_target_validating_context(Some(ctrl)));
    child.state.is_multi_group_choice = self.state.is_multi_group_choice;
    child.state.data_location = self.state.data_location.clone();
    if let Some(binding) = child
      .state
      .generic_rules
      .iter_mut()
      .find(|binding| binding.name == ident.ident)
    {
      binding.args = resolved_args;
    } else if let Some(params) = generic_params_from_rule(rule) {
      child.state.generic_rules.push(GenericRule {
        name: ident.ident,
        params,
        args: resolved_args,
      });
    }
    child.state.eval_generic_rule = Some(ident.ident);
    child.state.is_multi_type_choice = self.state.is_multi_type_choice;
    child.state.is_group_to_choice_enum = group_choice;
    if child.state.visited_rules.insert(recursion_key.clone()) {
      child.visit_rule(rule)?;
    } else {
      child.record_numeric_cycle(
        &recursion_key,
        format!("Recursive rule reference detected: {}", ident),
      )?;
    }
    self.errors.append(&mut child.errors);
    Ok(())
  }

  fn resolve_enclosing_numeric_control<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &Type2<'a>,
    ctrl: ControlOperator,
    controller: &Type2<'a>,
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if !matches!(
      self.state.ctrl,
      Some(ControlOperator::SIZE | ControlOperator::BITS)
    ) || !(numeric_comparison(ctrl)
      || matches!(ctrl, ControlOperator::AND | ControlOperator::WITHIN))
    {
      return Ok(false);
    }
    let Some(value) =
      self.resolve_numeric_controller(&constrained_controller(target, ctrl, controller))?
    else {
      return Ok(false);
    };
    self.visit_value(&value)?;
    Ok(true)
  }

  fn visit_map_group_with_occurrence<T: std::fmt::Debug + 'static, F>(
    &mut self,
    min: usize,
    max: Option<usize>,
    mut visit: F,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
    F: FnMut(&mut Self) -> visitor::Result<Error<T>>,
  {
    let prior_occurrence = self.state.occurrence;
    let prior_repetition = self.repeating_map_group;
    let mut matched = 0;
    while max.is_none_or(|max| matched < max) {
      if (prior_repetition || max != Some(1) || self.map_unwrap_choices.is_some())
        && !self.charge_map_unwrap_pass(matched < min)
      {
        return Ok(());
      }
      let checkpoint = self.clone();
      let prior_block = self.unwrap_block();
      // Repetition applies to the group as a whole, not its individual keys.
      self.state.occurrence = None;
      self.repeating_map_group = prior_repetition || max != Some(1);
      let result = visit(self);
      self.repeating_map_group = prior_repetition;
      self.state.occurrence = prior_occurrence;
      result?;
      if self.errors.len() > checkpoint.errors.len() {
        let errors = self.errors.split_off(checkpoint.errors.len());
        if matched < min {
          self.restore_map_checkpoint_with_limits(checkpoint);
          self.extend_unique_errors(errors);
        } else {
          self.rollback_optional_map_group(checkpoint, prior_block, &errors);
        }
        return Ok(());
      }
      if self.claimed_map_entries.len() == checkpoint.claimed_map_entries.len() {
        // A successful empty group can meet the remaining minimum without
        // re-visiting the same input.
        return Ok(());
      }
      matched += 1;
    }
    if matched < min {
      self.add_error(format!("expected at least {min} map group occurrences"));
    }
    Ok(())
  }

  fn planned_map_choice(&self, width: usize) -> Option<usize> {
    self
      .map_unwrap_choices
      .as_ref()?
      .lock()
      .expect("map unwrap choices lock")
      .select(width)
  }

  fn visit_map_unwrap<T: std::fmt::Debug + 'static>(
    &mut self,
    target: &MapUnwrap<'a>,
    occurrence: Option<&Occurrence<'a>>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let (min, max) = occurrence_bounds(occurrence.map(|o| o.occur));
    if let Some(search) = &self.map_unwrap_choices {
      search.lock().expect("map unwrap choices lock").saw_unwrap = true;
    }
    let claimed = self.claimed_map_entries.len();
    if min == 0 && (max == Some(0) || matches!(&self.cbor, Value::Map(map) if map.len() == claimed))
    {
      return Ok(());
    }
    let Some(group) = target.group.as_deref() else {
      if let Some(reason) = target.limit {
        self.record_unwrap_diagnostic(reason, min != 0);
      }
      return Ok(());
    };
    let marker = target.recursion_marker(&self.state, claimed);
    if self.state.visited_rules.contains(&marker) {
      if min != 0 {
        self.add_error("recursive map unwrap without consuming a map entry".into());
      }
      return Ok(());
    }
    if MapUnwrap::at_depth_limit(&self.state) {
      self.record_unwrap_diagnostic(MAP_UNWRAP_DEPTH_ERROR, min != 0);
      return Ok(());
    }
    if !self.charge_map_unwrap_work(1) {
      self.record_unwrap_diagnostic(MAP_UNWRAP_TRAVERSAL_ERROR, min != 0);
      return Ok(());
    }
    if let Some(reason) = target.limit {
      self.record_unwrap_diagnostic(reason, false);
    }
    let scope = MapUnwrap::enter(&mut self.state, marker);
    let result = if let (Some(occur), Some(member)) = (
      occurrence.filter(|_| max.is_none()),
      self.single_batchable_map_member(group, None),
    ) {
      let prior_occurrence = self.state.occurrence.take();
      let result = self.visit_repeating_map_member(member, Some(occur));
      self.state.occurrence = prior_occurrence;
      result
    } else {
      self.visit_repeatable_inline_map_group(group, min, max)
    };
    scope.restore(&mut self.state);
    result
  }

  fn charge_map_unwrap_work(&self, work: usize) -> bool {
    if let Some(search) = &self.map_unwrap_choices {
      return search
        .lock()
        .expect("map unwrap choices lock")
        .unwrap_diagnostics
        .charge(work);
    }
    self.map_group_work.as_ref().is_none_or(|budget| {
      budget
        .fetch_update(Ordering::Relaxed, Ordering::Relaxed, |remaining| {
          remaining.checked_sub(work)
        })
        .is_ok()
    })
  }

  fn map_group_limit_reason(&self) -> &'static str {
    if self.map_unwrap_choices.is_some() {
      MAP_UNWRAP_TRAVERSAL_ERROR
    } else {
      MAP_GROUP_TRAVERSAL_ERROR
    }
  }

  fn charge_map_unwrap_pass(&mut self, required: bool) -> bool {
    let Value::Map(pairs) = &self.cbor else {
      return true;
    };
    // An attempt can copy or scan the entire physical map, including held pairs.
    if self.charge_map_unwrap_work(pairs.len().max(1)) {
      return true;
    }
    self.record_unwrap_diagnostic(self.map_group_limit_reason(), required);
    false
  }

  fn charge_map_reassignment(&self, pairs: usize) -> bool {
    // Include a map copy and the augmenting-path search over the claim graph.
    let claims = self.single_entry_claims.len().saturating_add(1);
    self.charge_map_unwrap_work(pairs.saturating_add(claims.saturating_pow(3)))
  }

  fn record_unwrap_diagnostic(&mut self, reason: &'static str, blocking: bool) {
    if let Some(search) = &self.map_unwrap_choices {
      search
        .lock()
        .expect("map unwrap choices lock")
        .unwrap_diagnostics
        .record(reason, blocking);
    } else if !blocking {
      self.omitted_map_limit = self.omitted_map_limit.or(Some(reason));
    }
    if blocking {
      self.add_error(reason.into());
    }
  }

  fn unwrap_block(&self) -> Option<&'static str> {
    self
      .map_unwrap_choices
      .as_ref()?
      .lock()
      .expect("map unwrap choices lock")
      .unwrap_diagnostics
      .blocked
  }

  fn rollback_optional_map_group(
    &mut self,
    checkpoint: Self,
    prior_block: Option<&'static str>,
    errors: &[ValidationError],
  ) {
    self.omitted_map_limit = self
      .omitted_map_limit
      .or_else(|| first_map_unwrap_limit(errors));
    self.restore_map_checkpoint_with_limits(checkpoint);
    if let Some(search) = &self.map_unwrap_choices {
      search
        .lock()
        .expect("map unwrap choices lock")
        .unwrap_diagnostics
        .omit_optional_attempt(prior_block);
    }
  }

  fn restore_map_checkpoint_with_limits(&mut self, mut checkpoint: Self) {
    checkpoint
      .map_pair_limits
      .extend(std::mem::take(&mut self.map_pair_limits));
    checkpoint.omitted_map_limit = checkpoint.omitted_map_limit.or(self.omitted_map_limit);
    *self = checkpoint;
  }

  fn visit_closed_group_entry<T: std::fmt::Debug + 'static>(
    &mut self,
    entry: &GroupEntry<'a>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if let (GroupEntry::ValueMemberKey { ge, .. }, Value::Map(_)) = (entry, &self.cbor) {
      match MapUnwrap::from_entry(&self.state, ge, &self.map_unwrap_budget.work) {
        Ok(Some(target)) => return self.visit_map_unwrap(&target, ge.occur.as_ref()),
        Ok(None) => {}
        Err(reason) => {
          self.add_error(reason.into());
          return Ok(());
        }
      }
      if let Some((key_type, alternatives, is_cut)) =
        choice_member_key_for_depth(&self.state, ge, map_key_depth(&self.cbor))
      {
        return self.visit_choice_key_entry::<T>(ge, key_type, &alternatives, is_cut);
      }
      if self.repeating_map_group
        && matches!(
          ge.as_ref(),
          ValueMemberKeyEntry {
            occur: None,
            member_key: Some(MemberKey::Type1 { is_cut: false, .. }),
            ..
          }
        )
      {
        return self.visit_one_complete_map_pair(ge);
      }
    }
    if let GroupEntry::TypeGroupname { ge, .. } = entry {
      if matches!(self.cbor, Value::Map(_)) {
        if self.repeating_named_map_member(ge).is_some() {
          return self.visit_type_groupname_entry(ge);
        }
        if let Some((min, max)) = repeated_named_unwrap_bounds(&self.state, entry)
          .or_else(|| self.optional_named_map_group_bounds(ge))
        {
          let mut once = ge.clone();
          once.occur = None;
          return self.visit_map_group_with_occurrence(min, max, |validator| {
            validator.visit_type_groupname_entry(&once)
          });
        }
      }
      if ge.occur.is_some()
        && occurrence_bounds(ge.occur.as_ref().map(|o| o.occur)).0 == 0
        && matches!(self.cbor, Value::Map(_))
      {
        let checkpoint = self.clone();
        let prior_block = self.unwrap_block();
        walk_group_entry(self, entry)?;
        if self.errors.len() > checkpoint.errors.len() {
          let errors = self.errors.split_off(checkpoint.errors.len());
          self.rollback_optional_map_group(checkpoint, prior_block, &errors);
        } else {
          self.state.occurrence = checkpoint.state.occurrence;
        }
        return Ok(());
      }
      let prior_occurrence = self.state.occurrence;
      let error_count = self.errors.len();
      walk_group_entry(self, entry)?;
      if ge.occur.is_some() && self.errors.len() == error_count {
        self.state.occurrence = prior_occurrence;
      }
      return Ok(());
    }
    walk_group_entry(self, entry)
  }

  fn optional_named_map_group_bounds(
    &self,
    entry: &TypeGroupnameEntry<'a>,
  ) -> Option<(usize, Option<usize>)> {
    let bounds = occurrence_bounds(Some(entry.occur.as_ref()?.occur));
    (bounds.0 == 0
      && matches!(
        rule_from_ident(self.state.cddl, &entry.name),
        Some(Rule::Group { .. })
      ))
    .then_some(bounds)
  }

  fn repeating_named_map_member(
    &self,
    entry: &TypeGroupnameEntry<'a>,
  ) -> Option<&'a GroupEntry<'a>> {
    let occur = entry.occur.as_ref()?;
    let (min, max) = occurrence_bounds(Some(occur.occur));
    if !matches!(self.cbor, Value::Map(_))
      || min != 0
      || max.is_some()
      || !group_choice_alternates_from_ident(self.state.cddl, &entry.name).is_empty()
    {
      return None;
    }
    let Rule::Group { rule, .. } = rule_from_ident(self.state.cddl, &entry.name)? else {
      return None;
    };
    let params = rule.generic_params.as_ref();
    match &rule.entry {
      GroupEntry::InlineGroup {
        occur: None, group, ..
      } => self.single_batchable_map_member(group, params),
      member => self
        .is_batchable_map_member(member, params)
        .then_some(member),
    }
  }

  fn single_batchable_map_member<'g>(
    &self,
    group: &'g Group<'a>,
    params: Option<&GenericParams<'a>>,
  ) -> Option<&'g GroupEntry<'a>> {
    let [choice] = group.group_choices.as_slice() else {
      return None;
    };
    let [(entry, _)] = choice.group_entries.as_slice() else {
      return None;
    };
    self.is_batchable_map_member(entry, params).then_some(entry)
  }

  fn map_row_domain(&self, item: &Type1<'a>) -> Option<MapRowDomain> {
    let Type2::Typename {
      ident,
      generic_args: None,
      ..
    } = &item.type2
    else {
      return None;
    };
    if item.operator.is_some()
      || ident.socket.is_some()
      || evaluation_rule_from_ident(&self.state, ident).is_some()
      || !type_choice_types_from_ident(self.state.cddl, ident).is_empty()
    {
      return None;
    }
    MapRowDomain::from_token(lookup_ident(ident.ident))
  }

  fn visit_repeatable_inline_map_group<T: std::fmt::Debug + 'static>(
    &mut self,
    group: &Group<'a>,
    min: usize,
    max: Option<usize>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if max.is_none() && self.try_batch_disjoint_map_rows::<T>(group, min)? {
      return Ok(());
    }
    self.visit_map_group_with_occurrence(min, max, |validator| validator.visit_group(group))
  }

  // Prove whole-map coverage for disjoint rows; otherwise retain the
  // transactional assignment and its diagnostics.
  fn try_batch_disjoint_map_rows<T: std::fmt::Debug + 'static>(
    &mut self,
    group: &Group<'a>,
    min: usize,
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if self.repeating_map_group
      || !self.claimed_map_entries.is_empty()
      || self.state.eval_generic_rule.is_some()
    {
      return Ok(false);
    }
    let ([choice], Value::Map(pairs)) = (group.group_choices.as_slice(), &self.cbor) else {
      return Ok(false);
    };
    let width = choice.group_entries.len();
    if width < 2 || !pairs.len().is_multiple_of(width) {
      return Ok(false);
    }
    let count = pairs.len() / width;
    if count < min.max(1) {
      return Ok(false);
    }
    let mut domains = HashMap::new();
    for (entry, _) in &choice.group_entries {
      let Some((domain, key, value)) = self.disjoint_map_row_member(entry) else {
        return Ok(false);
      };
      if domains.keys().any(|other| domain.overlaps(*other)) {
        return Ok(false);
      }
      domains.insert(domain, (key, value, 0));
    }
    if !self.charge_map_unwrap_work(pairs.len().saturating_mul(2)) {
      return Ok(false);
    }
    let all_integers = domains.contains_key(&MapRowDomain::Integer);
    for (key, value) in pairs {
      let Some((key_type, value_type, matches)) =
        MapRowDomain::from_value(key, all_integers).and_then(|domain| domains.get_mut(&domain))
      else {
        return Ok(false);
      };
      *matches += 1;
      if *matches > count
        || !self
          .probe_choice_key::<T>(key, std::slice::from_ref(*key_type))?
          .0
        || !self
          .map_value_errors::<T>(value_type, key, value)?
          .is_empty()
      {
        return Ok(false);
      }
    }
    self.claimed_map_entries.extend(0..pairs.len());
    Ok(true)
  }

  fn disjoint_map_row_member<'g>(
    &self,
    entry: &'g GroupEntry<'a>,
  ) -> Option<(MapRowDomain, &'g Type1<'a>, &'g Type<'a>)> {
    let GroupEntry::ValueMemberKey { ge, .. } = entry else {
      return None;
    };
    let Some(MemberKey::Type1 {
      t1, is_cut: false, ..
    }) = &ge.member_key
    else {
      return None;
    };
    let [choice] = ge.entry_type.type_choices.as_slice() else {
      return None;
    };
    if ge.occur.is_some() {
      return None;
    }
    self.map_row_domain(&choice.type1)?;
    Some((self.map_row_domain(t1)?, t1, &ge.entry_type))
  }

  fn is_batchable_map_member(
    &self,
    entry: &GroupEntry<'a>,
    params: Option<&GenericParams<'a>>,
  ) -> bool {
    let GroupEntry::ValueMemberKey { ge, .. } = entry else {
      return false;
    };
    let Some(MemberKey::Type1 {
      t1, is_cut: false, ..
    }) = &ge.member_key
    else {
      return false;
    };
    let Type2::Typename {
      ident,
      generic_args: None,
      ..
    } = &t1.type2
    else {
      return false;
    };
    if ge.occur.is_some()
      || t1.operator.is_some()
      || ident.socket.is_some()
      || params.is_some_and(|params| params.params.iter().any(|param| param.param == *ident))
      || generic_argument_for_ident(&self.state, ident).is_some()
    {
      return false;
    }
    let cddl = self.state.cddl;
    if evaluation_rule_from_ident(&self.state, ident).is_some()
      || !type_choice_types_from_ident(cddl, ident).is_empty()
    {
      // The choice visitor counts complete pairs across all alternatives.
      // Other named types can reach a structural, single-pair visitor.
      return choice_member_key_for_depth(&self.state, ge, 0).is_some();
    }
    matches!(
      lookup_ident(ident.ident),
      Token::ANY
        | Token::TSTR
        | Token::TEXT
        | Token::BSTR
        | Token::BYTES
        | Token::BOOL
        | Token::NIL
        | Token::NULL
        | Token::UNDEFINED
        | Token::BIGUINT
        | Token::BIGNINT
        | Token::BIGINT
    ) || ident_numeric_kind(cddl, ident).is_some()
  }

  fn visit_repeating_map_member<T: std::fmt::Debug + 'static>(
    &mut self,
    member: &GroupEntry<'a>,
    occurrence: Option<&Occurrence<'a>>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if !self.charge_map_unwrap_pass(occurrence_bounds(occurrence.map(|o| o.occur)).0 != 0) {
      return Ok(());
    }
    let mut member = member.clone();
    if let GroupEntry::ValueMemberKey { ge, .. } = &mut member {
      ge.occur = occurrence.cloned();
    }
    self.visit_group_entry(&member)
  }

  fn visit_one_complete_map_pair<T: std::fmt::Debug + 'static>(
    &mut self,
    member: &ValueMemberKeyEntry<'a>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let (Value::Map(pairs), Some(MemberKey::Type1 { t1, .. })) = (&self.cbor, &member.member_key)
    else {
      return self.visit_value_member_key_entry(member);
    };
    let mut indices = Vec::new();
    let mut incomplete_key = None;
    for (index, (key, _)) in pairs.iter().enumerate() {
      if self.claimed_map_entries.contains(&index) {
        continue;
      }
      let (matched, incomplete) =
        self.probe_choice_key::<T>(key, std::slice::from_ref(t1.as_ref()))?;
      if let Some(reason) = incomplete {
        incomplete_key = incomplete_key.or(Some(reason));
        self.map_pair_limits.entry(index).or_insert(reason);
      }
      if matched {
        indices.push(index);
      }
    }
    let prior = self.state.occurrence.take();
    let result = self.validate_member_candidate_values::<T>(
      member,
      MapEntryCandidates {
        indices,
        retry_assignment: true,
        incomplete: incomplete_key,
      },
      self.state.data_location.clone(),
    );
    self.state.occurrence = prior;
    result
  }

  fn visit_generic_group_reference<T: std::fmt::Debug + 'static>(
    &mut self,
    entry: &TypeGroupnameEntry<'a>,
    args: &GenericArgs<'a>,
    rule: &Rule<'a>,
    repeating_member: Option<&GroupEntry<'a>>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let resolved_args = self.resolve_generic_arguments(args)?;
    let args_key = compact_numeric_key(&self.numeric_context, format_args!("{resolved_args:?}"));
    let instance = format!("{}<{args_key}>", qualified_ident_key(&entry.name));
    let mut cv = self.new_with_recursion_state(self.cbor.clone());
    if let Some(gr) = cv
      .state
      .generic_rules
      .iter_mut()
      .find(|gr| gr.name == entry.name.ident)
    {
      gr.args = resolved_args;
    } else if let Some(params) = generic_params_from_rule(rule) {
      cv.state.generic_rules.push(GenericRule {
        name: entry.name.ident,
        params,
        args: resolved_args,
      });
    }

    cv.state.data_location = self.state.data_location.clone();
    cv.map_unwrap_choices = self.map_unwrap_choices.clone();
    cv.repeating_map_group = self.repeating_map_group;
    cv.map_group_work = self.map_group_work.clone();
    cv.state.eval_generic_rule = Some(entry.name.ident);
    cv.state.is_multi_type_choice = self.state.is_multi_type_choice;
    cv.state.is_multi_group_choice = self.state.is_multi_group_choice;
    // Generic groups share the enclosing map's claims but commit atomically.
    cv.claimed_map_entries = self.claimed_map_entries.clone();
    cv.single_entry_claims = self.single_entry_claims.clone();
    cv.visit_rule_instance_path(
      &entry.name,
      instance,
      true,
      |child| match repeating_member {
        Some(member) => child.visit_repeating_map_member(member, entry.occur.as_ref()),
        None => child.visit_rule(rule),
      },
    )?;

    if cv.errors.is_empty() {
      self.claimed_map_entries = std::mem::take(&mut cv.claimed_map_entries);
      self.single_entry_claims = std::mem::take(&mut cv.single_entry_claims);
      self.active_single_entry_claim = None;
    }
    self.errors.append(&mut cv.errors);
    self.map_pair_limits.extend(cv.map_pair_limits);
    self.omitted_map_limit = self.omitted_map_limit.or(cv.omitted_map_limit);
    Ok(())
  }

  // Helper function to resolve a Type2 bound to a usize value
  fn resolve_range_bound(&self, bound: &Type2<'a>) -> std::result::Result<RangeBound, String> {
    match bound {
      Type2::UintValue { value, .. } => Ok(RangeBound::Uint(*value)),
      Type2::IntValue { value, .. } => Ok(RangeBound::Int(*value)),
      Type2::FloatValue { value, .. } => Ok(RangeBound::Float(*value)),
      Type2::Typename { ident, .. } => {
        // Look up the identifier in the CDDL rules
        for rule in self.state.cddl.rules.iter() {
          if let Rule::Type { rule, .. } = rule {
            if rule.name.ident == ident.ident {
              // Found the rule, now check if it's a simple numeric value
              if rule.value.type_choices.len() == 1 {
                match &rule.value.type_choices[0].type1.type2 {
                  Type2::UintValue { value, .. } => return Ok(RangeBound::Uint(*value)),
                  Type2::IntValue { value, .. } => return Ok(RangeBound::Int(*value)),
                  Type2::FloatValue { value, .. } => return Ok(RangeBound::Float(*value)),
                  _ => {}
                }
              }
              return Err(format!(
                "Type name '{}' does not resolve to a simple numeric value",
                ident.ident
              ));
            }
          }
        }
        Err(format!(
          "Type name '{}' not found in CDDL rules",
          ident.ident
        ))
      }
      _ => Err(format!(
        "Expected numeric value or type name, got {}",
        bound
      )),
    }
  }

  // ---------------------------------------------------------------------
  // Array sequence matcher (RFC 8610 Appendix A PEG semantics).
  //
  // Matching a group against an array is "sequence matching" over the array's
  // elements with a cursor:
  // 1. a leaf entry consumes exactly one element
  // 2. a group (inline, group-rule reference or unwrap) matches a subsequence
  // 3. an occurrence indicator greedily quantifies its entry (no backtracking out of a repetition)
  // 4. "//" is prioritized choice that locks in the first successful alternative.
  // Leaf checks delegate to the existing single-value machinery via a child validator,
  // which is what resolves "/=" chains, generics, tags and control operators.
  //
  // All matcher functions return
  // - Ok(Some(new_cursor)) on a match,
  // - Ok(None) on a (silent, speculative) mismatch
  // - Err only for fatal errors that abort validation entirely.
  // ---------------------------------------------------------------------

  /// Match a group against elems[cursor..]:
  /// prioritized choice over the group's choices
  fn seq_match_group<T: std::fmt::Debug + 'static>(
    &mut self,
    group: &Group<'a>,
    elems: &[Value],
    cursor: usize,
    ctx: &mut ArraySeqCtx<'a, ValidationError>,
  ) -> std::result::Result<Option<usize>, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    for gc in group.group_choices.iter() {
      if let Some(end) = self.seq_match_group_choice(gc, elems, cursor, ctx)? {
        return Ok(Some(end));
      }
      if ctx.unwrap_limit.is_some() {
        break;
      }
    }

    Ok(None)
  }

  /// Match a single group choice:
  /// fold its entries over the cursor from left to right
  fn seq_match_group_choice<T: std::fmt::Debug + 'static>(
    &mut self,
    gc: &GroupChoice<'a>,
    elems: &[Value],
    cursor: usize,
    ctx: &mut ArraySeqCtx<'a, ValidationError>,
  ) -> std::result::Result<Option<usize>, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let mut cur = cursor;
    for (entry, _) in gc.group_entries.iter() {
      match self.seq_match_entry(entry, elems, cur, ctx)? {
        Some(next) => cur = next,
        None => return Ok(None),
      }
    }

    Ok(Some(cur))
  }

  /// Match a group entry, applying its occurrence indicator:
  /// greedily match up to the upper bound of iterations,
  /// where a failed iteration rewinds only itself,
  /// then require the lower bound
  fn seq_match_entry<T: std::fmt::Debug + 'static>(
    &mut self,
    entry: &GroupEntry<'a>,
    elems: &[Value],
    cursor: usize,
    ctx: &mut ArraySeqCtx<'a, ValidationError>,
  ) -> std::result::Result<Option<usize>, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let expanded = instantiated_group_entry(&self.state, entry).map_err(|()| {
      Error::from_validator(self, "generic group expansion limit exceeded".to_string())
    })?;
    let Some(expanded) = expanded else {
      return self.seq_match_closed_entry(entry, elems, cursor, ctx);
    };
    let previous = self.state.eval_generic_rule.take();
    let result = self.seq_match_closed_entry(&expanded, elems, cursor, ctx);
    self.state.eval_generic_rule = previous;
    result
  }

  fn seq_match_closed_entry<T: std::fmt::Debug + 'static>(
    &mut self,
    entry: &GroupEntry<'a>,
    elems: &[Value],
    cursor: usize,
    ctx: &mut ArraySeqCtx<'a, ValidationError>,
  ) -> std::result::Result<Option<usize>, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let occur = match entry {
      GroupEntry::ValueMemberKey { ge, .. } => ge.occur.as_ref().map(|o| o.occur),
      GroupEntry::TypeGroupname { ge, .. } => ge.occur.as_ref().map(|o| o.occur),
      GroupEntry::InlineGroup { occur, .. } => occur.as_ref().map(|o| o.occur),
    };

    let (min, max) = occurrence_bounds(occur);

    let mut cur = cursor;
    let mut count = 0usize;
    while max.is_none_or(|m| count < m) {
      match self.seq_match_entry_once(entry, elems, cur, ctx)? {
        Some(next) => {
          count += 1;
          if next == cur {
            // Zero-width iteration: no further progress is possible, and any
            // remaining minimum is trivially satisfiable by more zero-width
            // matches. Stop to guarantee termination (e.g. [* ()]).
            count = count.max(min);
            break;
          }
          cur = next;
        }
        None if ctx.unwrap_limit.is_some() => return Ok(None),
        None => break,
      }
    }

    if count >= min {
      Ok(Some(cur))
    } else {
      Ok(None)
    }
  }

  /// Match a single iteration of a group entry, ignoring its occurrence
  /// indicator.
  ///
  /// Subsequences (inline groups, group-rule references, unwraps
  /// of array/map rules) recurse into the matcher;
  ///
  /// everything else is a leaf that consumes exactly one element
  /// validated with the single-value machinery.
  fn seq_match_entry_once<T: std::fmt::Debug + 'static>(
    &mut self,
    entry: &GroupEntry<'a>,
    elems: &[Value],
    cursor: usize,
    ctx: &mut ArraySeqCtx<'a, ValidationError>,
  ) -> std::result::Result<Option<usize>, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    match entry {
      GroupEntry::InlineGroup { group, .. } => self.seq_match_group(group, elems, cursor, ctx),
      GroupEntry::TypeGroupname { ge, .. } => {
        let grule = group_rule_from_ident(self.state.cddl, &ge.name);
        let alternates = group_choice_alternates_from_ident(self.state.cddl, &ge.name);
        if grule.is_some() || !alternates.is_empty() {
          return self.seq_match_group_ref(ge, grule, &alternates, elems, cursor, ctx);
        }

        // Leaf: validate one element against the named type
        self.seq_match_leaf(elems, cursor, ctx, |cv| {
          if let Some(ga) = &ge.generic_args {
            if let Some(rule) = rule_from_ident(cv.state.cddl, &ge.name) {
              let resolved_args = cv.resolve_generic_arguments(ga)?;
              if let Some(gr) = cv
                .state
                .generic_rules
                .iter_mut()
                .find(|gr| gr.name == ge.name.ident)
              {
                gr.args.extend(resolved_args);
              } else if let Some(params) = generic_params_from_rule(rule) {
                cv.state.generic_rules.push(GenericRule {
                  name: ge.name.ident,
                  params,
                  args: resolved_args,
                });
              }

              cv.state.eval_generic_rule = Some(ge.name.ident);
              return cv.visit_rule(rule);
            }
          }

          cv.visit_identifier(&ge.name)
        })
      }
      GroupEntry::ValueMemberKey { ge, .. } => {
        // RFC 8610 3.7: an unwrapped array/map rule contributes the
        // referenced rule's group as a subsequence, not as a single element
        // (a member key, being annotation-only in an array context, does not
        // change this)
        if let Some((ident, args)) = unwrap_operand(&ge.entry_type) {
          if let Some(target) =
            MapUnwrap::from_sequence_entry(&self.state, ident, args, &self.map_unwrap_budget.work)
              .map_err(|reason| Error::from_validator(self, reason.into()))?
          {
            let (group, scope) = match target.enter_sequence(&mut self.state, cursor) {
              Ok(Some(scope)) => scope,
              Ok(None) => {
                ctx.unwrap_limit = ctx.unwrap_limit.or(target.limit);
                return Ok(None);
              }
              Err(reason) => {
                ctx.unwrap_limit = ctx.unwrap_limit.or(Some(reason));
                return Ok(None);
              }
            };
            let result = self.seq_match_group(group, elems, cursor, ctx);
            scope.restore(&mut self.state);
            ctx.partial_unwrap_limit = ctx.partial_unwrap_limit.or(target.limit);
            if matches!(result, Ok(None)) {
              ctx.unwrap_limit = ctx.unwrap_limit.or(target.limit);
            }
            return result;
          }
        }

        // Leaf: member keys are annotation-only in an array context;
        // validate one element against the entry type
        self.seq_match_leaf(elems, cursor, ctx, |cv| cv.visit_type(&ge.entry_type))
      }
    }
  }

  /// Match a group-rule reference (possibly generic, possibly with "//="
  /// alternates) as a subsequence
  fn seq_match_group_ref<T: std::fmt::Debug + 'static>(
    &mut self,
    ge: &TypeGroupnameEntry<'a>,
    grule: Option<&'a GroupRule<'a>>,
    alternates: &[&'a GroupEntry<'a>],
    elems: &[Value],
    cursor: usize,
    ctx: &mut ArraySeqCtx<'a, ValidationError>,
  ) -> std::result::Result<Option<usize>, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let key = (ge.name.ident, cursor);
    if ctx.active_group_refs.contains(&key) {
      // Recursive group reference without progress cannot match
      return Ok(None);
    }
    ctx.active_group_refs.push(key);

    // Snapshot generic state so args registered for this (possibly failing,
    // speculative) descent don't leak into sibling alternatives or later
    // iterations
    let prev_eval = self.state.eval_generic_rule;
    let prev_generic_rules = ge
      .generic_args
      .as_ref()
      .map(|_| self.state.generic_rules.clone());
    if let Some(ga) = &ge.generic_args {
      if let Some(rule) = rule_from_ident(self.state.cddl, &ge.name) {
        let resolved_args = self.resolve_generic_arguments(ga)?;
        if let Some(gr) = self
          .state
          .generic_rules
          .iter_mut()
          .find(|gr| gr.name == ge.name.ident)
        {
          gr.args.extend(resolved_args);
        } else if let Some(params) = generic_params_from_rule(rule) {
          self.state.generic_rules.push(GenericRule {
            name: ge.name.ident,
            params,
            args: resolved_args,
          });
        }

        self.state.eval_generic_rule = Some(ge.name.ident);
      }
    }

    let mut result = None;
    if let Some(grule) = grule {
      result = self.seq_match_entry(&grule.entry, elems, cursor, ctx)?;
    }
    if result.is_none() && ctx.unwrap_limit.is_none() {
      for alt in alternates {
        result = self.seq_match_entry(alt, elems, cursor, ctx)?;
        if result.is_some() || ctx.unwrap_limit.is_some() {
          break;
        }
      }
    }

    self.state.eval_generic_rule = prev_eval;
    if let Some(prev) = prev_generic_rules {
      self.state.generic_rules = prev;
    }
    ctx.active_group_refs.pop();

    Ok(result)
  }

  /// Validate elems[cursor] against a leaf entry by spawning a child
  /// validator on the element value. Failures are silent (speculative):
  /// the child's errors are recorded in the context for later reporting
  /// but never bubble into self.errors here.
  fn seq_match_leaf<T, F>(
    &mut self,
    elems: &[Value],
    cursor: usize,
    ctx: &mut ArraySeqCtx<'a, ValidationError>,
    f: F,
  ) -> std::result::Result<Option<usize>, Error<T>>
  where
    T: std::fmt::Debug + 'static,
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
    F: FnOnce(&mut CBORValidator<'a>) -> visitor::Result<Error<T>>,
  {
    let value = match elems.get(cursor) {
      Some(v) => v.clone(),
      // Ran out of elements
      None => return Ok(None),
    };

    let mut cv = self.new_with_recursion_state(value);
    cv.state.ctrl = self.state.ctrl;
    let _ = write!(
      cv.state.data_location,
      "{}/{}",
      self.state.data_location, cursor
    );

    f(&mut cv)?;

    if cv.errors.is_empty() {
      Ok(Some(cursor + 1))
    } else {
      ctx.unwrap_limit = ctx.unwrap_limit.or_else(|| {
        cv.errors
          .iter()
          .find_map(|error| map_unwrap_limit_reason(&error.reason))
      });
      ctx.note_failure(cursor, cv.errors);
      Ok(None)
    }
  }

  fn visit_group_transactional<T: std::fmt::Debug + 'static>(
    &mut self,
    group: &Group<'a>,
    map_keys: Option<&[Value]>,
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if group.group_choices.len() > 1 {
      self.state.is_multi_group_choice = true;
    }

    // Map equality/inequality validation
    if needs_map_entry_count(&self.state, group) {
      if let Some(t) = &self.state.ctrl {
        if let Value::Map(m) = &self.cbor {
          let entry_counts = entry_counts_from_group(self.state.cddl, group);
          let len = m.len();
          if let ControlOperator::EQ | ControlOperator::NE = t {
            if !validate_entry_count(&entry_counts, len) {
              for ec in entry_counts.iter() {
                if let Some(occur) = &ec.entry_occurrence {
                  self.add_error(format!(
                    "expected array with length per occurrence {}",
                    occur,
                  ));
                } else {
                  self.add_error(format!(
                    "expected array with length {}, got {}",
                    ec.count, len
                  ));
                }
              }
              return Ok(());
            }
          }
        }
      }
    }

    self.state.is_ctrl_map_equality = false;

    let Some(keys) = map_keys else {
      if let Some(index) = self.planned_map_choice(group.group_choices.len()) {
        let choice = group.group_choices.get(index).ok_or_else(|| {
          Error::from_validator(self, "invalid map group-choice replay index".into())
        })?;
        return self.visit_group_choice(choice);
      }
      self.visit_isolated_alternatives::<T, _, _>(&group.group_choices, |candidate, choice| {
        candidate.visit_group_choice(choice)
      })?;
      return Ok(());
    };

    let previous_work = self.map_group_work.replace(Arc::new(AtomicUsize::new(
      MapUnwrapDiagnostics::allowance_for_map(keys.len()),
    )));
    let result = self.visit_closed_map_alternatives(group, keys);
    self.map_group_work = previous_work;
    result
  }

  fn visit_closed_map_alternatives<T: std::fmt::Debug + 'static>(
    &mut self,
    group: &Group<'a>,
    keys: &[Value],
  ) -> visitor::Result<Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    let initial_error_count = self.errors.len();
    let checkpoint = self.clone();
    let mut choice_errors = Vec::new();
    let retry_uncovered =
      group.group_choices.len() > 1 && self.replays_map_choices(&group.group_choices);

    for group_choice in group.group_choices.iter() {
      let mut candidate = checkpoint.clone();
      candidate.errors.clear();
      let committed = candidate.visit_map_choice(group_choice, keys, retry_uncovered)?;
      if committed {
        let errors = std::mem::replace(&mut candidate.errors, checkpoint.errors.clone());
        candidate.extend_unique_errors(errors);
        *self = candidate;
        return Ok(());
      }

      choice_errors.extend(candidate.errors);
    }

    *self = checkpoint;
    self.errors.truncate(initial_error_count);
    self.extend_unique_errors(choice_errors);
    Ok(())
  }

  fn replays_map_choices(&self, choices: &[GroupChoice<'a>]) -> bool {
    self.complete_map_choices || MapUnwrapReachability::in_choices(&self.state, choices)
  }

  fn visit_map_choice<T: std::fmt::Debug + 'static>(
    &mut self,
    choice: &GroupChoice<'a>,
    keys: &[Value],
    retry_uncovered: bool,
  ) -> std::result::Result<bool, Error<T>>
  where
    cbor::Error<T>: From<cbor::Error<std::io::Error>>,
  {
    if !self.replays_map_choices(std::slice::from_ref(choice)) {
      let previous = self.map_unwrap_choices.take();
      let result = self.visit_group_choice(choice);
      self.map_unwrap_choices = previous;
      self.retain_choice_depth_error(result)?;
      let committed = self.errors.is_empty() && {
        let parent_visible = self.check_unclaimed_map_pairs(keys, !retry_uncovered);
        self.errors.is_empty() || (!retry_uncovered && parent_visible)
      };
      self.report_failed_map_limit(keys);
      return Ok(committed && first_map_unwrap_limit(&self.errors).is_none());
    }
    let checkpoint = self.clone();
    let search = Arc::new(Mutex::new(MapUnwrapChoices {
      unwrap_diagnostics: MapUnwrapDiagnostics::for_map(keys.len()),
      ..MapUnwrapChoices::default()
    }));
    // Replay the entire group: a local arm may match but leave siblings
    // unsatisfied or map entries uncovered.
    let mut failures = Vec::new();
    let mut seen = HashSet::new();
    let mut parent_visible = false;
    loop {
      self.map_unwrap_choices = Some(search.clone());
      let result = self.visit_group_choice(choice);
      self.map_unwrap_choices = checkpoint.map_unwrap_choices.clone();
      self.retain_choice_depth_error(result)?;
      let (blocked, saw_unwrap) = {
        let choices = search.lock().expect("map unwrap choices lock");
        (
          choices.unwrap_diagnostics.blocked.is_some(),
          choices.saw_unwrap,
        )
      };
      if self.errors.is_empty() && !blocked {
        parent_visible |= self.check_unclaimed_map_pairs(keys, !saw_unwrap && !retry_uncovered);
        if self.errors.is_empty() {
          return Ok(true);
        }
      }
      self.report_failed_map_limit(keys);
      failures.extend(
        self
          .errors
          .drain(..)
          .filter(|error| seen.insert(error.clone())),
      );
      let mut choices = search.lock().expect("map unwrap choices lock");
      choices.unwrap_diagnostics.fail_attempt();
      if !choices.advance() {
        self.errors = failures;
        if let Some(reason) = choices.unwrap_diagnostics.failed {
          self.add_error(reason.into());
        }
        return Ok(parent_visible && !choices.saw_unwrap && !retry_uncovered);
      }
      drop(choices);
      if self
        .map_unwrap_budget
        .remaining
        .fetch_update(Ordering::Relaxed, Ordering::Relaxed, |remaining| {
          remaining.checked_sub(1)
        })
        .is_err()
      {
        self.errors = failures;
        self.add_error("map unwrap choice replay limit exceeded".into());
        return Ok(false);
      }
      *self = checkpoint.clone();
    }
  }

  fn check_unclaimed_map_pairs(&mut self, keys: &[Value], track_distinct_keys: bool) -> bool {
    let mut has_parent_visible_unexpected_key = false;
    for (index, key) in keys.iter().enumerate() {
      if Self::is_unconsumed_map_entry(index, &self.claimed_map_entries) {
        // Do not retry ordinary outer group choices just because of uncovered
        // keys; this preserves the existing behavior for maps without unwraps.
        if track_distinct_keys && !has_parent_visible_unexpected_key {
          has_parent_visible_unexpected_key = !self
            .claimed_map_entries
            .iter()
            .filter_map(|claimed| keys.get(*claimed))
            .any(|claimed_key| claimed_key == key);
        }
        self.add_error(format!("unexpected key {:?}", key));
      }
    }
    has_parent_visible_unexpected_key
  }

  fn report_failed_map_limit(&mut self, keys: &[Value]) {
    if self.errors.is_empty()
      || (self.map_pair_limits.is_empty() && self.omitted_map_limit.is_none())
    {
      return;
    }
    let limit = (0..keys.len())
      .filter(|index| Self::is_unconsumed_map_entry(*index, &self.claimed_map_entries))
      .find_map(|index| self.map_pair_limits.get(&index).copied())
      .or(self.omitted_map_limit);
    if let Some(reason) = limit {
      self.add_error(reason.into());
    }
  }
}

// Resolved range endpoint. RFC 8610 §2.2.2.1: ranges are defined between two
// integer values or between two floating-point values; mixing is not defined.
#[derive(Copy, Clone)]
enum RangeBound {
  Uint(usize),
  Int(isize),
  Float(f64),
}

impl<'a, T: std::fmt::Debug + 'static> Validator<'a, '_, cbor::Error<T>> for CBORValidator<'a>
where
  cbor::Error<T>: From<cbor::Error<std::io::Error>>,
{
  fn validate(&mut self) -> std::result::Result<(), cbor::Error<T>> {
    self.map_unwrap_choices = None;
    self.map_unwrap_budget = Arc::default();
    self.numeric_target_checks = Arc::default();
    self.numeric_probe_recursions = Arc::default();
    self.controller_domain_checks = Arc::default();
    self.numeric_controller_checks = Arc::default();
    self.controller_domains.clear();
    // RFC 8949 sections 5.3.1 and 5.6.1: text map keys compare byte-for-byte,
    // independently of their wire encoding and of the enclosing CDDL type.
    if has_duplicate_text_keys(&self.cbor) {
      self.add_error("unexpected key: duplicate text key in CBOR map".into());
      return Err(Error::Validation(self.errors.clone()));
    }
    reset_numeric_context(&mut self.numeric_context, &self.state);
    for r in self.state.cddl.rules.iter() {
      // First type rule is root
      if let Rule::Type { rule, .. } = r {
        if rule.generic_params.is_none() {
          self.state.is_root = true;
          self.visit_type_rule(rule)?;
          self.state.is_root = false;
          break;
        }
      }
    }

    if !self.errors.is_empty() {
      let limit = self
        .errors
        .iter()
        .find_map(|e| map_unwrap_limit_reason(&e.reason));
      if limit == Some(MAP_RULE_DEPTH_ERROR) {
        return Err(Error::RecursionLimit {
          limit: MAX_ACTIVE_MAP_RULE_CALLS,
        });
      }
      if let Some(reason) = limit {
        return Err(Error::MapUnwrapLimit {
          reason,
          errors: self.errors.clone(),
        });
      }
      return Err(Error::Validation(self.errors.clone()));
    }

    Ok(())
  }

  fn add_error(&mut self, reason: String) {
    self.errors.push(ValidationError {
      reason,
      cddl_location: self.state.cddl_location.clone(),
      cbor_location: self.state.data_location.clone(),
      is_multi_type_choice: self.state.is_multi_type_choice,
      is_multi_group_choice: self.state.is_multi_group_choice,
      is_group_to_choice_enum: self.state.is_group_to_choice_enum,
      type_group_name_entry: self.state.type_group_name_entry.map(|e| e.to_string()),
    });
  }
}

impl<'a, T: std::fmt::Debug + 'static> Visitor<'a, '_, Error<T>> for CBORValidator<'a>
where
  cbor::Error<T>: From<cbor::Error<std::io::Error>>,
{
  fn visit_type_rule(&mut self, tr: &TypeRule<'a>) -> visitor::Result<Error<T>> {
    if let Some(gp) = &tr.generic_params {
      if let Some(gr) = self
        .state
        .generic_rules
        .iter_mut()
        .find(|r| r.name == tr.name.ident)
      {
        gr.params = gp.params.iter().map(|p| p.param.ident).collect();
      } else {
        self.state.generic_rules.push(GenericRule {
          name: tr.name.ident,
          params: gp.params.iter().map(|p| p.param.ident).collect(),
          args: Vec::new(),
        });
      }
    }

    self.visit_named_type_choice(&tr.name)
  }

  fn visit_group_rule(&mut self, gr: &GroupRule<'a>) -> visitor::Result<Error<T>> {
    if let Some(gp) = &gr.generic_params {
      if let Some(gr) = self
        .state
        .generic_rules
        .iter_mut()
        .find(|r| r.name == gr.name.ident)
      {
        gr.params = gp.params.iter().map(|p| p.param.ident).collect();
      } else {
        self.state.generic_rules.push(GenericRule {
          name: gr.name.ident,
          params: gp.params.iter().map(|p| p.param.ident).collect(),
          args: Vec::new(),
        });
      }
    }

    let mut group_choice_alternates = group_choice_alternates_from_ident(self.state.cddl, &gr.name);
    if !group_choice_alternates.is_empty() {
      self.state.is_multi_group_choice = true;
    }

    if let Some(index) = self.planned_map_choice(group_choice_alternates.len() + 1) {
      group_choice_alternates.push(&gr.entry);
      let entry = group_choice_alternates.get(index).ok_or_else(|| {
        Error::from_validator(self, "invalid named map group-choice replay index".into())
      })?;
      return self.visit_group_entry(entry);
    }
    if self.visit_group_entry_alternatives::<T>(&group_choice_alternates)? {
      return Ok(());
    }

    self.visit_group_entry(&gr.entry)
  }

  fn visit_type1(&mut self, t: &Type1<'a>) -> visitor::Result<Error<T>> {
    let control = self.state.ctrl;
    let reason = match walk_type1(self, t) {
      Err(Error::MapUnwrapLimit { reason, .. }) => reason,
      Err(Error::RecursionLimit { .. }) => MAP_RULE_DEPTH_ERROR,
      result => return result,
    };
    self.state.ctrl = control;
    self.add_error(reason.into());
    Ok(())
  }

  fn visit_type(&mut self, t: &Type<'a>) -> visitor::Result<Error<T>> {
    if t.type_choices.len() > 1 {
      self.state.is_multi_type_choice = true;
    }

    if matches!(self.cbor, Value::Array(_))
      && !self.state.is_multi_type_choice_type_rule_validating_array
    {
      let prior_errors = std::mem::take(&mut self.errors);
      let mut choice_errors = Vec::new();
      let mut choice_validation_succeeded = false;

      for type_choice in t.type_choices.iter() {
        self.errors.clear();
        self.visit_type_choice(type_choice)?;

        #[cfg(feature = "additional-controls")]
        let choice_succeeded = self.errors.is_empty()
          && !self.state.has_feature_errors
          && self.state.disabled_features.is_none();

        #[cfg(not(feature = "additional-controls"))]
        let choice_succeeded = self.errors.is_empty();

        if choice_succeeded {
          choice_validation_succeeded = true;
        } else {
          choice_errors.append(&mut self.errors);
        }
      }

      self.errors = prior_errors;
      if !choice_validation_succeeded {
        self.extend_unique_errors(choice_errors);
      }
      return Ok(());
    }

    let initial_error_count = self.errors.len();

    for type_choice in t.type_choices.iter() {
      // Create a copy of the validator to test this choice in isolation
      let mut choice_validator = self.clone();
      choice_validator.errors.clear();

      choice_validator.visit_type_choice(type_choice)?;

      // If this choice validates successfully (no errors), use it
      if choice_validator.errors.is_empty() {
        #[cfg(feature = "additional-controls")]
        let accepted = !choice_validator.state.has_feature_errors
          || choice_validator.state.disabled_features.is_some();
        #[cfg(not(feature = "additional-controls"))]
        let accepted = true;

        if accepted {
          // Clear any accumulated errors and return success
          self.errors.truncate(initial_error_count);
          if self.state.is_member_key {
            // A member key named by a rule (`k = int`) relays the map pairs
            // it matched to its group entry, as the inline type does, so
            // keep the successful choice's key-matching state.
            choice_validator.errors = std::mem::take(&mut self.errors);
            *self = choice_validator;
          }
          return Ok(());
        }
      } else {
        // This choice failed, accumulate its errors
        self.extend_unique_errors(choice_validator.errors);
      }
    }

    Ok(())
  }

  fn visit_group(&mut self, g: &Group<'a>) -> visitor::Result<Error<T>> {
    self.visit_group_transactional::<T>(g, None)
  }

  fn visit_group_choice(&mut self, gc: &GroupChoice<'a>) -> visitor::Result<Error<T>> {
    if self.state.is_group_to_choice_enum {
      return self.visit_enumeration_choice(gc);
    }

    let Some(search) = self.map_unwrap_choices.clone() else {
      return walk_group_choice(self, gc);
    };
    let previous = search.lock().expect("map unwrap choices lock").suppressed;
    let result = gc.group_entries.iter().try_for_each(|(entry, _)| {
      let error_count = self.errors.len();
      self.visit_group_entry(entry)?;
      if self.errors.len() > error_count {
        // Check later entries for hard errors without recording retry paths
        // for assignments that already failed.
        search.lock().expect("map unwrap choices lock").suppressed = true;
      }
      Ok(())
    });
    search.lock().expect("map unwrap choices lock").suppressed = previous;
    result
  }

  fn visit_range(
    &mut self,
    lower: &Type2<'a>,
    upper: &Type2<'a>,
    is_inclusive: bool,
  ) -> visitor::Result<Error<T>> {
    if let Value::Array(_) = &self.cbor {
      return self.validate_array_items(&ArrayItemToken::Range(lower, upper, is_inclusive));
    }

    if numeric_literal(lower).is_none() || numeric_literal(upper).is_none() {
      return self.visit_resolved_range::<T>(lower, upper, is_inclusive);
    }

    // Resolve the bounds to numeric values
    let (l_bound, u_bound) = match (
      self.resolve_range_bound(lower),
      self.resolve_range_bound(upper),
    ) {
      (Ok(l), Ok(u)) => (l, u),
      (Ok(_), Err(u_err)) => {
        self.add_error(format!(
          "invalid cddl range. upper value must be a numeric type. got {}. Error: {}",
          upper, u_err
        ));
        return Ok(());
      }
      (Err(l_err), Ok(_)) => {
        self.add_error(format!(
          "invalid cddl range. lower value must be a numeric type. got {}. Error: {}",
          lower, l_err
        ));
        return Ok(());
      }
      (Err(l_err), Err(u_err)) => {
        self.add_error(format!(
          "invalid cddl range. upper and lower values must be numeric types. got {} and {}. Error: {} and {}",
          lower, upper, l_err, u_err
        ));
        return Ok(());
      }
    };

    // RFC 8610 §2.2.2.1: ranges are between two integers (matching integer
    // values) or two floats (matching floating-point values)
    let (l, u) = match (l_bound, u_bound) {
      (RangeBound::Float(l), RangeBound::Float(u)) => {
        match &self.cbor {
          Value::Float(f) => {
            // accept-form check so NaN (unordered) never matches
            let in_window = l <= *f && if is_inclusive { *f <= u } else { *f < u };
            if !in_window {
              self.add_error(format!(
                "expected float to be in range {} <= value {} {}, got {:?}",
                l,
                if is_inclusive { "<=" } else { "<" },
                u,
                self.cbor
              ));
            }
          }
          _ => {
            self.add_error(format!(
              "expected float to be in range {} <= value {} {}, got {:?}",
              l,
              if is_inclusive { "<=" } else { "<" },
              u,
              self.cbor
            ));
          }
        }
        return Ok(());
      }
      (RangeBound::Float(_), _) | (_, RangeBound::Float(_)) => {
        self.add_error(format!(
          "invalid cddl range. mixed integer and floating-point endpoints are not defined. got {} and {}",
          lower, upper
        ));
        return Ok(());
      }
      (RangeBound::Uint(l), RangeBound::Uint(u)) => (l as i128, u as i128),
      (RangeBound::Uint(l), RangeBound::Int(u)) => (l as i128, u as i128),
      (RangeBound::Int(l), RangeBound::Uint(u)) => (l as i128, u as i128),
      (RangeBound::Int(l), RangeBound::Int(u)) => (l as i128, u as i128),
    };

    self.visit_integer_range(l, u, is_inclusive);
    Ok(())
  }

  fn visit_control_operator(
    &mut self,
    target: &Type2<'a>,
    ctrl: ControlOperator,
    controller: &Type2<'a>,
  ) -> visitor::Result<Error<T>> {
    let mut numeric_target_validated = false;
    if let Type2::Typename {
      ident: target_ident,
      generic_args: None,
      ..
    } = target
    {
      if let Some(arg) = generic_argument_for_ident(&self.state, target_ident) {
        let target = bound_type2(&arg);
        let controller = if matches!(controller, Type2::Typename { ident, generic_args: None, .. } if ident == target_ident)
        {
          &target
        } else {
          controller
        };
        return self.visit_control_operator(&target, ctrl, controller);
      }
    }

    if self.resolve_enclosing_numeric_control(target, ctrl, controller)? {
      return Ok(());
    }
    #[cfg(feature = "additional-controls")]
    if ctrl == ControlOperator::PLUS {
      return self.visit_addition_control::<T>(target, controller);
    }
    if matches!(self.cbor, Value::Integer(_) | Value::Float(_))
      && matches!(
        ctrl,
        ControlOperator::EQ
          | ControlOperator::NE
          | ControlOperator::LT
          | ControlOperator::GT
          | ControlOperator::GE
          | ControlOperator::LE
      )
    {
      return self.validate_numeric_control(target, ctrl, controller);
    }

    if let Type2::Typename {
      ident: target_ident,
      ..
    } = target
    {
      #[cfg(feature = "additional-controls")]
      if ctrl == ControlOperator::FEATURE {
        return self.visit_feature_control::<T>(target, controller);
      }

      // Computed controls validate their result, not membership in an operand domain.
      if !is_computed_control(&ctrl) {
        if ident_numeric_kind(self.state.cddl, target_ident).is_none()
          && is_ident_string_data_type(self.state.cddl, target_ident)
          && !matches!(self.cbor, Value::Text(_))
        {
          self.add_error(format!("expected type tstr, got {:?}", self.cbor));
          return Ok(());
        } else if ident_numeric_kind(self.state.cddl, target_ident).is_none()
          && is_ident_byte_string_data_type(self.state.cddl, target_ident)
          && !matches!(self.cbor, Value::Bytes(_))
        {
          self.add_error(format!("expected type bstr, got {:?}", self.cbor));
          return Ok(());
        } else if ident_numeric_kind(self.state.cddl, target_ident).is_some() {
          let numeric_context = is_numeric_controller_context(self.state.ctrl.as_ref());
          let numeric_instance = matches!(
            self.cbor,
            Value::Integer(_) | Value::Float(_) | Value::Tag(..)
          );
          let needs_target_probe = numeric_control_needs_target_probe(&ctrl) && !numeric_context;
          if !numeric_instance && !numeric_context && !needs_target_probe {
            self.add_error(format!(
              "expected numeric type {}, got {:?}",
              target_ident, self.cbor
            ));
            return Ok(());
          }
          if needs_target_probe {
            // A numeric choice may also contain nonnumeric or constrained arms.
            // Domain prefilters alone cannot establish target membership.
            if !self.probe_numeric_target::<T>(target)? {
              return Ok(());
            }
            numeric_target_validated = true;
          }
        } else if is_ident_bool_data_type(self.state.cddl, target_ident)
          && !matches!(self.cbor, Value::Bool(_))
        {
          self.add_error(format!("expected type bool, got {:?}", self.cbor));
          return Ok(());
        } else if is_ident_null_data_type(self.state.cddl, target_ident)
          && !matches!(self.cbor, Value::Null)
        {
          self.add_error(format!("expected type null, got {:?}", self.cbor));
          return Ok(());
        }
      }
    }

    match ctrl {
      ControlOperator::EQ => self.validate_equality_control::<T>(target, controller),
      ControlOperator::NE => {
        match target {
          Type2::Typename { ident, .. } => {
            if is_ident_string_data_type(self.state.cddl, ident)
              || is_ident_numeric_data_type(self.state.cddl, ident)
            {
              self.state.ctrl = Some(ctrl);
              self.visit_type2(controller)?;
              self.state.ctrl = None;
              return Ok(());
            }
          }
          Type2::Array { .. } => {
            if let Value::Array(_) = &self.cbor {
              self.state.ctrl = Some(ctrl);
              self.visit_type2(controller)?;
              self.state.ctrl = None;
              return Ok(());
            }
          }
          Type2::Map { .. } => {
            return self.validate_map_inequality::<T>(target, controller);
          }
          _ => self.add_error(format!(
            "target for .ne operator must be a string, numerical, array or map data type, got {}",
            target
          )),
        }
        Ok(())
      }
      ControlOperator::LT | ControlOperator::GT | ControlOperator::GE | ControlOperator::LE => {
        match target {
          Type2::Typename { ident, .. } if is_ident_numeric_data_type(self.state.cddl, ident) => {
            self.state.ctrl = Some(ctrl);
            self.visit_type2(controller)?;
            self.state.ctrl = None;
            Ok(())
          }
          _ => {
            self.add_error(format!(
              "target for .lt, .gt, .ge or .le operator must be a numerical data type, got {}",
              target
            ));
            Ok(())
          }
        }
      }
      ControlOperator::SIZE => match target {
        Type2::Typename { ident, .. }
          if is_ident_string_data_type(self.state.cddl, ident)
            || is_ident_uint_data_type(self.state.cddl, ident)
            || is_ident_byte_string_data_type(self.state.cddl, ident) =>
        {
          self.state.ctrl = Some(ctrl);
          self.visit_type2(controller)?;
          self.state.ctrl = None;
          Ok(())
        }
        _ => {
          self.add_error(format!(
            "target for .size must a string or uint data type, got {}",
            target
          ));
          Ok(())
        }
      },
      ControlOperator::AND => {
        if self.state.is_member_key && matches!(self.cbor, Value::Map(_)) {
          return self.validate_map_control_keys::<T>(target, controller, ctrl);
        }
        self.state.ctrl = Some(ctrl);
        if !numeric_target_validated {
          self.visit_intersection_operand(target)?;
        }
        self.visit_intersection_operand(controller)?;
        self.state.ctrl = None;
        Ok(())
      }
      ControlOperator::WITHIN => {
        if self.state.is_member_key && matches!(self.cbor, Value::Map(_)) {
          return self.validate_map_control_keys::<T>(target, controller, ctrl);
        }
        self.state.ctrl = Some(ctrl);
        let error_count = self.errors.len();
        if !numeric_target_validated {
          self.visit_intersection_operand(target)?;
        }
        let no_errors = self.errors.len() == error_count;
        self.visit_intersection_operand(controller)?;
        if no_errors
          && self.errors.len() > error_count
          && first_map_unwrap_limit(&self.errors[error_count..]).is_none()
        {
          self.errors.truncate(error_count);
          self.add_error(format!(
            "expected type {} .within type {}, got {:?}",
            target, controller, self.cbor,
          ));
        }

        self.state.ctrl = None;

        Ok(())
      }
      ControlOperator::DEFAULT => {
        self.state.ctrl = Some(ctrl);
        let error_count = self.errors.len();
        if !numeric_target_validated {
          self.visit_type2(target)?;
        }
        if self.errors.len() != error_count {
          #[cfg(feature = "ast-span")]
          if let Some(Occur::Optional { .. }) = self.state.occurrence.take() {
            self.add_error(format!(
              "expected default value {}, got {:?}",
              controller, self.cbor
            ));
          }
          #[cfg(not(feature = "ast-span"))]
          if let Some(Occur::Optional {}) = self.state.occurrence.take() {
            self.add_error(format!(
              "expected default value {}, got {:?}",
              controller, self.cbor
            ));
          }
        }
        self.state.ctrl = None;
        Ok(())
      }
      ControlOperator::REGEXP => {
        self.state.ctrl = Some(ctrl);
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match self.cbor {
              Value::Text(_) | Value::Array(_) => self.visit_type2(controller)?,
              _ => self.add_error(format!(
                ".regexp control can only be matched against CBOR string, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".regexp control can only be matched against string data type, got {}",
            target
          )),
        }
        self.state.ctrl = None;

        Ok(())
      }
      ControlOperator::PCRE => {
        self.state.ctrl = Some(ctrl);
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match self.cbor {
              Value::Text(_) | Value::Array(_) => self.visit_type2(controller)?,
              _ => self.add_error(format!(
                ".pcre control can only be matched against CBOR string, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".pcre control can only be matched against string data type, got {}",
            target
          )),
        }
        self.state.ctrl = None;

        Ok(())
      }
      #[cfg(feature = "freezer")]
      ControlOperator::IREGEXP => {
        self.state.ctrl = Some(ctrl);
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match self.cbor {
              Value::Text(_) | Value::Array(_) => self.visit_type2(controller)?,
              _ => self.add_error(format!(
                ".iregexp control can only be matched against CBOR string, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".iregexp control can only be matched against string data type, got {}",
            target
          )),
        }
        self.state.ctrl = None;

        Ok(())
      }
      #[cfg(feature = "freezer")]
      ControlOperator::BITFIELD => {
        self.state.ctrl = Some(ctrl);
        match target {
          Type2::Typename { ident, .. } if is_ident_uint_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Integer(i) if i128::from(*i) >= 0i128 => {
                let int_val = i128::from(*i) as u128;
                match extract_bitfield_widths(controller) {
                  Some(total_bits) if total_bits > 0 && total_bits <= 128 => {
                    let max_val = if total_bits >= 128 {
                      u128::MAX
                    } else {
                      (1u128 << total_bits) - 1
                    };
                    if int_val > max_val {
                      self.add_error(format!(
                        "value {} exceeds .bitfield capacity of {} bits (max {})",
                        int_val, total_bits, max_val
                      ));
                    }
                  }
                  Some(_) => {
                    self
                      .add_error(".bitfield total bit width must be between 1 and 128".to_string());
                  }
                  None => {
                    self.add_error(
                      ".bitfield controller must be an array of uint values representing bit widths"
                        .to_string(),
                    );
                  }
                }
              }
              _ => self.add_error(format!(
                ".bitfield control can only be matched against a non-negative integer, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".bitfield control can only be matched against uint data type, got {}",
            target
          )),
        }
        self.state.ctrl = None;
        Ok(())
      }
      ControlOperator::CBOR | ControlOperator::CBORSEQ => {
        self.state.ctrl = Some(ctrl);
        match target {
          Type2::Typename { ident, .. }
            if is_ident_byte_string_data_type(self.state.cddl, ident) =>
          {
            match &self.cbor {
              Value::Bytes(b) => {
                // Handle direct byte string case
                let inner_value = decode_cbor(b);
                match inner_value {
                  Ok(value) => {
                    let mut cv = self.new_child_validator(value);

                    cv.state.generic_rules = self.state.generic_rules.clone();
                    cv.state.eval_generic_rule = self.state.eval_generic_rule;
                    cv.state.data_location.push_str(&self.state.data_location);

                    cv.visit_type2(controller)?;

                    if !cv.errors.is_empty() {
                      self.errors.append(&mut cv.errors);
                    }
                  }
                  Err(e) => {
                    self.add_error(format!("error decoding embedded CBOR: {}", e));
                  }
                }
              }
              Value::Array(arr) => {
                // Handle array of byte strings case
                for (idx, item) in arr.iter().enumerate() {
                  if let Value::Bytes(b) = item {
                    let inner_value = decode_cbor(b);
                    match inner_value {
                      Ok(value) => {
                        let current_location = self.state.data_location.clone();
                        let mut cv = self.new_child_validator(value);

                        cv.state.generic_rules = self.state.generic_rules.clone();
                        cv.state.eval_generic_rule = self.state.eval_generic_rule;
                        let _ = write!(
                          cv.state.data_location,
                          "{}/{}",
                          self.state.data_location, idx
                        );

                        cv.visit_type2(controller)?;

                        if !cv.errors.is_empty() {
                          self.errors.append(&mut cv.errors);
                        }
                        self.state.data_location = current_location;
                      }
                      Err(e) => {
                        let error_msg =
                          format!("error decoding embedded CBOR at index {}: {}", idx, e);
                        self.errors.push(ValidationError {
                          reason: error_msg,
                          cddl_location: self.state.cddl_location.clone(),
                          cbor_location: self.state.data_location.clone(),
                          is_multi_type_choice: self.state.is_multi_type_choice,
                          is_multi_group_choice: self.state.is_multi_group_choice,
                          is_group_to_choice_enum: self.state.is_group_to_choice_enum,
                          type_group_name_entry: self
                            .state
                            .type_group_name_entry
                            .map(|e| e.to_string()),
                        });
                      }
                    }
                  } else {
                    let error_msg = format!(
                      "array item at index {} must be a byte string for .cbor control, got {:?}",
                      idx, item
                    );
                    self.errors.push(ValidationError {
                      reason: error_msg,
                      cddl_location: self.state.cddl_location.clone(),
                      cbor_location: self.state.data_location.clone(),
                      is_multi_type_choice: self.state.is_multi_type_choice,
                      is_multi_group_choice: self.state.is_multi_group_choice,
                      is_group_to_choice_enum: self.state.is_group_to_choice_enum,
                      type_group_name_entry: self
                        .state
                        .type_group_name_entry
                        .map(|e| e.to_string()),
                    });
                  }
                }
              }
              _ => {
                self.add_error(format!(
                  ".cbor control can only be matched against a CBOR byte string or array of byte strings, got {:?}",
                  self.cbor
                ));
              }
            }
          }
          _ => self.add_error(format!(
            ".cbor control can only be matched against a byte string data type, got {}",
            target
          )),
        }
        self.state.ctrl = None;

        Ok(())
      }
      ControlOperator::BITS => {
        self.state.ctrl = Some(ctrl);
        match target {
          Type2::Typename { ident, .. }
            if is_ident_byte_string_data_type(self.state.cddl, ident)
              || is_ident_uint_data_type(self.state.cddl, ident) =>
          {
            match &self.cbor {
              Value::Bytes(_) | Value::Array(_) => self.visit_type2(controller)?,
              Value::Integer(i) if i128::from(*i) >= 0i128 => self.visit_type2(controller)?,
              _ => self.add_error(format!(
                "{} control can only be matched against a CBOR byte string or uint, got {:?}",
                ctrl, self.cbor,
              )),
            }
          }
          _ => self.add_error(format!(
            ".bits control can only be matched against a byte string data type, got {}",
            target
          )),
        }
        self.state.ctrl = None;

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::CAT => {
        self.state.ctrl = Some(ctrl);

        match cat_operation(self.state.cddl, target, controller, false) {
          Ok(values) => self.visit_computed_alternatives::<T>(&values)?,
          Err(e) => self.add_error(e),
        }

        self.state.ctrl = None;

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::DET => {
        self.state.ctrl = Some(ctrl);

        match cat_operation(self.state.cddl, target, controller, true) {
          Ok(values) => self.visit_computed_alternatives::<T>(&values)?,
          Err(e) => self.add_error(e),
        }

        self.state.ctrl = None;

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::PLUS => self.visit_addition_control::<T>(target, controller),
      #[cfg(feature = "additional-controls")]
      ControlOperator::ABNF => {
        self.state.ctrl = Some(ctrl);

        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match self.cbor {
              Value::Text(_) | Value::Array(_) => {
                let complex_ctrl_result = if let Type2::ParenthesizedType { pt, .. } = controller {
                  Some(abnf_from_complex_controller(self.state.cddl, pt))
                } else if let Type2::Typename { ident, .. } = controller {
                  if let Some(Rule::Type { rule, .. }) = rule_from_ident(self.state.cddl, ident) {
                    match abnf_from_complex_controller(self.state.cddl, &rule.value) {
                      Ok(values) => Some(Ok(values)),
                      Err(_) => None,
                    }
                  } else {
                    None
                  }
                } else {
                  None
                };

                if let Some(result) = complex_ctrl_result {
                  match result {
                    Ok(values) => self.visit_computed_alternatives::<T>(&values)?,
                    Err(e) => self.add_error(e),
                  }
                } else {
                  self.visit_type2(controller)?
                }
              }
              _ => self.add_error(format!(
                ".abnf control can only be matched against a cbor string, got {:?}",
                self.cbor,
              )),
            }
          }
          _ => self.add_error(format!(
            ".abnf can only be matched against string data type, got {}",
            target,
          )),
        }

        self.state.ctrl = None;

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::ABNFB => {
        self.state.ctrl = Some(ctrl);

        match target {
          Type2::Typename { ident, .. }
            if is_ident_byte_string_data_type(self.state.cddl, ident) =>
          {
            match self.cbor {
              Value::Bytes(_) | Value::Array(_) => {
                let complex_ctrl_result = if let Type2::ParenthesizedType { pt, .. } = controller {
                  Some(abnf_from_complex_controller(self.state.cddl, pt))
                } else if let Type2::Typename { ident, .. } = controller {
                  if let Some(Rule::Type { rule, .. }) = rule_from_ident(self.state.cddl, ident) {
                    match abnf_from_complex_controller(self.state.cddl, &rule.value) {
                      Ok(values) => Some(Ok(values)),
                      Err(_) => None,
                    }
                  } else {
                    None
                  }
                } else {
                  None
                };

                if let Some(result) = complex_ctrl_result {
                  match result {
                    Ok(values) => self.visit_computed_alternatives::<T>(&values)?,
                    Err(e) => self.add_error(e),
                  }
                } else {
                  self.visit_type2(controller)?
                }
              }
              _ => self.add_error(format!(
                ".abnfb control can only be matched against cbor bytes, got {:?}",
                self.cbor,
              )),
            }
          }
          _ => self.add_error(format!(
            ".abnfb can only be matched against byte string target data type, got {}",
            target,
          )),
        }

        self.state.ctrl = None;

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::FEATURE => self.visit_feature_control::<T>(target, controller),
      #[cfg(feature = "additional-controls")]
      ControlOperator::B64U => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_b64u_text(target, controller, s, false) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!(
                        "text string \"{}\" does not match .b64u encoded bytes",
                        s
                      ));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".b64u can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".b64u can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::B64C => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_b64c_text(target, controller, s, false) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!(
                        "text string \"{}\" does not match .b64c encoded bytes",
                        s
                      ));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".b64c can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".b64c can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::B64USLOPPY => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_b64u_text(target, controller, s, true) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!(
                        "text string \"{}\" does not match .b64u-sloppy encoded bytes",
                        s
                      ));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".b64u-sloppy can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".b64u-sloppy can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::B64CSLOPPY => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_b64c_text(target, controller, s, true) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!(
                        "text string \"{}\" does not match .b64c-sloppy encoded bytes",
                        s
                      ));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".b64c-sloppy can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".b64c-sloppy can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::HEX => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_hex_text(
                  target,
                  controller,
                  s,
                  crate::validator::control::HexCase::Any,
                ) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!(
                        "text string \"{}\" does not match .hex encoded bytes",
                        s
                      ));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".hex can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".hex can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::HEXLC => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_hex_text(
                  target,
                  controller,
                  s,
                  crate::validator::control::HexCase::Lower,
                ) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!(
                        "text string \"{}\" does not match .hexlc encoded bytes",
                        s
                      ));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".hexlc can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".hexlc can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::HEXUC => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_hex_text(
                  target,
                  controller,
                  s,
                  crate::validator::control::HexCase::Upper,
                ) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!(
                        "text string \"{}\" does not match .hexuc encoded bytes",
                        s
                      ));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".hexuc can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".hexuc can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::B32 => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_b32_text(target, controller, s, false) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!(
                        "text string \"{}\" does not match .b32 encoded bytes",
                        s
                      ));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".b32 can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".b32 can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::H32 => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_b32_text(target, controller, s, true) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!(
                        "text string \"{}\" does not match .h32 encoded bytes",
                        s
                      ));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".h32 can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".h32 can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::B45 => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_b45_text(target, controller, s) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!(
                        "text string \"{}\" does not match .b45 encoded bytes",
                        s
                      ));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".b45 can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".b45 can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::BASE10 => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_base10_text(target, controller, s) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!(
                        "text string \"{}\" does not match .base10 integer format",
                        s
                      ));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".base10 can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".base10 can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::PRINTF => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_printf_text(target, controller, s) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!(
                        "text string \"{}\" does not match .printf format",
                        s
                      ));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".printf can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".printf can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::JSON => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_json_text(target, controller, s) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!("text string \"{}\" does not contain valid JSON", s));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".json can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".json can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
      #[cfg(feature = "additional-controls")]
      ControlOperator::JOIN => {
        match target {
          Type2::Typename { ident, .. } if is_ident_string_data_type(self.state.cddl, ident) => {
            match &self.cbor {
              Value::Text(s) => {
                match crate::validator::control::validate_join_text(
                  target,
                  controller,
                  s,
                  Some(self.state.cddl),
                ) {
                  Ok(is_valid) => {
                    if !is_valid {
                      self.add_error(format!("text string \"{}\" does not match .join result", s));
                    }
                  }
                  Err(e) => self.add_error(e),
                }
              }
              _ => self.add_error(format!(
                ".join can only be matched against CBOR text, got {:?}",
                self.cbor
              )),
            }
          }
          _ => self.add_error(format!(
            ".join can only be matched against string data type, got {}",
            target
          )),
        }

        Ok(())
      }
    }
  }

  fn visit_type2(&mut self, t2: &Type2<'a>) -> visitor::Result<Error<T>> {
    enter_enumeration_value(&mut self.state, t2);
    charge_numeric_probe(&self.numeric_context).map_err(|()| {
      Error::from_validator(
        self,
        "numeric controller candidate work limit exceeded".to_string(),
      )
    })?;
    if matches!(self.state.ctrl, Some(ControlOperator::CBOR)) {
      if let Value::Bytes(b) = &self.cbor {
        let value = decode_cbor(b);
        match value {
          Ok(value) => {
            let current_location = self.state.data_location.clone();
            let mut cv = self.new_child_validator(value);

            cv.state.generic_rules = self.state.generic_rules.clone();
            cv.state.eval_generic_rule = self.state.eval_generic_rule;
            cv.state.is_multi_type_choice = self.state.is_multi_type_choice;
            cv.state.is_multi_group_choice = self.state.is_multi_group_choice;
            cv.state.data_location.push_str(&self.state.data_location);
            cv.state.type_group_name_entry = self.state.type_group_name_entry;
            cv.visit_type2(t2)?;

            if cv.errors.is_empty() {
              self.state.data_location = current_location;
              return Ok(());
            }

            self.errors.append(&mut cv.errors);
          }
          Err(e) => {
            self.add_error(format!("error decoding embedded CBOR, {}", e));
          }
        }
      }

      return Ok(());
    } else if matches!(self.state.ctrl, Some(ControlOperator::CBORSEQ)) {
      if let Value::Bytes(b) = &self.cbor {
        let value = decode_cbor(b);
        match value {
          Ok(Value::Array(_)) => {
            let current_location = self.state.data_location.clone();
            let mut cv = self.new_child_validator(value.unwrap_or(Value::Null));

            cv.state.generic_rules = self.state.generic_rules.clone();
            cv.state.eval_generic_rule = self.state.eval_generic_rule;
            cv.state.is_multi_type_choice = self.state.is_multi_type_choice;
            cv.state.is_multi_group_choice = self.state.is_multi_group_choice;
            cv.state.data_location.push_str(&self.state.data_location);
            cv.state.type_group_name_entry = self.state.type_group_name_entry;
            cv.visit_type2(t2)?;

            if cv.errors.is_empty() {
              self.state.data_location = current_location;
              return Ok(());
            }

            self.errors.append(&mut cv.errors);
          }
          Err(e) => {
            self.add_error(format!("error decoding embedded CBOR, {}", e));
          }
          Ok(v) => self.add_error(format!(
            "embedded CBOR must be a CBOR sequence, got {:?}",
            v
          )),
        }
      }

      return Ok(());
    }

    match t2 {
      Type2::TextValue { value, .. } => self.visit_value(&token::Value::TEXT(value.clone())),
      Type2::Map { group, .. } => match &self.cbor {
        Value::Map(m) => {
          if self.state.is_member_key {
            let current_location = self.state.data_location.clone();

            for (entry_index, (k, v)) in m.iter().enumerate() {
              if !Self::is_unconsumed_map_entry(entry_index, &self.claimed_map_entries) {
                continue;
              }
              let mut cv = self.new_child_validator(k.clone());

              cv.state.generic_rules = self.state.generic_rules.clone();
              cv.state.eval_generic_rule = self.state.eval_generic_rule;
              cv.state.is_multi_type_choice = self.state.is_multi_type_choice;
              cv.state.is_multi_group_choice = self.state.is_multi_group_choice;
              cv.state.data_location.push_str(&self.state.data_location);
              cv.state.type_group_name_entry = self.state.type_group_name_entry;
              cv.visit_type2(t2)?;

              if cv.errors.is_empty() {
                self.object_value = Some(v.clone());
                self.claim_single_map_key(entry_index);
                self.state.data_location = current_location;
                return Ok(());
              }

              self.errors.append(&mut cv.errors);
            }

            return Ok(());
          }

          // Check if this is an empty map schema with non-empty CBOR map
          if group.group_choices.len() == 1
            && group.group_choices[0].group_entries.is_empty()
            && !m.is_empty()
            && !matches!(
              self.state.ctrl,
              Some(ControlOperator::NE) | Some(ControlOperator::DEFAULT)
            )
          {
            self.add_error(format!("expected empty map, got {:?}", self.cbor));
            return Ok(());
          }

          #[allow(clippy::needless_collect)]
          let keys = m.iter().map(|entry| entry.0.clone()).collect::<Vec<_>>();

          // A map-group alternative succeeds only after every physical key is
          // accounted for. This lets an unexpected-key failure retry the next
          // alternative with the original claim state.
          self.visit_group_transactional::<T>(group, Some(&keys))?;

          self.state.is_cut_present = false;
          self.cut_value = None;
          Ok(())
        }
        Value::Array(_) => self.validate_array_items(&ArrayItemToken::Group(group)),
        _ => {
          self.add_error(format!("expected map object {}, got {:?}", t2, self.cbor));
          Ok(())
        }
      },
      Type2::Array { group, .. } => match &self.cbor {
        Value::Array(a) => {
          if group.group_choices.len() == 1
            && group.group_choices[0].group_entries.is_empty()
            && !a.is_empty()
            && !matches!(
              self.state.ctrl,
              Some(ControlOperator::NE) | Some(ControlOperator::DEFAULT)
            )
          {
            self.add_error(format!("expected empty array, got {:?}", self.cbor));
            return Ok(());
          }

          let elems = a.clone();
          let mut ctx = ArraySeqCtx::default();
          let matched = self.seq_match_group::<T>(group, &elems, 0, &mut ctx)?;
          if let Some(reason) = ctx.coverage_limit(matched, elems.len()) {
            self.add_error(reason.into());
          }
          match matched {
            Some(end) if end == elems.len() => (),
            Some(end) => {
              self.add_error(format!(
                "array validation failed: group {} matched the first {} element(s), but the array has {} elements",
                group,
                end,
                elems.len()
              ));
            }
            None => {
              if let Some((idx, errors)) = ctx.best_failure.take() {
                self.errors.extend(errors);
                self.add_error(format!(
                  "array validation failed: element sequence does not match group {} (mismatch at element index {})",
                  group, idx
                ));
              } else {
                self.add_error(format!(
                  "array validation failed: element sequence does not match group {}",
                  group
                ));
              }
            }
          }

          Ok(())
        }
        Value::Map(m) if self.state.is_member_key => {
          let current_location = self.state.data_location.clone();

          for (entry_index, (k, v)) in m.iter().enumerate() {
            if !Self::is_unconsumed_map_entry(entry_index, &self.claimed_map_entries) {
              continue;
            }
            let mut cv = self.new_child_validator(k.clone());

            cv.state.generic_rules = self.state.generic_rules.clone();
            cv.state.eval_generic_rule = self.state.eval_generic_rule;
            cv.state.is_multi_type_choice = self.state.is_multi_type_choice;
            cv.state.is_multi_group_choice = self.state.is_multi_group_choice;
            cv.state.data_location.push_str(&self.state.data_location);
            cv.state.type_group_name_entry = self.state.type_group_name_entry;
            cv.visit_type2(t2)?;

            if cv.errors.is_empty() {
              self.object_value = Some(v.clone());
              self.claim_single_map_key(entry_index);
              self.state.data_location = current_location;
              return Ok(());
            }

            self.errors.append(&mut cv.errors);
          }

          Ok(())
        }
        _ => {
          self.add_error(format!("expected array type, got {:?}", self.cbor));
          Ok(())
        }
      },
      Type2::ChoiceFromGroup {
        ident,
        generic_args,
        ..
      } => {
        if let Some(ga) = generic_args {
          if let Some(rule) = enumeration_rule_from_ident(self.state.cddl, ident) {
            return self.validate_generic_instantiation(ident, ga, rule, true);
          }
        }

        if enumeration_rule_from_ident(self.state.cddl, ident).is_none() {
          self.add_error(format!(
            "rule {} must be a group rule to turn it into a choice",
            ident
          ));
          return Ok(());
        }

        self.state.is_group_to_choice_enum = true;
        self.visit_identifier(ident)?;
        self.state.is_group_to_choice_enum = false;

        Ok(())
      }
      Type2::ChoiceFromInlineGroup { group, .. } => {
        self.state.is_group_to_choice_enum = true;
        self.visit_group(group)?;
        self.state.is_group_to_choice_enum = false;
        Ok(())
      }
      Type2::Typename {
        ident,
        generic_args,
        ..
      } => {
        if let Some(ga) = generic_args {
          if let Some(rule) = rule_from_ident(self.state.cddl, ident) {
            return self.validate_generic_instantiation(
              ident,
              ga,
              rule,
              self.state.is_group_to_choice_enum,
            );
          }
        }

        self.visit_identifier(ident)
      }
      Type2::IntValue { value, .. } => self.visit_value(&token::Value::INT(*value)),
      Type2::UintValue { value, .. } => self.visit_value(&token::Value::UINT(*value)),
      Type2::FloatValue { value, .. } => self.visit_value(&token::Value::FLOAT(*value)),
      Type2::UTF8ByteString { value, .. } => {
        self.visit_value(&token::Value::BYTE(ByteValue::UTF8(value.clone())))
      }
      Type2::B16ByteString { value, .. } => {
        self.visit_value(&token::Value::BYTE(ByteValue::B16(value.clone())))
      }
      Type2::B64ByteString { value, .. } => {
        self.visit_value(&token::Value::BYTE(ByteValue::B64(value.clone())))
      }
      Type2::ParenthesizedType { pt, .. } => self.visit_type(pt),
      Type2::Unwrap {
        ident,
        generic_args,
        ..
      } => {
        if let Some(operand) = inline_unwrap_operand(ident, generic_args.as_ref()) {
          let resolved = MapUnwrap::keep_limit(self.map_unwrap_budget.work.resolve(
            self.state.cddl,
            ident,
            std::slice::from_ref(operand),
            MapUnwrapMode::Value,
          ))
          .map_err(|reason| Error::from_validator(self, reason.into()))?;
          if let Some(value) = &resolved.value {
            let before = self.errors.len();
            self.visit_type(value)?;
            if let Some(reason) = resolved.limit.filter(|_| self.errors.len() > before) {
              self.add_error(reason.into());
            }
            return Ok(());
          }
          if let Some(reason) = resolved.limit {
            self.add_error(reason.into());
            return Ok(());
          }
        }
        // Per
        // https://github.com/w3c/did-spec-registries/pull/138#issuecomment-719739215,
        // strip tag and validate underlying type
        if let Some(Type2::TaggedData { t, .. }) = tag_from_token(&lookup_ident(ident.ident)) {
          return self.visit_type(&t);
        }

        if let Some(ga) = generic_args {
          if let Some(rule) = unwrap_rule_from_ident(self.state.cddl, ident) {
            return self.validate_generic_instantiation::<T>(ident, ga, rule, false);
          }
        }

        if let Some(rule) = unwrap_rule_from_ident(self.state.cddl, ident) {
          return self.visit_named_rule_path(ident, |validator| validator.visit_rule(rule));
        }

        self.add_error(format!(
          "cannot unwrap identifier {}, rule not found",
          ident
        ));

        Ok(())
      }
      Type2::TaggedData { tag, t, .. } => match &self.cbor {
        Value::Tag(actual_tag, value) => {
          if let Some(tag_constraint) = tag {
            // For literal tag constraints, check the value matches
            if let Some(expected_tag) = tag_constraint.as_literal() {
              if expected_tag != *actual_tag {
                self.add_error(format!(
                  "expected tagged data #6.{}({}), got {:?}",
                  expected_tag, t, self.cbor
                ));
                return Ok(());
              }
            } else {
              // For type expression constraints, we would need to evaluate the type
              // For now, accept any tag value (this could be enhanced later)
            }
          } else if *actual_tag > 0 {
            self.add_error(format!(
              "expected tagged data #6({}), got {:?}",
              t, self.cbor
            ));
            return Ok(());
          }

          let mut cv = self.new_child_validator(value.as_ref().clone());

          cv.state.generic_rules = self.state.generic_rules.clone();
          cv.state.eval_generic_rule = self.state.eval_generic_rule;
          cv.state.is_multi_type_choice = self.state.is_multi_type_choice;
          cv.state.is_multi_group_choice = self.state.is_multi_group_choice;
          cv.state.data_location.push_str(&self.state.data_location);
          cv.state.type_group_name_entry = self.state.type_group_name_entry;
          cv.numeric_context = self.numeric_context.candidate();
          cv.state.data_location.push_str("/tag");
          cv.visit_type(t)?;

          self.errors.append(&mut cv.errors);
          Ok(())
        }
        Value::Array(_) => self.validate_array_items(&ArrayItemToken::TaggedData(t2)),
        _ => {
          if let Some(tag) = tag {
            self.add_error(format!(
              "expected tagged data #6.{}({}), got {:?}",
              tag, t, self.cbor
            ));
          } else {
            self.add_error(format!(
              "expected tagged data #6({}), got {:?}",
              t, self.cbor
            ));
          }

          Ok(())
        }
      },
      Type2::DataMajorType { mt, constraint, .. } => match &self.cbor {
        Value::Integer(i) => {
          match mt {
            0u8 => match constraint {
              Some(c) => {
                if let Some(literal_val) = c.as_literal() {
                  if i128::from(*i) == literal_val as i128 && i128::from(*i) >= 0i128 {
                    return Ok(());
                  }
                }
                self.add_error(format!(
                  "expected uint data type with constraint {} (#{}.{}), got {:?}",
                  c, mt, c, self.cbor
                ));
                return Ok(());
              }
              _ => {
                if i128::from(*i).is_negative() {
                  self.add_error(format!(
                    "expected uint data type (#{}), got {:?}",
                    mt, self.cbor
                  ));
                  return Ok(());
                }
              }
            },
            1u8 => match constraint {
              Some(c) => {
                if let Some(literal_val) = c.as_literal() {
                  if i128::from(*i) == 0i128 - literal_val as i128 {
                    return Ok(());
                  }
                }
                self.add_error(format!(
                  "expected nint type with constraint {} (#{}.{}), got {:?}",
                  c, mt, c, self.cbor
                ));
                return Ok(());
              }
              _ => {
                if i128::from(*i) >= 0i128 {
                  self.add_error(format!(
                    "expected nint data type (#{}), got {:?}",
                    mt, self.cbor
                  ));
                  return Ok(());
                }
              }
            },
            _ => self.add_error(format!(
              "expected major type {} with constraint {:?}, got {:?}",
              mt, constraint, self.cbor
            )),
          }

          Ok(())
        }
        Value::Bytes(b) => {
          match mt {
            2u8 => match constraint {
              Some(c) if c.is_literal(b.len() as u64) => return Ok(()),
              Some(c) => self.add_error(format!(
                "expected byte string type with constraint {} (#{}.{}), got {:?}",
                c, mt, c, self.cbor
              )),
              _ => return Ok(()),
            },
            _ => self.add_error(format!(
              "expected major type {} with constraint {:?}, got {:?}",
              mt, constraint, self.cbor
            )),
          }

          Ok(())
        }
        Value::Text(t) => {
          match mt {
            3u8 => match constraint {
              Some(c) if c.is_literal(t.len() as u64) => return Ok(()),
              Some(c) => self.add_error(format!(
                "expected text string type with constraint {} (#{}.{}), got {:?}",
                c, mt, c, self.cbor
              )),
              _ => return Ok(()),
            },
            _ => self.add_error(format!(
              "expected major type {} with constraint {:?}, got {:?}",
              mt, constraint, self.cbor
            )),
          }

          Ok(())
        }
        Value::Array(a) => {
          match mt {
            4u8 => match constraint {
              Some(c) if c.is_literal(a.len() as u64) => return Ok(()),
              Some(c) => self.add_error(format!(
                "expected array type with constraint {} (#{}.{}), got {:?}",
                c, mt, c, self.cbor
              )),
              _ => return Ok(()),
            },
            _ => self.add_error(format!(
              "expected major type {} with constraint {:?}, got {:?}",
              mt, constraint, self.cbor
            )),
          }

          Ok(())
        }
        Value::Map(m) => {
          match mt {
            5u8 => match constraint {
              Some(c) if c.is_literal(m.len() as u64) => return Ok(()),
              Some(c) => self.add_error(format!(
                "expected map type with constraint {} (#{}.{}), got {:?}",
                c, mt, c, self.cbor
              )),
              _ => return Ok(()),
            },
            _ => self.add_error(format!(
              "expected major type {} with constraint {:?}, got {:?}",
              mt, constraint, self.cbor
            )),
          }

          Ok(())
        }
        Value::Float(_f) => {
          match mt {
            7u8 => match constraint {
              Some(_c) => {
                // Float values don't match specific simple value constraints like #7.32
                // They only match the general #7 (no constraint)
                self.add_error(format!(
                  "expected simple value with constraint {} (#{}.{}), got {:?}",
                  _c, mt, _c, self.cbor
                ));
                return Ok(());
              }
              _ => return Ok(()),
            },
            _ => self.add_error(format!(
              "expected major type {} with constraint {:?}, got {:?}",
              mt, constraint, self.cbor
            )),
          }

          Ok(())
        }
        Value::Bool(b) => {
          match mt {
            7u8 => match constraint {
              Some(c) => {
                let expected = if *b { 21u64 } else { 20u64 };
                if c.is_literal(expected) {
                  return Ok(());
                }
                self.add_error(format!(
                  "expected simple value with constraint {} (#{}.{}), got {:?}",
                  c, mt, c, self.cbor
                ));
                return Ok(());
              }
              _ => return Ok(()),
            },
            _ => self.add_error(format!(
              "expected major type {} with constraint {:?}, got {:?}",
              mt, constraint, self.cbor
            )),
          }

          Ok(())
        }
        Value::Null => {
          match mt {
            7u8 => match constraint {
              Some(c) => {
                if c.is_literal(22u64) {
                  return Ok(());
                }
                self.add_error(format!(
                  "expected simple value with constraint {} (#{}.{}), got {:?}",
                  c, mt, c, self.cbor
                ));
                return Ok(());
              }
              _ => return Ok(()),
            },
            _ => self.add_error(format!(
              "expected major type {} with constraint {:?}, got {:?}",
              mt, constraint, self.cbor
            )),
          }

          Ok(())
        }
        Value::Simple(s) => {
          match mt {
            7u8 => match constraint {
              Some(c) => {
                if c.is_literal(*s as u64) {
                  return Ok(());
                }
                self.add_error(format!(
                  "expected simple value with constraint {} (#{}.{}), got simple({})",
                  c, mt, c, s
                ));
                return Ok(());
              }
              _ => return Ok(()),
            },
            _ => self.add_error(format!(
              "expected major type {} with constraint {:?}, got simple({})",
              mt, constraint, s
            )),
          }

          Ok(())
        }
        _ => {
          if let Some(constraint) = constraint {
            self.add_error(format!(
              "expected major type #{}.{}, got {:?}",
              mt, constraint, self.cbor
            ));
          } else {
            self.add_error(format!("expected major type #{}, got {:?}", mt, self.cbor));
          }

          Ok(())
        }
      },
      #[cfg(feature = "ast-span")]
      Type2::Any { .. } => Ok(()),
      #[cfg(not(feature = "ast-span"))]
      Type2::Any {} => Ok(()),
    }
  }

  fn visit_identifier(&mut self, ident: &Identifier<'a>) -> visitor::Result<Error<T>> {
    if let Some(arg) = generic_argument_for_ident(&self.state, ident) {
      let marker = numeric_recursion_marker(&self.state, &self.numeric_context, "#param", ident)
        .ok_or_else(|| {
          Error::from_validator(
            self,
            "generic binding resolution limit exceeded".to_string(),
          )
        })?;
      if !self.state.visited_rules.insert(marker.clone()) {
        return self.record_numeric_cycle(
          &marker,
          format!("Recursive generic binding detected: {}", ident),
        );
      }
      let result = self.visit_type1(&arg);
      self.state.visited_rules.remove(&marker);
      return result;
    }

    // self.state.is_colon_shortcut_present is only true when the ident is part of a
    // member key
    if !self.state.is_colon_shortcut_present {
      if let Some(r) = evaluation_rule_from_ident(&self.state, ident) {
        return self.visit_named_rule_path(ident, |validator| validator.visit_rule(r));
      }

      // A name may consist entirely of `/=` definitions (RFC 8610 Section
      // 2.2.2). Such a choice has no base rule for `rule_from_ident` to find.
      if !type_choice_types_from_ident(self.state.cddl, ident).is_empty() {
        return self
          .visit_named_rule_path(ident, |validator| validator.visit_named_type_choice(ident));
      }
    }

    if is_ident_any_type(self.state.cddl, ident) {
      // As a member key, `any` must consume map entries rather than
      // short-circuit, otherwise `* any => any` leaves the remaining keys
      // unvalidated and the closed-map check rejects them. Fall through to
      // the map handling below
      if !(self.state.is_member_key && matches!(&self.cbor, Value::Map(_))) {
        return Ok(());
      }
    }

    // Special case for array values - check if we're in an array context and this
    // is a reference to another array type
    if let Value::Array(_) = &self.cbor {
      if let Some(Rule::Type { rule, .. }) = rule_from_ident(self.state.cddl, ident) {
        for tc in rule.value.type_choices.iter() {
          if let Type2::Array { .. } = &tc.type1.type2 {
            return self.visit_type_choice(tc);
          }
        }
      }
    }

    // Preserve the semantic checks for dates/time and base64url. Other tagged
    // prelude leaves use their declared tag and payload type.
    let token = lookup_ident(ident.ident);
    if let Some(result) = self.visit_structural_prelude::<T>(&token) {
      return result;
    }

    match &self.cbor {
      Value::Null if is_ident_null_data_type(self.state.cddl, ident) => Ok(()),
      Value::Simple(23) if matches!(token, Token::UNDEFINED) => Ok(()),
      Value::Bytes(_) if is_ident_byte_string_data_type(self.state.cddl, ident) => Ok(()),
      Value::Bool(b) => {
        if is_ident_bool_data_type(self.state.cddl, ident) {
          return Ok(());
        }

        if ident_matches_bool_value(self.state.cddl, ident, *b) {
          return Ok(());
        }

        self.add_error(format!("expected type {}, got {:?}", ident, self.cbor));
        Ok(())
      }
      Value::Integer(i) => {
        if numeric_ident_matches_cbor_value(self.state.cddl, ident, &self.cbor) {
          Ok(())
        } else if is_ident_time_data_type(self.state.cddl, ident) {
          if !super::valid_time_integer(i128::from(*i)) {
            let i = *i;
            self.add_error(format!(
              "expected time data type, invalid UNIX timestamp {:?}",
              i,
            ));
          }

          Ok(())
        } else {
          self.add_error(format!("expected type {}, got {:?}", ident, self.cbor));
          Ok(())
        }
      }
      Value::Float(f) => {
        if numeric_ident_matches_cbor_value(self.state.cddl, ident, &self.cbor) {
          Ok(())
        } else if is_ident_time_data_type(self.state.cddl, ident) {
          if !super::valid_time_float(*f) {
            let f = *f;
            self.add_error(format!(
              "expected time data type, invalid UNIX timestamp {:?}",
              f,
            ));
          }

          Ok(())
        } else {
          self.add_error(format!("expected type {}, got {:?}", ident, self.cbor));
          Ok(())
        }
      }
      Value::Text(s) => {
        if is_ident_uri_data_type(self.state.cddl, ident) {
          if let Err(e) = uriparse::URI::try_from(&**s) {
            self.add_error(format!("expected URI data type, decoding error: {}", e));
          }
        } else if is_ident_b64url_data_type(self.state.cddl, ident) {
          self.add_error("expected b64url tag 33 with a text payload".into());
        } else if is_ident_tdate_data_type(self.state.cddl, ident) {
          if !super::valid_tdate(s) {
            self.add_error(
              "expected tdate data type, invalid RFC 3339 timestamp or outside the supported timestamp range"
                .into(),
            );
          }
        } else if is_ident_string_data_type(self.state.cddl, ident) {
          return Ok(());
        } else {
          self.add_error(format!("expected type {}, got {:?}", ident, self.cbor));
        }

        Ok(())
      }
      Value::Tag(tag, value) => {
        if is_ident_b64url_data_type(self.state.cddl, ident) {
          self.validate_base64_url_tag();
          return Ok(());
        }
        if has_bignum_domain(self.state.cddl, ident) {
          if !is_bignum_value(self.state.cddl, ident, &self.cbor) {
            self.add_error(format!("expected type {}, got {:?}", ident, self.cbor));
          }
          return Ok(());
        }

        match *tag {
          0 => {
            if is_ident_tdate_data_type(self.state.cddl, ident) {
              if let Value::Text(value) = value.as_ref() {
                if !super::valid_tdate(value) {
                  self.add_error(
                    "expected tdate data type, invalid RFC 3339 timestamp or outside the supported timestamp range"
                      .into(),
                  );
                }
              } else {
                self.add_error(format!("expected type {}, got {:?}", ident, self.cbor));
              }
            } else {
              self.add_error(format!("expected type {}, got {:?}", ident, self.cbor));
            }
          }
          1 => {
            if is_ident_time_data_type(self.state.cddl, ident) {
              if let Value::Integer(value) = *value.as_ref() {
                if !super::valid_time_integer(i128::from(value)) {
                  self.add_error(format!(
                    "expected time data type, invalid UNIX timestamp {:?}",
                    self.cbor
                  ));
                }
              } else if let Value::Float(value) = value.as_ref() {
                if !super::valid_time_float(*value) {
                  self.add_error(format!(
                    "expected time data type, invalid UNIX timestamp {:?}",
                    self.cbor
                  ));
                }
              } else {
                self.add_error(format!("expected type {}, got {:?}", ident, self.cbor));
              }
            } else {
              self.add_error(format!("expected type {}, got {:?}", ident, self.cbor));
            }
          }
          _ => self.add_error(format!("expected type {}, got {:?}", ident, self.cbor)),
        }

        Ok(())
      }
      Value::Array(_) => self.validate_array_items(&ArrayItemToken::Identifier(ident)),
      Value::Map(m) => {
        // `?` permits the entry to be absent (RFC 8610 §3.2), so a failure to
        // find a matching entry key is not an error for an optional entry
        let entry_optional = matches!(&self.state.occurrence, Some(Occur::Optional { .. }));
        match &self.state.occurrence {
          #[cfg(feature = "ast-span")]
          Some(Occur::Optional { .. }) | None => {
            if !self.validating_value {
              let entries = m.clone();
              if let Some(entry) = self.find_single_map_entry(&entries, ident) {
                if !self.claim_single_map_entry(entry, entry_optional) && !entry_optional {
                  self.add_error(format!("map requires entry key of type {}", ident));
                }
                return Ok(());
              }
            }

            if token::lookup_ident(ident.ident)
              .in_standard_prelude()
              .is_some()
            {
              self.add_error(format!(
                "expected object value of type {}, got object",
                ident.ident
              ));
              return Ok(());
            }

            self.visit_value(&token::Value::TEXT(ident.ident.into()))
          }
          #[cfg(not(feature = "ast-span"))]
          Some(Occur::Optional {}) | None => {
            if !self.validating_value {
              let entries = m.clone();
              if let Some(entry) = self.find_single_map_entry(&entries, ident) {
                if !self.claim_single_map_entry(entry, entry_optional) && !entry_optional {
                  self.add_error(format!("map requires entry key of type {}", ident));
                }
                return Ok(());
              }
            }

            if token::lookup_ident(ident.ident)
              .in_standard_prelude()
              .is_some()
            {
              self.add_error(format!(
                "expected object value of type {}, got object",
                ident.ident
              ));
              return Ok(());
            }

            self.visit_value(&token::Value::TEXT(ident.ident.into()))
          }
          Some(_) => {
            // Relay every unconsumed key-domain candidate to the group entry.
            // It applies the value type provisionally and commits only
            // complete pair matches, up to any occurrence upper bound.
            let claimed_entries = &self.claimed_map_entries;
            let matches = if is_ident_any_type(self.state.cddl, ident) {
              Some(Self::collect_unconsumed_map_entries_matching(
                m,
                claimed_entries,
                |_| true,
              ))
            } else if is_ident_string_data_type(self.state.cddl, ident) {
              Some(Self::collect_unconsumed_map_entries_matching(
                m,
                claimed_entries,
                |key| matches!(key, Value::Text(_)),
              ))
            } else if ident_numeric_kind(self.state.cddl, ident).is_some() {
              let cddl = self.state.cddl;
              Some(Self::collect_unconsumed_map_entries_matching(
                m,
                claimed_entries,
                |key| {
                  numeric_ident_matches_cbor_value(cddl, ident, key)
                    || is_bignum_value(cddl, ident, key)
                },
              ))
            } else if is_ident_bool_data_type(self.state.cddl, ident) {
              Some(Self::collect_unconsumed_map_entries_matching(
                m,
                claimed_entries,
                |key| matches!(key, Value::Bool(_)),
              ))
            } else if is_ident_byte_string_data_type(self.state.cddl, ident) {
              Some(Self::collect_unconsumed_map_entries_matching(
                m,
                claimed_entries,
                |key| matches!(key, Value::Bytes(_)),
              ))
            } else if is_ident_null_data_type(self.state.cddl, ident) {
              Some(Self::collect_unconsumed_map_entries_matching(
                m,
                claimed_entries,
                |key| matches!(key, Value::Null),
              ))
            } else if matches!(token, Token::UNDEFINED) {
              Some(Self::collect_unconsumed_map_entries_matching(
                m,
                claimed_entries,
                |key| matches!(key, Value::Simple(23)),
              ))
            } else if is_ident_bignum_data_type(self.state.cddl, ident) {
              let cddl = self.state.cddl;
              Some(Self::collect_unconsumed_map_entries_matching(
                m,
                claimed_entries,
                |key| is_bignum_value(cddl, ident, key),
              ))
            } else {
              None
            };

            if let Some(map_entry_candidates) = matches {
              self.map_entry_candidates = Some(MapEntryCandidates {
                indices: map_entry_candidates,
                retry_assignment: false,
                incomplete: None,
              });
              return Ok(());
            }

            if token::lookup_ident(ident.ident)
              .in_standard_prelude()
              .is_some()
            {
              self.add_error(format!(
                "expected object value of type {}, got object",
                ident.ident
              ));
              return Ok(());
            }

            self.visit_value(&token::Value::TEXT(ident.ident.into()))
          }
        }
      }
      _ => {
        if let Some(cut_value) = self.cut_value.take() {
          self.add_error(format!(
            "cut present for member key {}. expected type {}, got {:?}",
            cut_value, ident, self.cbor
          ));
        } else {
          self.add_error(format!("expected type {}, got {:?}", ident, self.cbor));
        }
        Ok(())
      }
    }
  }

  fn visit_value_member_key_entry(
    &mut self,
    entry: &ValueMemberKeyEntry<'a>,
  ) -> visitor::Result<Error<T>> {
    // These fields only relay a key visitor's result to this group entry.
    // Clear unexpected leftovers defensively in release builds while making
    // the entry-lifetime invariant visible during development.
    debug_assert!(self.map_entry_candidates.is_none());
    debug_assert!(self.object_value.is_none());
    self.map_entry_candidates = None;
    self.object_value = None;

    if let Some(occur) = &entry.occur {
      self.visit_occurrence(occur)?;
    }

    let entry_error_count = self.errors.len();
    let current_location = self.state.data_location.clone();
    self.active_single_entry_claim = None;

    let (entry_claim_position, map_entry_candidates, object_value) =
      if let Some(mk) = &entry.member_key {
        let error_count = self.errors.len();
        self.state.is_member_key = true;
        let member_key_result = self.visit_memberkey(mk);
        self.state.is_member_key = false;
        let entry_claim_position = self.active_single_entry_claim.take();

        // Consume both possible key-to-value relay paths before any exit,
        // including a visitor error or a key/occurrence validation failure.
        let map_entry_candidates = self.map_entry_candidates.take();
        let object_value = self.object_value.take();
        member_key_result?;

        // Move to next entry if member key validation fails
        if self.errors.len() != error_count {
          self.state.advance_to_next_entry = true;
          return Ok(());
        }

        (entry_claim_position, map_entry_candidates, object_value)
      } else {
        (None, None, None)
      };

    if entry.member_key.is_some()
      && map_entry_candidates.is_none()
      && object_value.is_none()
      && entry
        .occur
        .as_ref()
        .is_some_and(|occur| matches!(occur.occur, Occur::Optional { .. }))
    {
      // A member-key visitor that found no available pair takes the optional
      // entry's zero-width path. Do this before the entry value is visited so
      // the value cannot be evaluated against the enclosing map merely to
      // discover the miss (RFC 8610 §3.2).
      self.state.occurrence = None;
      self.state.advance_to_next_entry = true;
      return Ok(());
    }

    if let Some(candidates) = map_entry_candidates {
      debug_assert!(object_value.is_none());
      return self.validate_member_candidate_values::<T>(entry, candidates, current_location);
    }

    if let Some(v) = object_value {
      let mut cv = self.new_child_validator(v);

      cv.state.generic_rules = self.state.generic_rules.clone();
      cv.state.eval_generic_rule = self.state.eval_generic_rule;
      cv.state.is_multi_type_choice = self.state.is_multi_type_choice;
      cv.state.is_multi_group_choice = self.state.is_multi_group_choice;
      cv.state.data_location.push_str(&self.state.data_location);
      cv.state.type_group_name_entry = self.state.type_group_name_entry;
      cv.visit_type(&entry.entry_type)?;

      self.state.data_location = current_location;

      let value_valid = cv.errors.is_empty();
      self.errors.append(&mut cv.errors);

      // Key selection is necessarily earlier than value validation. If the
      // selected pair fails, another one-to-one assignment of the direct
      // claims can still validate. Search that assignment transactionally
      // before retaining this error.
      if !value_valid && !self.probing_single_entry_assignment {
        if let Some(claim_position) = entry_claim_position.filter(|_| {
          !matches!(
            entry.member_key,
            Some(MemberKey::Type1 { is_cut: true, .. })
          )
        }) {
          let generic_context = self.current_generic_evaluation_context();
          if self.try_reassign_failed_single_entries::<T>(claim_position, entry, generic_context)? {
            self.errors.truncate(entry_error_count);
          } else if entry
            .occur
            .as_ref()
            .is_some_and(|occur| matches!(occur.occur, Occur::Optional { .. }))
            && !Self::member_key_has_cut(entry)
          {
            // An optional entry without a cut matches a complete key/value
            // pair, not the key alone (RFC 8610 §3.5.4). If its selected
            // value fails and no alternative assignment works, leave the
            // pair available to a later member and take the zero-width path.
            let index = self.single_entry_claims[claim_position].entry_index;
            if let Some(reason) = first_map_unwrap_limit(&self.errors[entry_error_count..]) {
              self.map_pair_limits.entry(index).or_insert(reason);
            }
            self.remove_single_map_entry_claim(claim_position);
            self.errors.truncate(entry_error_count);
            self.state.advance_to_next_entry = true;
          }
        }
      }

      if self.errors.len() == entry_error_count {
        if let Some(claim) = entry_claim_position
          .and_then(|claim_position| self.single_entry_claims.get_mut(claim_position))
        {
          claim.entry = Some(entry.clone());
        }
      }

      if entry.occur.is_some() {
        self.state.occurrence = None;
      }

      return Ok(());
    }

    if !self.state.advance_to_next_entry {
      self.visit_type(&entry.entry_type)
    } else {
      Ok(())
    }
  }

  fn visit_type_groupname_entry(
    &mut self,
    entry: &TypeGroupnameEntry<'a>,
  ) -> visitor::Result<Error<T>> {
    let group_choice_alternates = group_choice_alternates_from_ident(self.state.cddl, &entry.name);
    if entry.name.socket == Some(SocketPlug::GROUP)
      && group_choice_alternates.is_empty()
      && rule_from_ident(self.state.cddl, &entry.name).is_none()
    {
      // An unplugged socket has no matching alternatives (RFC 8610 §3.9).
      // Only an occurrence allowing zero matches can skip it.
      if occurrence_bounds(entry.occur.as_ref().map(|o| o.occur)).0 > 0 {
        self.add_error("undefined group socket requires zero occurrences".into());
      }
      return Ok(());
    }

    let repeating_member = self.repeating_named_map_member(entry);
    self.state.type_group_name_entry = Some(entry.name.ident);

    if let Some(ga) = &entry.generic_args {
      if let Some(rule) = rule_from_ident(self.state.cddl, &entry.name) {
        return self.visit_generic_group_reference(entry, ga, rule, repeating_member);
      }
    }

    if let Some(member) = repeating_member {
      let result = self.visit_repeating_map_member(member, entry.occur.as_ref());
      self.state.type_group_name_entry = None;
      return result;
    }

    if !group_choice_alternates.is_empty() {
      self.state.is_multi_group_choice = true;
    }

    if self.visit_incremental_group_reference::<T>(entry, &group_choice_alternates)? {
      return Ok(());
    }

    walk_type_groupname_entry(self, entry)?;
    self.state.type_group_name_entry = None;

    Ok(())
  }

  fn visit_group_entry(&mut self, entry: &GroupEntry<'a>) -> visitor::Result<Error<T>> {
    let expanded = instantiated_group_entry(&self.state, entry).map_err(|()| {
      Error::from_validator(self, "generic group expansion limit exceeded".to_string())
    })?;
    let Some(expanded) = expanded else {
      return self.visit_closed_group_entry(entry);
    };
    let previous = self.state.eval_generic_rule.take();
    let result = self.visit_closed_group_entry(&expanded);
    self.state.eval_generic_rule = previous;
    result
  }

  fn visit_inline_group_entry(
    &mut self,
    occur: Option<&Occurrence<'a>>,
    g: &Group<'a>,
  ) -> visitor::Result<Error<T>> {
    let (min, max) = occurrence_bounds(occur.map(|o| o.occur));
    if !matches!(self.cbor, Value::Map(_)) || !uses_map_group_repetition(&self.state, g, min, max) {
      return walk_inline_group_entry(self, occur, g);
    }
    if let (Some(occurrence), Some(member)) = (
      occur.filter(|_| max.is_none()),
      self.single_batchable_map_member(g, None),
    ) {
      return self.visit_repeating_map_member(member, Some(occurrence));
    }
    self.visit_repeatable_inline_map_group(g, min, max)
  }

  fn visit_memberkey(&mut self, mk: &MemberKey<'a>) -> visitor::Result<Error<T>> {
    match mk {
      MemberKey::Type1 { is_cut, .. } => {
        self.state.is_cut_present = *is_cut;
        walk_memberkey(self, mk)?;
        self.state.is_cut_present = false;
      }
      MemberKey::Bareword { .. } => {
        self.state.is_colon_shortcut_present = true;
        walk_memberkey(self, mk)?;
        self.state.is_colon_shortcut_present = false;
      }
      _ => return walk_memberkey(self, mk),
    }

    Ok(())
  }

  fn visit_value(&mut self, value: &token::Value<'a>) -> visitor::Result<Error<T>> {
    if !self.controller_value_matches_domains::<T>(value)? {
      return Ok(());
    }
    let error: Option<String> = match &self.cbor {
      Value::Integer(i) => match value {
        token::Value::INT(v) => match &self.state.ctrl {
          Some(ControlOperator::NE) | Some(ControlOperator::DEFAULT)
            if i128::from(*i) != *v as i128 =>
          {
            None
          }
          Some(ControlOperator::LT) if i128::from(*i) < *v as i128 => None,
          Some(ControlOperator::LE) if i128::from(*i) <= *v as i128 => None,
          Some(ControlOperator::GT) if i128::from(*i) > *v as i128 => None,
          Some(ControlOperator::GE) if i128::from(*i) >= *v as i128 => None,
          #[cfg(feature = "additional-controls")]
          Some(ControlOperator::PLUS) => {
            if i128::from(*i) == *v as i128 {
              None
            } else {
              Some(format!("expected computed .plus value {}, got {:?}", v, i))
            }
          }
          #[cfg(feature = "additional-controls")]
          None | Some(ControlOperator::FEATURE) => {
            if i128::from(*i) == *v as i128 {
              None
            } else {
              Some(format!("expected value {}, got {:?}", v, i))
            }
          }
          #[cfg(not(feature = "additional-controls"))]
          None => {
            if i128::from(*i) == *v as i128 {
              None
            } else {
              Some(format!("expected value {}, got {:?}", v, i))
            }
          }
          _ => Some(format!(
            "expected value {} {}, got {:?}",
            self.state.ctrl.unwrap(),
            v,
            i
          )),
        },
        token::Value::UINT(v) => match &self.state.ctrl {
          Some(ControlOperator::NE) | Some(ControlOperator::DEFAULT)
            if i128::from(*i) != *v as i128 =>
          {
            None
          }
          Some(ControlOperator::LT) if i128::from(*i) < *v as i128 => None,
          Some(ControlOperator::LE) if i128::from(*i) <= *v as i128 => None,
          Some(ControlOperator::GT) if i128::from(*i) > *v as i128 => None,
          Some(ControlOperator::GE) if i128::from(*i) >= *v as i128 => None,
          Some(ControlOperator::SIZE) => match 256i128.checked_pow(*v as u32) {
            Some(n) if i128::from(*i) < n => None,
            _ => Some(format!("expected value .size {}, got {:?}", v, i)),
          },
          Some(ControlOperator::BITS) => {
            if let Some(sv) = 1u32.checked_shl(*v as u32) {
              if (i128::from(*i) & sv as i128) != 0 {
                None
              } else {
                Some(format!("expected uint .bits {}, got {:?}", v, i))
              }
            } else {
              Some(format!("expected uint .bits {}, got {:?}", v, i))
            }
          }
          #[cfg(feature = "additional-controls")]
          Some(ControlOperator::PLUS) => {
            if i128::from(*i) == *v as i128 {
              None
            } else {
              Some(format!("expected computed .plus value {}, got {:?}", v, i))
            }
          }
          #[cfg(feature = "additional-controls")]
          None | Some(ControlOperator::FEATURE) => {
            if i128::from(*i) == *v as i128 {
              None
            } else {
              Some(format!("expected value {}, got {:?}", v, i))
            }
          }
          #[cfg(not(feature = "additional-controls"))]
          None => {
            if i128::from(*i) == *v as i128 {
              None
            } else {
              Some(format!("expected value {}, got {:?}", v, i))
            }
          }
          _ => Some(format!(
            "expected value {} {}, got {:?}",
            self.state.ctrl.unwrap(),
            v,
            i
          )),
        },

        _ => Some(format!("expected {}, got {:?}", value, i)),
      },
      Value::Float(f) => match value {
        token::Value::FLOAT(v) => match &self.state.ctrl {
          Some(ControlOperator::NE) | Some(ControlOperator::DEFAULT) if f != v => None,
          Some(ControlOperator::LT) if *f < *v => None,
          Some(ControlOperator::LE) if *f <= *v => None,
          Some(ControlOperator::GT) if *f > *v => None,
          Some(ControlOperator::GE) if *f >= *v => None,
          #[cfg(feature = "additional-controls")]
          Some(ControlOperator::PLUS) => {
            if *f == *v {
              None
            } else {
              Some(format!("expected computed .plus value {}, got {:?}", v, f))
            }
          }
          #[cfg(feature = "additional-controls")]
          None | Some(ControlOperator::FEATURE) => {
            if f == v {
              None
            } else {
              Some(format!("expected value {}, got {:?}", v, f))
            }
          }
          #[cfg(not(feature = "additional-controls"))]
          None => {
            if f == v {
              None
            } else {
              Some(format!("expected value {}, got {:?}", v, f))
            }
          }
          _ => Some(format!(
            "expected value {} {}, got {:?}",
            self.state.ctrl.unwrap(),
            v,
            f
          )),
        },
        _ => Some(format!("expected {}, got {:?}", value, f)),
      },
      Value::Text(s) => match value {
        token::Value::TEXT(t) => match &self.state.ctrl {
          Some(ControlOperator::NE) | Some(ControlOperator::DEFAULT) => {
            if s != t {
              None
            } else {
              Some(format!("expected {} .ne to \"{}\"", value, s))
            }
          }
          Some(ControlOperator::REGEXP) => {
            let re = regex::Regex::new(
              &format_regex(t)
                .ok_or_else(|| Error::from_validator(self, "malformed regex".to_string()))?,
            )
            .map_err(|e| Error::from_validator(self, e.to_string()))?;

            if re.is_match(s) {
              None
            } else {
              Some(format!("expected \"{}\" to match regex \"{}\"", s, t))
            }
          }
          Some(ControlOperator::PCRE) => {
            #[cfg(feature = "freezer")]
            {
              let anchored = format!("^(?:{})$", t);
              let re = fancy_regex::Regex::new(&anchored)
                .map_err(|e| Error::from_validator(self, e.to_string()))?;
              match re.is_match(s) {
                Ok(true) => None,
                Ok(false) => Some(format!("expected \"{}\" to match pcre \"{}\"", s, t)),
                Err(e) => Some(format!("pcre matching error: {}", e)),
              }
            }
            #[cfg(not(feature = "freezer"))]
            {
              let re = regex::Regex::new(
                &format_regex(t)
                  .ok_or_else(|| Error::from_validator(self, "malformed regex".to_string()))?,
              )
              .map_err(|e| Error::from_validator(self, e.to_string()))?;
              if re.is_match(s) {
                None
              } else {
                Some(format!("expected \"{}\" to match pcre \"{}\"", s, t))
              }
            }
          }
          #[cfg(feature = "freezer")]
          Some(ControlOperator::IREGEXP) => {
            let anchored = format!("^(?:{})$", t);
            let re = regex::Regex::new(&anchored)
              .map_err(|e| Error::from_validator(self, e.to_string()))?;
            if re.is_match(s) {
              None
            } else {
              Some(format!("expected \"{}\" to match iregexp \"{}\"", s, t))
            }
          }
          #[cfg(feature = "additional-controls")]
          Some(ControlOperator::ABNF) => validate_abnf(t, s)
            .err()
            .map(|e| format!("\"{}\" is not valid against abnf: {}", s, e)),
          _ => {
            #[cfg(feature = "additional-controls")]
            if s == t {
              None
            } else if let Some(ControlOperator::CAT) | Some(ControlOperator::DET) = &self.state.ctrl
            {
              Some(format!(
                "expected value to match concatenated string {}, got \"{}\"",
                value, s
              ))
            } else if let Some(ctrl) = &self.state.ctrl {
              Some(format!("expected value {} {}, got \"{}\"", ctrl, value, s))
            } else {
              Some(format!("expected value {} got \"{}\"", value, s))
            }

            #[cfg(not(feature = "additional-controls"))]
            if s == t {
              None
            } else if let Some(ctrl) = &self.state.ctrl {
              Some(format!("expected value {} {}, got \"{}\"", ctrl, value, s))
            } else {
              Some(format!("expected value {} got \"{}\"", value, s))
            }
          }
        },
        token::Value::UINT(u) => match &self.state.ctrl {
          Some(ControlOperator::SIZE) => {
            if s.len() == *u {
              None
            } else {
              Some(format!("expected \"{}\" .size {}, got {}", s, u, s.len()))
            }
          }
          _ => Some(format!("expected {}, got {}", u, s)),
        },
        token::Value::BYTE(token::ByteValue::UTF8(b)) if s.as_bytes() == b.as_ref() => None,
        token::Value::BYTE(token::ByteValue::B16(b)) if s.as_bytes() == b.as_ref() => None,
        token::Value::BYTE(token::ByteValue::B64(b)) if s.as_bytes() == b.as_ref() => None,
        _ => Some(format!("expected {}, got \"{}\"", value, s)),
      },
      Value::Bytes(b) => match value {
        token::Value::UINT(v) => match &self.state.ctrl {
          Some(ControlOperator::SIZE) => {
            if let Some(range_upper) = self.range_upper.as_ref() {
              let len = b.len();
              if len < *v || len > *range_upper {
                Some(format!(
                  "expected bytes .size to be in range {} <= value <= {}, got {}",
                  v, range_upper, len
                ))
              } else {
                None
              }
            } else if b.len() == *v {
              None
            } else {
              Some(format!("expected \"{:?}\" .size {}, got {}", b, v, b.len()))
            }
          }
          Some(ControlOperator::BITS) => {
            if let Some(rsv) = v.checked_shr(3) {
              if let Some(s) = b.get(rsv) {
                if let Some(lsv) = 1u32.checked_shl(*v as u32 & 7) {
                  if (*s as u32 & lsv) != 0 {
                    None
                  } else {
                    Some(format!(
                      "expected value {} {}, got {:?}",
                      self.state.ctrl.unwrap(),
                      v,
                      b
                    ))
                  }
                } else {
                  Some(format!(
                    "expected value {} {}, got {:?}",
                    self.state.ctrl.unwrap(),
                    v,
                    b
                  ))
                }
              } else {
                Some(format!(
                  "expected value {} {}, got {:?}",
                  self.state.ctrl.unwrap(),
                  v,
                  b
                ))
              }
            } else {
              Some(format!(
                "expected value {} {}, got {:?}",
                self.state.ctrl.unwrap(),
                v,
                b
              ))
            }
          }
          _ => {
            if let Some(ctrl) = self.state.ctrl {
              Some(format!("expected value {} {}, got {:?}", ctrl, v, b))
            } else {
              Some(format!("expected value {}, got {:?}", v, b))
            }
          }
        },
        token::Value::BYTE(bv) if self.state.ctrl.is_none() => {
          let expected = match bv {
            ByteValue::UTF8(value) | ByteValue::B16(value) | ByteValue::B64(value) => value,
          };

          if expected.as_ref() == b {
            None
          } else {
            Some(format!("expected {}, got {:?}", bv, b))
          }
        }
        #[cfg(feature = "additional-controls")]
        token::Value::TEXT(t) => match &self.state.ctrl {
          Some(ControlOperator::ABNFB) => {
            validate_abnf(t, std::str::from_utf8(b).map_err(Error::UTF8Parsing)?)
              .err()
              .map(|e| {
                format!(
                  "cbor bytes \"{:?}\" are not valid against abnf {}: {}",
                  b, t, e
                )
              })
          }
          _ => Some(format!(
            "expected value {} {}, got {:?}",
            self.state.ctrl.unwrap(),
            t,
            b
          )),
        },
        #[cfg(feature = "additional-controls")]
        token::Value::BYTE(bv) => match &self.state.ctrl {
          Some(ControlOperator::ABNFB) => match bv {
            ByteValue::UTF8(utf8bv) => validate_abnf(
              std::str::from_utf8(utf8bv).map_err(Error::UTF8Parsing)?,
              std::str::from_utf8(b).map_err(Error::UTF8Parsing)?,
            )
            .err()
            .map(|e| {
              format!(
                "cbor bytes \"{:?}\" are not valid against abnf {}: {}",
                b, bv, e
              )
            }),
            ByteValue::B16(b16bv) => validate_abnf(
              std::str::from_utf8(&base16::decode(b16bv).map_err(Error::Base16Decoding)?)
                .map_err(Error::UTF8Parsing)?,
              std::str::from_utf8(b).map_err(Error::UTF8Parsing)?,
            )
            .err()
            .map(|e| {
              format!(
                "cbor bytes \"{:?}\" are not valid against abnf {}: {}",
                b, bv, e
              )
            }),
            ByteValue::B64(b64bv) => validate_abnf(
              std::str::from_utf8(
                &data_encoding::BASE64URL
                  .decode(b64bv)
                  .map_err(Error::Base64Decoding)?,
              )
              .map_err(Error::UTF8Parsing)?,
              std::str::from_utf8(b).map_err(Error::UTF8Parsing)?,
            )
            .err()
            .map(|e| {
              format!(
                "cbor bytes \"{:?}\" are not valid against abnf {}: {}",
                b, bv, e
              )
            }),
          },
          _ => Some(format!(
            "expected value {} {}, got {:?}",
            self.state.ctrl.unwrap(),
            bv,
            b
          )),
        },
        _ => Some(format!("expected {}, got {:?}", value, b)),
      },
      Value::Array(_) => {
        self.validate_array_items(&ArrayItemToken::Value(value))?;

        None
      }
      Value::Map(o) => {
        if !self.state.is_member_key {
          // Literal lookup is a member-key operation. Use Debug formatting
          // here because byte-string tokens contain decoded bytes, which are
          // not necessarily UTF-8 display text.
          self.add_error(format!("expected {:?}, got {:?}", value, self.cbor));
          return Ok(());
        }

        if self.state.is_cut_present {
          self.cut_value = Some(Type1::from(value.clone()));
        }

        if let token::Value::TEXT(Cow::Borrowed("any")) = value {
          return Ok(());
        }

        let entries = o.clone();
        self.lookup_literal_map_key::<T>(&entries, value)?
      }
      _ => Some(format!("expected {}, got {:?}", value, self.cbor)),
    };

    if let Some(e) = error {
      self.add_error(e);
    }

    Ok(())
  }

  fn visit_occurrence(&mut self, o: &Occurrence<'a>) -> visitor::Result<Error<T>> {
    self.state.occurrence = Some(o.occur);

    Ok(())
  }
}

/// Whether `v` belongs to the primitive numeric domain denoted by `ident`.
///
/// RFC 8610 Appendix D defines `uint` as CBOR major type 0, `nint` as major
/// type 1, `number` as `int / float`, and `unsigned` as `uint / biguint`.
/// This predicate classifies the untagged integer/float arms only. Float
/// precision and general tagged-union handling are separate concerns.
fn numeric_ident_matches_cbor_value(cddl: &CDDL, ident: &Identifier, v: &Value) -> bool {
  let Some(kind) = ident_numeric_kind(cddl, ident) else {
    return false;
  };

  match v {
    Value::Integer(i) if kind.admits_int() => {
      let is_negative = i128::from(*i).is_negative();
      if matches!(lookup_ident(ident.ident), Token::UINT | Token::UNSIGNED)
        || is_ident_uint_data_type(cddl, ident)
      {
        !is_negative
      } else if is_ident_nint_data_type(cddl, ident) {
        is_negative
      } else {
        true
      }
    }
    Value::Float(value) => {
      kind.admits_float() && primitive_float_ident_matches_value(ident, *value).unwrap_or(true)
    }
    _ => false,
  }
}

fn numeric_control_needs_target_probe(ctrl: &ControlOperator) -> bool {
  // Computed controls match the result rather than the target operand.
  // Disabled features must not require target membership.
  match ctrl {
    #[cfg(feature = "additional-controls")]
    ControlOperator::FEATURE => false,
    _ => !is_computed_control(ctrl),
  }
}

fn is_numeric_controller_context(ctrl: Option<&ControlOperator>) -> bool {
  // Equality already checks the instance against the controller's own value.
  matches!(
    ctrl,
    Some(
      ControlOperator::SIZE
        | ControlOperator::BITS
        | ControlOperator::NE
        | ControlOperator::LT
        | ControlOperator::LE
        | ControlOperator::GT
        | ControlOperator::GE
    )
  )
}

fn is_target_validating_context(ctrl: Option<&ControlOperator>) -> bool {
  matches!(
    ctrl,
    Some(ControlOperator::AND | ControlOperator::WITHIN | ControlOperator::DEFAULT)
  )
}

fn structural_prelude_type<'a>(token: &Token, value: &Value) -> Option<Type2<'a>> {
  if !matches!(value, Value::Tag(..))
    || !matches!(token, Token::TDATE | Token::TIME | Token::B64URL)
  {
    tag_from_token(token)
  } else {
    None
  }
}

/// Check an alternative's own domain before probing it, following
/// aliases — including generic instantiations and active generic bindings —
/// to the underlying prelude types, literals and tagged types. Range and
/// control operators are left to the probe, which enforces them.
fn key_domain_admits(state: &ValidationState, alternative: &Type1, key: &Value) -> bool {
  KeyDomainWalk {
    state,
    memo: HashMap::new(),
    cut: false,
  }
  .type1_admits(alternative, key, &mut HashSet::new(), &HashMap::new())
}

/// Recursive key-domain check with per-name memoization. Alias results are
/// cached only while no recursive path has been cut anywhere: a cut treats
/// the name as an empty leaf, making every enclosing result specific to the
/// active chain.
struct KeyDomainWalk<'s, 'a> {
  state: &'s ValidationState<'a>,
  memo: HashMap<String, bool>,
  cut: bool,
}

/// The literal kind of a range endpoint.
#[derive(Clone, Copy, PartialEq, Eq)]
enum EndpointKind {
  Numeric,
  Text,
  Bytes,
}

impl<'s, 'a> KeyDomainWalk<'s, 'a> {
  /// Domain check for one type. A range operator's interval is enforced by
  /// the probe's range validation; a control operator constrains the
  /// complete type, so only its target determines the key domain.
  fn type1_admits(
    &mut self,
    alternative: &Type1<'a>,
    key: &Value,
    visited: &mut HashSet<String>,
    bindings: &HashMap<&'a str, Type1<'a>>,
  ) -> bool {
    if matches!(
      alternative
        .operator
        .as_ref()
        .map(|operator| &operator.operator),
      Some(RangeCtlOp::RangeOp { .. })
    ) || matches!(
      alternative
        .operator
        .as_ref()
        .map(|operator| &operator.operator),
      Some(RangeCtlOp::CtlOp { ctrl, .. }) if is_computed_control(ctrl)
    ) {
      // The probe's range validation enforces the interval, but only for
      // keys of the endpoint's kind: a numeric range would otherwise admit
      // byte-string keys, whose lengths compare as numbers. Named endpoints
      // resolve to their literal kind, so a `lo..hi` alias range admits the
      // whole numeric domain instead of the bound's literal value. Computed
      // controls (`.plus`, `.cat`, `.det`) produce a value of their target's
      // kind rather than the target itself, so they get the same check.
      return match self.range_endpoint_kind(&alternative.type2) {
        Some(EndpointKind::Numeric) => matches!(key, Value::Integer(_) | Value::Float(_)),
        Some(EndpointKind::Text) => matches!(key, Value::Text(_)),
        Some(EndpointKind::Bytes) => matches!(key, Value::Bytes(_)),
        None => true,
      };
    }
    self.type2_admits(&alternative.type2, key, visited, bindings)
  }

  /// The literal kind a range endpoint resolves to, following aliases.
  /// None means unknown or mixed, which keeps the domain permissive and
  /// leaves the decision to the probe.
  fn range_endpoint_kind(&self, endpoint: &Type2<'a>) -> Option<EndpointKind> {
    self.endpoint_kind(endpoint, &mut HashSet::new())
  }

  fn endpoint_kind(
    &self,
    endpoint: &Type2<'a>,
    visited: &mut HashSet<String>,
  ) -> Option<EndpointKind> {
    match endpoint {
      Type2::IntValue { .. } | Type2::UintValue { .. } | Type2::FloatValue { .. } => {
        Some(EndpointKind::Numeric)
      }
      Type2::TextValue { .. } => Some(EndpointKind::Text),
      Type2::UTF8ByteString { .. } | Type2::B16ByteString { .. } | Type2::B64ByteString { .. } => {
        Some(EndpointKind::Bytes)
      }
      Type2::Typename {
        ident,
        generic_args: None,
        ..
      } => {
        let cddl = self.state.cddl;
        if ident_numeric_kind(cddl, ident).is_some() {
          return Some(EndpointKind::Numeric);
        }
        if is_ident_string_data_type(cddl, ident) {
          return Some(EndpointKind::Text);
        }
        if is_ident_byte_string_data_type(cddl, ident) {
          return Some(EndpointKind::Bytes);
        }
        if !visited.insert(qualified_ident_key(ident)) {
          return None;
        }
        let mut kind: Option<EndpointKind> = None;
        for rule_type in type_choice_types_from_ident(cddl, ident) {
          for choice in &rule_type.type_choices {
            if choice.type1.operator.is_some() {
              return None;
            }
            let nested = self.endpoint_kind(&choice.type1.type2, visited)?;
            kind = match (kind, nested) {
              (None, nested) => Some(nested),
              (Some(known), nested) if known == nested => Some(known),
              _ => return None,
            };
          }
        }
        kind
      }
      _ => None,
    }
  }

  /// Domain check for a type2 node: choices admit a key when any arm does.
  fn type2_admits(
    &mut self,
    type2: &Type2<'a>,
    key: &Value,
    visited: &mut HashSet<String>,
    bindings: &HashMap<&'a str, Type1<'a>>,
  ) -> bool {
    match type2 {
      Type2::ParenthesizedType { pt, .. } => pt
        .type_choices
        .iter()
        .any(|choice| self.type1_admits(&choice.type1, key, &mut visited.clone(), bindings)),
      Type2::Typename {
        ident,
        generic_args,
        ..
      } => self.typename_admits(ident, generic_args.as_ref(), key, visited, bindings),
      Type2::IntValue { value, .. } => {
        matches!(key, Value::Integer(i) if i128::from(*i) == *value as i128)
      }
      Type2::UintValue { value, .. } => {
        matches!(key, Value::Integer(i) if i128::from(*i) == *value as i128)
      }
      Type2::FloatValue { value, .. } => matches!(key, Value::Float(f) if f == value),
      Type2::TextValue { value, .. } => matches!(key, Value::Text(t) if t == value.as_ref()),
      Type2::UTF8ByteString { value, .. }
      | Type2::B16ByteString { value, .. }
      | Type2::B64ByteString { value, .. } => {
        matches!(key, Value::Bytes(b) if b == value.as_ref())
      }
      Type2::Array { group, .. } => self.array_admits(group, key, bindings),
      Type2::Map { group, .. } => self.map_admits(group, key, bindings),
      _ => true,
    }
  }

  /// Domain check for an array type: only array keys qualify. An array of
  /// fixed entries, each occurring once without a member key, also needs a
  /// key of the same length whose items each fall in their entry's domain.
  /// Any variable-width entry shifts the positions of the items after it, so
  /// such arrays are left to the probe's sequence matching.
  /// Validating a nested array against a mismatched one costs time
  /// exponential in its depth, so recursive generic alternatives such as
  /// `k<T> = T / k<[T]>` are rejected here without being probed.
  fn array_admits(
    &mut self,
    group: &Group<'a>,
    key: &Value,
    bindings: &HashMap<&'a str, Type1<'a>>,
  ) -> bool {
    let Value::Array(items) = key else {
      return false;
    };
    let [choice] = group.group_choices.as_slice() else {
      return true;
    };
    if !choice
      .group_entries
      .iter()
      .all(|(entry, _)| self.fixed_array_entry(entry))
    {
      return true;
    }
    choice.group_entries.len() == items.len()
      && choice
        .group_entries
        .iter()
        .zip(items)
        .all(|((entry, _), item)| self.array_entry_admits(entry, item, bindings))
  }

  /// Whether an array entry stands for exactly one item of a known type.
  fn fixed_array_entry(&self, entry: &GroupEntry<'a>) -> bool {
    match entry {
      GroupEntry::ValueMemberKey { ge, .. } => {
        ge.occur.is_none() && ge.member_key.is_none() && unwrap_operand(&ge.entry_type).is_none()
      }
      GroupEntry::TypeGroupname { ge, .. } => {
        ge.occur.is_none() && ge.generic_args.is_none() && !self.names_group(&ge.name)
      }
      GroupEntry::InlineGroup { .. } => false,
    }
  }

  /// Domain check for one array item.
  fn array_entry_admits(
    &self,
    entry: &GroupEntry<'a>,
    item: &Value,
    bindings: &HashMap<&'a str, Type1<'a>>,
  ) -> bool {
    match entry {
      GroupEntry::ValueMemberKey { ge, .. } => {
        self.nested_type_admits(&ge.entry_type, item, bindings)
      }
      GroupEntry::TypeGroupname { ge, .. } => {
        self
          .fresh_walk()
          .typename_admits(&ge.name, None, item, &mut HashSet::new(), bindings)
      }
      GroupEntry::InlineGroup { .. } => true,
    }
  }

  /// A walk for a value nested in the key. The nested value differs from
  /// the enclosing key, so names memoized or visited while checking the key
  /// say nothing about it: it starts afresh, keeping only the generic
  /// bindings in scope.
  fn fresh_walk(&self) -> KeyDomainWalk<'s, 'a> {
    KeyDomainWalk {
      state: self.state,
      memo: HashMap::new(),
      cut: false,
    }
  }

  fn nested_type_admits(
    &self,
    t: &Type<'a>,
    value: &Value,
    bindings: &HashMap<&'a str, Type1<'a>>,
  ) -> bool {
    let mut walk = self.fresh_walk();
    t.type_choices
      .iter()
      .any(|choice| walk.type1_admits(&choice.type1, value, &mut HashSet::new(), bindings))
  }

  /// Domain check for a map type: only map keys qualify. A map whose members
  /// all have a literal key and occur once also needs a key with exactly
  /// those keys, each value in its member's domain. Other maps are left to
  /// the probe.
  fn map_admits(
    &self,
    group: &Group<'a>,
    key: &Value,
    bindings: &HashMap<&'a str, Type1<'a>>,
  ) -> bool {
    let Value::Map(pairs) = key else {
      return false;
    };
    let [choice] = group.group_choices.as_slice() else {
      return true;
    };
    let mut members = Vec::new();
    for (entry, _) in &choice.group_entries {
      let GroupEntry::ValueMemberKey { ge, .. } = entry else {
        return true;
      };
      let literal = match &ge.member_key {
        _ if ge.occur.is_some() => return true,
        Some(MemberKey::Bareword { ident, .. }) => Value::Text(ident.ident.to_string()),
        Some(MemberKey::Value { value, .. }) => token_value_into_cbor_value(value.clone()),
        _ => return true,
      };
      members.push((literal, &ge.entry_type));
    }
    members.len() == pairs.len()
      && members.iter().all(|(literal, entry_type)| {
        pairs
          .iter()
          .any(|(k, v)| k == literal && self.nested_type_admits(entry_type, v, bindings))
      })
  }

  /// Whether a bare entry name refers to a group, whose entries spread into
  /// the array, rather than a type.
  fn names_group(&self, name: &Identifier<'a>) -> bool {
    self.state.cddl.rules.iter().any(|rule| {
      matches!(rule, Rule::Group { rule, .. } if rule.name.ident == name.ident
        && rule.name.socket == name.socket)
    })
  }

  /// Domain check for a name: bound generic parameters, generic alias
  /// instantiations, prelude leaves and ordinary aliases.
  fn typename_admits(
    &mut self,
    ident: &Identifier<'a>,
    generic_args: Option<&GenericArgs<'a>>,
    key: &Value,
    visited: &mut HashSet<String>,
    bindings: &HashMap<&'a str, Type1<'a>>,
  ) -> bool {
    if let Some(bound) = bindings.get(ident.ident).filter(|_| ident.socket.is_none()) {
      // Guard recursive parameter bindings such as a self-reference.
      if !visited.insert(ident.ident.to_string()) {
        return true;
      }
      return self.type1_admits(bound, key, visited, bindings);
    }
    if generic_args.is_none() && ident.socket.is_none() {
      if let Some(arg) = generic_argument_for_param(self.state, ident.ident) {
        return self.type1_admits(&arg, key, visited, bindings);
      }
    }
    if let Some(args) = generic_args {
      return self.generic_alias_admits(ident, args, key, visited, bindings);
    }
    if lookup_ident(ident.ident).in_standard_prelude().is_some()
      && rule_from_ident(self.state.cddl, ident).is_none()
    {
      return self.prelude_admits(ident, key, visited, bindings);
    }
    self.alias_admits(ident, key, visited, bindings)
  }

  /// Domain check for a generic alias instantiation: bind the parameters to
  /// the arguments resolved in the caller's environment and check every
  /// contributing definition, including `/=` extensions.
  fn generic_alias_admits(
    &mut self,
    ident: &Identifier<'a>,
    args: &GenericArgs<'a>,
    key: &Value,
    visited: &mut HashSet<String>,
    bindings: &HashMap<&'a str, Type1<'a>>,
  ) -> bool {
    let types = type_choice_types_from_ident(self.state.cddl, ident);
    if types.is_empty() {
      return true;
    }
    let Some(params) = rule_from_ident(self.state.cddl, ident).and_then(generic_params_from_rule)
    else {
      return true;
    };
    let mut bound = bindings.clone();
    for (param, arg) in params.iter().zip(args.args.iter()) {
      let mut resolved = (*arg.arg).clone();
      // Resolve the argument in the caller's environment, so a parameter
      // passed through unchanged does not bind to itself and recurse.
      for _ in 0..=bindings.len() {
        let Type2::Typename {
          ident: arg_ident,
          generic_args: None,
          ..
        } = &resolved.type2
        else {
          break;
        };
        let Some(next) = bindings.get(arg_ident.ident) else {
          break;
        };
        resolved = next.clone();
      }
      // Skip self-referential bindings such as T = T.
      if matches!(
        &resolved.type2,
        Type2::Typename {
          ident: arg_ident,
          generic_args: None,
          ..
        } if arg_ident.ident == *param
      ) {
        continue;
      }
      bound.insert(param, resolved);
    }
    // A generic alias met again on this path is cut. The same instantiation
    // (`k<T> = T / k<T>`) adds no keys of its own; one with other arguments
    // (`k<T> = T / k<[T]>`) stays lenient and the probe decides.
    let name = qualified_ident_key(ident);
    let instantiation =
      generic_instantiation_key(&name, params.iter().filter_map(|param| bound.get(param)));
    if !visited.insert(instantiation) {
      self.cut = true;
      return false;
    }
    if !visited.insert(name) {
      self.cut = true;
      return true;
    }
    types.iter().any(|t| {
      t.type_choices
        .iter()
        .any(|choice| self.type1_admits(&choice.type1, key, &mut visited.clone(), &bound))
    })
  }

  /// Domain check for an ordinary alias, memoized per name while the walk
  /// stays acyclic.
  fn alias_admits(
    &mut self,
    ident: &Identifier<'a>,
    key: &Value,
    visited: &mut HashSet<String>,
    bindings: &HashMap<&'a str, Type1<'a>>,
  ) -> bool {
    // Socket-prefixed names (`$s`, `$$s`) are distinct from the plain name.
    let cache_key = qualified_ident_key(ident);
    if bindings.is_empty() {
      if let Some(cached) = self.memo.get(&cache_key) {
        return *cached;
      }
    }
    // The walk follows only choices, aliases and parameters, so a name met
    // again on the same path is a union back-reference that adds no keys of
    // its own (the least fixed point). Admitting it would instead hand the
    // recursive alias to a probe that may never terminate.
    if !visited.insert(cache_key.clone()) {
      self.cut = true;
      return false;
    }
    let types = type_choice_types_from_ident(self.state.cddl, ident);
    if types.is_empty() {
      return true;
    }
    let admits = types.iter().any(|t| {
      t.type_choices
        .iter()
        .any(|choice| self.type1_admits(&choice.type1, key, &mut visited.clone(), bindings))
    });
    if bindings.is_empty() && !self.cut {
      self.memo.insert(cache_key, admits);
    }
    admits
  }

  /// Domain of a prelude leaf: numeric ranges, the declared tag and payload
  /// of tagged types such as `time` or `uri`, and no tags at all for plain
  /// scalars.
  fn prelude_admits(
    &mut self,
    ident: &Identifier,
    key: &Value,
    visited: &mut HashSet<String>,
    bindings: &HashMap<&'a str, Type1<'a>>,
  ) -> bool {
    let cddl = self.state.cddl;
    if ident_numeric_kind(cddl, ident).is_some() {
      return numeric_ident_matches_cbor_value(cddl, ident, key)
        || is_bignum_value(cddl, ident, key);
    }
    if let Some(Type2::TaggedData {
      tag: Some(TagConstraint::Literal(expected)),
      t,
      ..
    }) = tag_from_token(&lookup_ident(ident.ident))
    {
      return match key {
        Value::Tag(tag, inner) => {
          *tag == expected
            && t
              .type_choices
              .iter()
              .any(|choice| self.type1_admits(&choice.type1, inner, &mut visited.clone(), bindings))
        }
        // Untagged keys cannot match a type declared as #6.n(payload); the
        // scalar probe alone would accept, e.g., an untagged `time` number.
        _ => false,
      };
    }
    !matches!(key, Value::Tag(..))
      || !(is_ident_string_data_type(cddl, ident)
        || is_ident_byte_string_data_type(cddl, ident)
        || is_ident_bool_data_type(cddl, ident)
        || matches!(
          lookup_ident(ident.ident),
          Token::TRUE | Token::FALSE | Token::UNDEFINED
        )
        || is_ident_null_data_type(cddl, ident))
  }
}
/// The deepest nesting of arrays, maps and tags among a map's keys.
fn map_key_depth(map: &Value) -> usize {
  match map {
    Value::Map(entries) => entries
      .iter()
      .map(|(key, _)| value_nesting_depth(key))
      .max()
      .unwrap_or(0),
    _ => 0,
  }
}

fn value_nesting_depth(value: &Value) -> usize {
  match value {
    Value::Array(items) => 1 + items.iter().map(value_nesting_depth).max().unwrap_or(0),
    Value::Map(entries) => {
      1 + entries
        .iter()
        .map(|(key, value)| value_nesting_depth(key).max(value_nesting_depth(value)))
        .max()
        .unwrap_or(0)
    }
    Value::Tag(_, inner) => 1 + value_nesting_depth(inner),
    _ => 0,
  }
}

/// Is `v` a tagged byte string accepted by the bignum type `ident`?
fn is_bignum_value(cddl: &CDDL, ident: &Identifier, v: &Value) -> bool {
  matches!(v, Value::Tag(tag, inner)
    if (ident_accepts_bignum_tag(cddl, ident, *tag)
      || matches!((lookup_ident(ident.ident), *tag),
        (Token::UNSIGNED, 2) | (Token::INTEGER, 2 | 3)))
      && matches!(inner.as_ref(), Value::Bytes(_)))
}

fn has_bignum_domain(cddl: &CDDL, ident: &Identifier) -> bool {
  is_ident_bignum_data_type(cddl, ident)
    || matches!(lookup_ident(ident.ident), Token::UNSIGNED | Token::INTEGER)
}

/// Converts a CDDL value type to our custom CBOR Value
pub fn token_value_into_cbor_value(value: token::Value) -> Value {
  match value {
    token::Value::UINT(i) => Value::Integer(i.into()),
    token::Value::INT(i) => Value::Integer(i.into()),
    token::Value::FLOAT(f) => Value::Float(f),
    token::Value::TEXT(t) => Value::Text(t.to_string()),
    token::Value::BYTE(b) => match b {
      ByteValue::UTF8(b) | ByteValue::B16(b) | ByteValue::B64(b) => Value::Bytes(b.into_owned()),
    },
  }
}

/// Extracts total bit width from a bitfield controller Type2.
/// The controller should be an array of uint values representing bit widths,
/// e.g., `[1, 2, 4]` means 1 + 2 + 4 = 7 bits total.
#[cfg(feature = "freezer")]
fn extract_bitfield_widths(controller: &Type2) -> Option<u128> {
  if let Type2::Array { group, .. } = controller {
    let mut total_bits: u128 = 0;
    for gc in group.group_choices.iter() {
      for (ge, _) in gc.group_entries.iter() {
        match ge {
          GroupEntry::ValueMemberKey { ge: vmke, .. } => {
            // Extract the uint value from the entry type
            let width = extract_uint_from_type(&vmke.entry_type)?;
            total_bits = total_bits.checked_add(width as u128)?;
          }
          GroupEntry::TypeGroupname { ge: tge, .. } => {
            // Type group name entry — try to extract from its name
            if let Ok(width) = tge.name.ident.parse::<usize>() {
              total_bits = total_bits.checked_add(width as u128)?;
            } else {
              return None;
            }
          }
          _ => return None,
        }
      }
    }
    Some(total_bits)
  } else {
    None
  }
}

/// Extracts a uint value from a Type AST node.
#[cfg(feature = "freezer")]
fn extract_uint_from_type(t: &crate::ast::Type) -> Option<usize> {
  if t.type_choices.len() != 1 {
    return None;
  }
  let tc = &t.type_choices[0];
  extract_uint_from_type2(&tc.type1.type2)
}

/// Extracts a uint value from a Type2 AST node.
#[cfg(feature = "freezer")]
fn extract_uint_from_type2(t2: &Type2) -> Option<usize> {
  match t2 {
    Type2::UintValue { value, .. } => Some(*value),
    Type2::IntValue { value, .. } if *value >= 0 => Some(*value as usize),
    _ => None,
  }
}

#[cfg(test)]
#[cfg(not(target_arch = "wasm32"))]
mod tests {
  use super::*;
  use ciborium::cbor;
  use indoc::indoc;

  std::thread_local! {
    pub(super) static NUMERIC_TARGET_PROBE_MISSES: std::cell::Cell<usize> =
      const { std::cell::Cell::new(0) };
  }

  #[test]
  fn failed_map_group_attempts_preserve_deferred_diagnostics() {
    let cddl = crate::cddl_from_str("root = {}", true).unwrap();
    let validator = CBORValidator::new(
      &cddl,
      Value::Map(vec![(Value::Text("a".into()), Value::Bool(true))]),
      #[cfg(feature = "additional-controls")]
      None,
    );
    let incomplete_group = |candidate: &mut CBORValidator<'_>| {
      candidate.map_pair_limits.insert(0, MAP_UNWRAP_DEPTH_ERROR);
      candidate.add_error("expected a group occurrence".into());
      Ok(())
    };

    let mut required = validator.clone();
    required
      .visit_map_group_with_occurrence::<std::io::Error, _>(1, Some(1), incomplete_group)
      .unwrap();
    assert_eq!(
      required.map_pair_limits.get(&0),
      Some(&MAP_UNWRAP_DEPTH_ERROR)
    );

    for complete_alternative in [false, true] {
      let mut alternatives = validator.clone();
      let matched = alternatives
        .visit_isolated_alternatives::<std::io::Error, _, _>(
          &[false, complete_alternative],
          |candidate, complete| {
            if *complete {
              Ok(())
            } else {
              incomplete_group(candidate)
            }
          },
        )
        .unwrap();
      assert_eq!(matched, complete_alternative);
      assert_eq!(
        alternatives.map_pair_limits.get(&0),
        (!complete_alternative).then_some(&MAP_UNWRAP_DEPTH_ERROR)
      );
    }
  }

  #[test]
  fn repeated_map_unwrap_observes_map_work_allowance() {
    for (body, required) in [
      ("2*2 ~row", true),
      ("* ~row, * tstr => int, * uint => bool", false),
    ] {
      let schema = format!("root = {{ {body} }}\nrow = {{ tstr => int, uint => bool }}");
      let cddl = crate::cddl_from_str(&schema, true).unwrap();
      let Rule::Type { rule, .. } = &cddl.rules[0] else {
        panic!("expected a root type");
      };
      let Type2::Map { group, .. } = &rule.value.type_choices[0].type1.type2 else {
        panic!("expected a root map");
      };
      let entries = vec![
        (Value::Text("a".into()), Value::Integer(1.into())),
        (Value::Text("b".into()), Value::Integer(2.into())),
        (Value::Integer(1.into()), Value::Bool(true)),
        (Value::Integer(2.into()), Value::Bool(false)),
      ];
      let keys = entries
        .iter()
        .map(|(key, _)| key.clone())
        .collect::<Vec<_>>();
      let mut validator = CBORValidator::new(
        &cddl,
        Value::Map(entries),
        #[cfg(feature = "additional-controls")]
        None,
      );
      Validator::<Error<std::io::Error>>::validate(&mut validator.clone()).unwrap();

      let mut diagnostics = MapUnwrapDiagnostics::for_map(keys.len());
      diagnostics.remaining = 1 + keys.len();
      validator.map_unwrap_choices = Some(Arc::new(Mutex::new(MapUnwrapChoices {
        unwrap_diagnostics: diagnostics,
        ..MapUnwrapChoices::default()
      })));
      Visitor::<Error<std::io::Error>>::visit_group_choice(&mut validator, &group.group_choices[0])
        .unwrap();
      if required {
        assert_eq!(
          first_map_unwrap_limit(&validator.errors),
          Some(MAP_UNWRAP_TRAVERSAL_ERROR)
        );
      } else {
        validator.check_unclaimed_map_pairs(&keys, false);
        assert!(validator.errors.is_empty());
      }
    }
  }

  #[test]
  fn generic_group_calls_observe_the_active_map_rule_allowance() {
    let cddl = crate::cddl_from_str("root = { g<int> }\ng<T> = (a: T,)", true).unwrap();
    let Rule::Type { rule, .. } = &cddl.rules[0] else {
      panic!("root type");
    };
    let validator = CBORValidator::new(
      &cddl,
      Value::Map(vec![(Value::Text("a".into()), Value::Integer(1.into()))]),
      #[cfg(feature = "additional-controls")]
      None,
    );
    let mut normal = validator.clone();
    Visitor::<Error<std::io::Error>>::visit_type(&mut normal, &rule.value).unwrap();
    assert!(normal.errors.is_empty());

    let mut limited = validator;
    limited.state.visited_rules.extend(
      (0..MAX_ACTIVE_MAP_RULE_CALLS).map(|index| format!("#map-rule\0{0}\0\0rule{index}\0{0}", 0)),
    );
    Visitor::<Error<std::io::Error>>::visit_type(&mut limited, &rule.value).unwrap();
    assert_eq!(
      first_map_unwrap_limit(&limited.errors),
      Some(MAP_RULE_DEPTH_ERROR)
    );
  }

  #[test]
  fn bounded_alias_does_not_prevent_an_independent_map_match() {
    for (root, incomplete) in [("alias", true), ("alias / {}", false)] {
      let schema = format!("root = {root}\nalias = {{}}");
      let cddl = crate::cddl_from_str(&schema, true).unwrap();
      let mut validator = CBORValidator::new(
        &cddl,
        Value::Map(Vec::new()),
        #[cfg(feature = "additional-controls")]
        None,
      );
      validator.state.visited_rules.extend(
        (0..MAX_ACTIVE_MAP_RULE_CALLS)
          .map(|index| format!("#map-rule\0{0}\0\0rule{index}\0{0}", 0)),
      );
      let result = Validator::<Error<std::io::Error>>::validate(&mut validator);
      if incomplete {
        assert!(matches!(result, Err(Error::RecursionLimit { .. })));
      } else {
        assert!(result.is_ok(), "{:?}", result);
      }
    }
  }

  #[test]
  fn alternate_only_map_group_calls_observe_the_active_rule_allowance() {
    let schema = "root = { g }\ng //= (a: uint)\ng //= (b: uint)";
    let cddl = crate::cddl_from_str(schema, true).unwrap();
    let Rule::Type { rule, .. } = &cddl.rules[0] else {
      panic!("expected a root type");
    };
    let Type2::Map { group, .. } = &rule.value.type_choices[0].type1.type2 else {
      panic!("expected a root map");
    };
    let choice = &group.group_choices[0];
    let validator = CBORValidator::new(
      &cddl,
      Value::Map(vec![(Value::Text("a".into()), Value::Integer(1.into()))]),
      #[cfg(feature = "additional-controls")]
      None,
    );
    for replay in [false, true] {
      let mut normal = validator.clone();
      if replay {
        normal.map_unwrap_choices = Some(Arc::default());
      }
      let mut probe = normal.clone();
      Visitor::<Error<std::io::Error>>::visit_group_choice(&mut probe, choice).unwrap();
      assert!(probe.errors.is_empty());

      normal.state.visited_rules.extend(
        (0..MAX_ACTIVE_MAP_RULE_CALLS)
          .map(|index| format!("#map-rule\0{0}\0\0rule{index}\0{0}", 0)),
      );
      assert!(matches!(
        Visitor::<Error<std::io::Error>>::visit_group_choice(&mut normal, choice),
        Err(Error::RecursionLimit { .. })
      ));
    }
  }

  #[test]
  fn bounded_group_does_not_prevent_an_independent_map_arm() {
    for (root, incomplete) in [
      ("{ g }", true),
      ("{ g // a: uint }", false),
      ("{ (g // a: uint) }", false),
      ("{ ~rows }", false),
    ] {
      let schema =
        format!("root = {root}\ng //= (a: uint)\ng //= (b: uint)\nrows = {{ g // a: uint }}");
      let cddl = crate::cddl_from_str(&schema, true).unwrap();
      let mut validator = CBORValidator::new(
        &cddl,
        Value::Map(vec![(Value::Text("a".into()), Value::Integer(1.into()))]),
        #[cfg(feature = "additional-controls")]
        None,
      );
      validator.state.visited_rules.extend(
        (0..MAX_ACTIVE_MAP_RULE_CALLS)
          .map(|index| format!("#map-rule\0{0}\0\0rule{index}\0{0}", 0)),
      );
      let result = Validator::<Error<std::io::Error>>::validate(&mut validator);
      if incomplete {
        assert!(matches!(result, Err(Error::RecursionLimit { .. })));
      } else {
        assert!(result.is_ok(), "{}: {:?}", root, result);
      }
    }
  }

  #[test]
  fn ordinary_repeated_map_groups_observe_the_work_allowance() {
    let pairs = Value::Map(vec![
      (Value::Text("a".into()), Value::Integer(1.into())),
      (Value::Text("b".into()), Value::Integer(2.into())),
      (Value::Integer(1.into()), Value::Text("one".into())),
      (Value::Integer(2.into()), Value::Text("two".into())),
    ]);
    let Value::Map(entries) = &pairs else {
      unreachable!()
    };
    let keys = entries
      .iter()
      .map(|(key, _)| key.clone())
      .collect::<Vec<_>>();
    for (fallback, succeeds) in [
      ("", false),
      (" // a: uint, b: uint, 1 => tstr, 2 => tstr", true),
    ] {
      let schema = format!("root = {{ * (tstr => uint, uint => tstr){fallback} }}");
      let cddl = crate::cddl_from_str(&schema, true).unwrap();
      let Rule::Type { rule, .. } = &cddl.rules[0] else {
        panic!("expected a root type");
      };
      let Type2::Map { group, .. } = &rule.value.type_choices[0].type1.type2 else {
        panic!("expected a root map");
      };
      let mut validator = CBORValidator::new(
        &cddl,
        pairs.clone(),
        #[cfg(feature = "additional-controls")]
        None,
      );
      validator.map_group_work = Some(Arc::new(AtomicUsize::new(keys.len())));
      validator
        .visit_closed_map_alternatives::<std::io::Error>(group, &keys)
        .unwrap();
      if succeeds {
        assert!(validator.errors.is_empty());
      } else {
        assert_eq!(
          first_map_unwrap_limit(&validator.errors),
          Some(MAP_GROUP_TRAVERSAL_ERROR)
        );
      }
    }
  }

  #[test]
  fn repeated_rows_batch_disjoint_signed_key_domains() {
    let entries = [-3, -2, -1, 0, 1, 2]
      .iter()
      .map(|&key| (Value::Integer(key.into()), Value::Text("row".into())))
      .collect::<Vec<_>>();
    let keys = entries
      .iter()
      .map(|(key, _)| key.clone())
      .collect::<Vec<_>>();
    for (member, matches) in [("uint", true), ("int", false)] {
      let schema = format!("root = {{ * ({member} => tstr, nint => tstr) }}");
      let cddl = crate::cddl_from_str(&schema, true).unwrap();
      let Rule::Type { rule, .. } = &cddl.rules[0] else {
        panic!("expected a root type");
      };
      let Type2::Map { group, .. } = &rule.value.type_choices[0].type1.type2 else {
        panic!("expected a root map");
      };
      let mut validator = CBORValidator::new(
        &cddl,
        Value::Map(entries.clone()),
        #[cfg(feature = "additional-controls")]
        None,
      );
      validator.map_group_work = Some(Arc::new(AtomicUsize::new(2 * keys.len())));
      validator
        .visit_closed_map_alternatives::<std::io::Error>(group, &keys)
        .unwrap();
      assert_eq!(
        validator.errors.is_empty(),
        matches,
        "{:?}",
        validator.errors
      );
    }
  }

  #[test]
  fn map_rule_depth_exhaustion_is_not_a_mismatch() {
    std::thread::Builder::new()
      .stack_size(8 * 1024 * 1024)
      .spawn(|| {
        for depth in [8, MAX_ACTIVE_MAP_RULE_CALLS + 1] {
          let mut schema = String::from("root = rule0\n");
          for i in 0..depth {
            let _ = writeln!(schema, "rule{i} = rule{}", i + 1);
          }
          let _ = writeln!(schema, "rule{depth} = {{}}");
          let cddl = crate::cddl_from_str(&schema, true).unwrap();
          let mut validator = CBORValidator::new(
            &cddl,
            Value::Map(Vec::new()),
            #[cfg(feature = "additional-controls")]
            None,
          );
          let outcome = Validator::<Error<std::io::Error>>::validate(&mut validator);
          if depth < MAX_ACTIVE_MAP_RULE_CALLS {
            assert!(outcome.is_ok());
          } else {
            let error = outcome.unwrap_err();
            assert!(matches!(error, Error::RecursionLimit { .. }));
            assert!(error.to_string().starts_with("CBOR validation incomplete:"));
          }
        }
      })
      .unwrap()
      .join()
      .unwrap();
  }

  #[test]
  fn value_unwrap_budget_does_not_skip_a_later_choice() {
    let boolean = Value::Bool(true);
    let array = Value::Array(vec![boolean.clone()]);
    let nested = Value::Array(vec![array.clone()]);
    for (root, input, incomplete) in [
      ("item<wrapped>", boolean.clone(), true),
      ("item<wrapped> / bool", boolean, false),
      ("[item<wrapped> // uint]", array.clone(), true),
      ("[item<wrapped> // bool]", array.clone(), true),
      (
        "[? [item<wrapped>], any, uint]",
        Value::Array(vec![array, Value::Bool(false)]),
        true,
      ),
      ("[? [item<wrapped>], any]", nested, true),
      (
        "[* item<wrapped>, any]",
        Value::Array(vec![Value::Integer(1.into())]),
        true,
      ),
      (
        "[bool // item<wrapped>]",
        Value::Array(vec![Value::Bool(true)]),
        false,
      ),
    ] {
      let schema = format!("root = {root}\nitem<T> = ~T\nwrapped = #6.100(uint)");
      let cddl = crate::cddl_from_str(&schema, true).unwrap();
      let Rule::Type { rule, .. } = &cddl.rules[0] else {
        panic!("root type");
      };
      let mut validator = CBORValidator::new(
        &cddl,
        input,
        #[cfg(feature = "additional-controls")]
        None,
      );
      Arc::get_mut(&mut validator.map_unwrap_budget).unwrap().work = MapUnwrapWork::new(0);
      Visitor::<Error<std::io::Error>>::visit_type(&mut validator, &rule.value).unwrap();
      if incomplete {
        assert!(validator
          .errors
          .iter()
          .any(|error| error.reason == "map unwrap work limit exceeded"));
      } else {
        assert!(validator.errors.is_empty());
      }
    }
  }

  #[test]
  fn map_unwrap_budget_survives_uncovered_pairs() {
    for (controller, incomplete) in [
      ("? (a: item<wrapped>), b: bool", true),
      ("+ tstr => (bool / item<wrapped>)", true),
      ("+ (tstr / uint) => (bool / item<wrapped>)", true),
      ("+ (tstr / uint) => (bool / item<wrapped>), a: uint", false),
      ("* (item<wrapped> / \"b\") => bool", true),
      ("* (item<wrapped> / \"b\") => bool, a: uint", false),
    ] {
      let schema = format!(
        "root = {{ * tstr => any }} .ne {{ {controller} }}\nitem<T> = ~T\nwrapped = #6.100(uint)"
      );
      let cddl = crate::cddl_from_str(&schema, true).unwrap();
      let Rule::Type { rule, .. } = &cddl.rules[0] else {
        panic!("root type");
      };
      let mut validator = CBORValidator::new(
        &cddl,
        Value::Map(vec![
          (Value::Text("a".into()), Value::Integer(1.into())),
          (Value::Text("b".into()), Value::Bool(true)),
        ]),
        #[cfg(feature = "additional-controls")]
        None,
      );
      Arc::get_mut(&mut validator.map_unwrap_budget).unwrap().work = MapUnwrapWork::new(0);
      Visitor::<Error<std::io::Error>>::visit_type(&mut validator, &rule.value).unwrap();
      let expected = if incomplete {
        "map unwrap work limit exceeded"
      } else {
        "map must not match the .ne controller"
      };
      assert!(
        validator
          .errors
          .iter()
          .any(|error| error.reason == expected),
        "{controller}: {:?}",
        validator.errors
      );
    }
  }

  #[test]
  fn generic_group_controller_probes_have_linear_work() {
    let depth = 8;
    let mut schema = format!("root = n{depth}\nn0 = uint .eq 1\ng0<T> = (v: n0)\n");
    for level in 1..=depth {
      schema.push_str(&format!(
        "n{level} = n{prev} .eq &g{prev}<1>\ng{level}<T> = (v: n{level})\n",
        prev = level - 1
      ));
    }
    let cddl = crate::cddl_from_str(&schema, true).unwrap();
    for (value, valid) in [(1, true), (2, false)] {
      let mut validator = CBORValidator::new(
        &cddl,
        Value::Integer(value.into()),
        #[cfg(feature = "additional-controls")]
        None,
      );
      NUMERIC_TARGET_PROBE_MISSES.with(|count| count.set(0));
      assert_eq!(
        Validator::<Error<std::io::Error>>::validate(&mut validator).is_ok(),
        valid
      );
      let misses = NUMERIC_TARGET_PROBE_MISSES.with(std::cell::Cell::get);
      println!("depth {depth}, value {value}: {misses} uncached target proofs");
      assert!(
        misses <= 16 * depth + 16,
        "{} uncached target proofs",
        misses
      );
    }
  }

  #[test]
  fn generic_group_children_do_not_cache_recursion_assumptions() {
    let cddl = crate::cddl_from_str("root = &g<1>\nn0 = uint .eq 1\ng<T> = (v: n0)", true).unwrap();
    let Rule::Type { rule, .. } = &cddl.rules[0] else {
      unreachable!();
    };
    let target = &rule.value.type_choices[0].type1.type2;
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Integer(1.into()),
      #[cfg(feature = "additional-controls")]
      None,
    );
    validator.state.visited_rules.insert("n0\0".into());
    assert!(!validator
      .probe_numeric_target::<std::io::Error>(target)
      .unwrap());
    assert!(validator.numeric_target_checks.lock().unwrap().is_empty());
    validator.state.visited_rules.clear();
    validator.errors.clear();
    assert!(validator
      .probe_numeric_target::<std::io::Error>(target)
      .unwrap());
  }

  #[test]
  fn generic_group_invalid_controller_errors_follow_parent_data_locations() {
    let cddl =
      crate::cddl_from_str("root = int .gt &bound<1>\nbound<T> = (v: nint .eq T)", true).unwrap();
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Integer(2.into()),
      #[cfg(feature = "additional-controls")]
      None,
    );
    for location in ["root[0]", "root[1]"] {
      validator.state.data_location = location.into();
      validator.errors.clear();
      let Err(Error::Validation(errors)) =
        Visitor::<Error<std::io::Error>>::visit_rule(&mut validator, &cddl.rules[0])
      else {
        panic!("expected an invalid singleton controller");
      };
      assert!(!errors.is_empty());
      assert!(errors.iter().all(|error| error.cbor_location == location));
    }
  }

  #[test]
  fn recursion_guard_assumptions_are_not_cached_as_membership() {
    let cddl = crate::cddl_from_str("x = t\nt = uint .eq 1", true).unwrap();
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Integer(1.into()),
      #[cfg(feature = "additional-controls")]
      None,
    );
    let target = Type2::Typename {
      ident: Identifier::from("t"),
      generic_args: None,
      #[cfg(feature = "ast-span")]
      span: (0, 0, 0),
    };

    validator.state.visited_rules.insert("t\0".into());
    assert!(!validator
      .probe_numeric_target::<std::io::Error>(&target)
      .unwrap());
    assert!(validator.numeric_target_checks.lock().unwrap().is_empty());
    validator.state.visited_rules.clear();
    validator.errors.clear();
    assert!(validator
      .probe_numeric_target::<std::io::Error>(&target)
      .unwrap());
  }

  #[test]
  fn numeric_inequality_requires_a_complete_value_unwrap() {
    let cddl = crate::cddl_from_str(
      "root = uint .ne item<wrapped>\nitem<T> = ~T\nwrapped = #6.100(uint)",
      true,
    )
    .unwrap();
    let Rule::Type { rule, .. } = &cddl.rules[0] else {
      panic!("root type");
    };
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Integer(1.into()),
      #[cfg(feature = "additional-controls")]
      None,
    );
    Arc::get_mut(&mut validator.map_unwrap_budget).unwrap().work = MapUnwrapWork::new(0);
    Visitor::<Error<std::io::Error>>::visit_type(&mut validator, &rule.value).unwrap();
    assert_eq!(
      first_map_unwrap_limit(&validator.errors),
      Some("map unwrap work limit exceeded")
    );
  }

  #[test]
  fn recursive_target_probes_isolate_guarded_failures_and_sibling_successes() {
    let cddl = crate::cddl_from_str("x = t\nt = (t .and (uint .eq 1)) / uint .eq 2", true).unwrap();
    let target = Type2::Typename {
      ident: Identifier::from("t"),
      generic_args: None,
      #[cfg(feature = "ast-span")]
      span: (0, 0, 0),
    };
    for (value, valid) in [(0, false), (1, false), (2, true)] {
      let mut validator = CBORValidator::new(
        &cddl,
        Value::Integer(value.into()),
        #[cfg(feature = "additional-controls")]
        None,
      );
      validator.state.visited_rules.insert("t\0".into());
      assert!(!validator
        .probe_numeric_target::<std::io::Error>(&target)
        .unwrap());
      assert!(validator.numeric_target_checks.lock().unwrap().is_empty());
      validator.state.visited_rules.clear();
      validator.errors.clear();
      assert_eq!(
        validator
          .probe_numeric_target::<std::io::Error>(&target)
          .unwrap(),
        valid
      );
      let errors = validator.errors.clone();
      assert_eq!(
        validator
          .probe_numeric_target::<std::io::Error>(&target)
          .unwrap(),
        valid
      );
      assert_eq!(validator.errors, errors);
    }
  }

  #[test]
  fn cached_target_diagnostics_follow_choice_context() {
    let cddl = crate::cddl_from_str("root = t\nt = uint .eq 1", true).unwrap();
    let Rule::Type { rule, .. } = &cddl.rules[0] else {
      unreachable!();
    };
    let target = &rule.value.type_choices[0].type1.type2;
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Integer(0.into()),
      #[cfg(feature = "additional-controls")]
      None,
    );
    for mask in 0..8 {
      for group in [None, Some("t")] {
        validator.state.is_multi_type_choice = mask & 1 != 0;
        validator.state.is_multi_group_choice = mask & 2 != 0;
        validator.state.is_group_to_choice_enum = mask & 4 != 0;
        validator.state.type_group_name_entry = group;
        for _ in 0..2 {
          validator.errors.clear();
          assert!(!validator
            .probe_numeric_target::<std::io::Error>(target)
            .unwrap());
          assert!(!validator.errors.is_empty());
          for error in &validator.errors {
            assert_eq!(error.is_multi_type_choice, mask & 1 != 0);
            assert_eq!(error.is_multi_group_choice, mask & 2 != 0);
            assert_eq!(error.is_group_to_choice_enum, mask & 4 != 0);
            assert_eq!(error.type_group_name_entry.as_deref(), group);
          }
        }
      }
    }
  }

  #[test]
  fn failed_numeric_target_proofs_are_cached_without_duplicate_errors() {
    let cddl = crate::cddl_from_str("x = t\nt = uint .eq 1", true).unwrap();
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Integer(0.into()),
      #[cfg(feature = "additional-controls")]
      None,
    );
    let target = Type2::Typename {
      ident: Identifier::from("t"),
      generic_args: None,
      #[cfg(feature = "ast-span")]
      span: (0, 0, 0),
    };

    assert!(!validator
      .probe_numeric_target::<std::io::Error>(&target)
      .unwrap());
    let error_count = validator.errors.len();
    assert!(error_count > 0);
    assert!(!validator
      .probe_numeric_target::<std::io::Error>(&target)
      .unwrap());
    assert_eq!(validator.errors.len(), error_count);
  }

  #[test]
  fn controller_domain_recursion_guard_assumptions_are_not_cached() {
    let cddl = crate::cddl_from_str("x = t\nt = uint .eq 1", true).unwrap();
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Integer(0.into()),
      #[cfg(feature = "additional-controls")]
      None,
    );
    validator.controller_domains.push(ControllerDomain {
      target: Type2::Typename {
        ident: Identifier::from("t"),
        generic_args: None,
        #[cfg(feature = "ast-span")]
        span: (0, 0, 0),
      },
      generic_rules: Vec::new(),
      generic_rule: None,
    });

    validator.state.visited_rules.insert("t\0".into());
    assert!(!validator
      .controller_value_matches_domains::<std::io::Error>(&token::Value::UINT(1))
      .unwrap());
    assert!(validator
      .controller_domain_checks
      .lock()
      .unwrap()
      .is_empty());
    validator.state.visited_rules.clear();
    validator.errors.clear();
    assert!(validator
      .controller_value_matches_domains::<std::io::Error>(&token::Value::UINT(1))
      .unwrap());
  }

  #[test]
  fn controller_domain_cache_includes_operand_value() {
    let cddl = crate::cddl_from_str("x = t\nt = uint .eq 1", true).unwrap();
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Integer(0.into()),
      #[cfg(feature = "additional-controls")]
      None,
    );
    validator.controller_domains.push(ControllerDomain {
      target: Type2::Typename {
        ident: Identifier::from("t"),
        generic_args: None,
        #[cfg(feature = "ast-span")]
        span: (0, 0, 0),
      },
      generic_rules: Vec::new(),
      generic_rule: None,
    });

    assert!(validator
      .controller_value_matches_domains::<std::io::Error>(&token::Value::UINT(1))
      .unwrap());
    assert!(!validator
      .controller_value_matches_domains::<std::io::Error>(&token::Value::UINT(2))
      .unwrap());
  }

  #[cfg(feature = "additional-controls")]
  #[test]
  fn controller_domain_cache_isolates_enabled_feature_sets() {
    let cddl = crate::cddl_from_str("x = t\nt = (uint .eq 1) .feature \"enabled\"", true).unwrap();
    let mut validator = CBORValidator::new(&cddl, Value::Integer(2.into()), None);
    validator.controller_domains.push(ControllerDomain {
      target: Type2::Typename {
        ident: Identifier::from("t"),
        generic_args: None,
        #[cfg(feature = "ast-span")]
        span: (0, 0, 0),
      },
      generic_rules: Vec::new(),
      generic_rule: None,
    });
    for (features, valid) in [
      (None, true),
      (Some(&["enabled"][..]), false),
      (Some(&[][..]), true),
      (Some(&["enabled"][..]), false),
    ] {
      validator.state.enabled_features = features;
      validator.errors.clear();
      assert_eq!(
        validator
          .controller_value_matches_domains::<std::io::Error>(&token::Value::UINT(2))
          .unwrap(),
        valid
      );
      assert_eq!(validator.errors.is_empty(), valid);
    }
    assert_eq!(validator.controller_domain_checks.lock().unwrap().len(), 3);
  }

  #[test]
  fn controller_domain_proofs_are_reused_across_data_locations() {
    let cddl = crate::cddl_from_str("x = t\nt = int .eq -40", true).unwrap();
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Integer((-40).into()),
      #[cfg(feature = "additional-controls")]
      None,
    );
    validator.controller_domains.push(ControllerDomain {
      target: Type2::Typename {
        ident: Identifier::from("t"),
        generic_args: None,
        #[cfg(feature = "ast-span")]
        span: (0, 0, 0),
      },
      generic_rules: Vec::new(),
      generic_rule: None,
    });

    validator.state.data_location = "root[0]".into();
    assert!(validator
      .controller_value_matches_domains::<std::io::Error>(&token::Value::INT(-40))
      .unwrap());
    validator.state.data_location = "root[1]".into();
    assert!(validator
      .controller_value_matches_domains::<std::io::Error>(&token::Value::INT(-40))
      .unwrap());
    assert_eq!(validator.controller_domain_checks.lock().unwrap().len(), 1);
  }

  #[test]
  fn generic_invalid_controller_errors_follow_parent_data_locations() {
    let cddl =
      crate::cddl_from_str("root = int .gt bound<1>\nbound<T> = nint .eq T", true).unwrap();
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Integer(2.into()),
      #[cfg(feature = "additional-controls")]
      None,
    );
    for location in ["root[0]", "root[1]"] {
      validator.state.data_location = location.into();
      validator.errors.clear();
      let Err(Error::Validation(errors)) =
        Visitor::<Error<std::io::Error>>::visit_rule(&mut validator, &cddl.rules[0])
      else {
        panic!("expected an invalid singleton controller");
      };
      assert!(!errors.is_empty());
      assert!(errors.iter().all(|error| error.cbor_location == location));
    }
  }

  #[test]
  fn failed_controller_domain_proofs_are_cached_and_relocated() {
    let cddl = crate::cddl_from_str("x = t\nt = uint .eq 0", true).unwrap();
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Integer(1.into()),
      #[cfg(feature = "additional-controls")]
      None,
    );
    validator.controller_domains.push(ControllerDomain {
      target: Type2::Typename {
        ident: Identifier::from("t"),
        generic_args: None,
        #[cfg(feature = "ast-span")]
        span: (0, 0, 0),
      },
      generic_rules: Vec::new(),
      generic_rule: None,
    });

    validator.state.data_location = "root[0]".into();
    assert!(!validator
      .controller_value_matches_domains::<std::io::Error>(&token::Value::UINT(1))
      .unwrap());
    assert_eq!(validator.controller_domain_checks.lock().unwrap().len(), 1);
    let errors = validator.errors.clone();
    assert!(!errors.is_empty());
    assert!(!validator
      .controller_value_matches_domains::<std::io::Error>(&token::Value::UINT(1))
      .unwrap());
    assert_eq!(validator.errors, errors);

    validator.errors.clear();
    validator.state.data_location = "root[1]".into();
    assert!(!validator
      .controller_value_matches_domains::<std::io::Error>(&token::Value::UINT(1))
      .unwrap());
    assert_eq!(validator.errors.len(), errors.len());
    assert!(validator
      .errors
      .iter()
      .all(|error| error.cbor_location == "root[1]"));
    assert_eq!(validator.controller_domain_checks.lock().unwrap().len(), 1);
  }

  #[test]
  fn group_socket_alternatives_do_not_hide_failed_probes() {
    for (last_choice, succeeds) in [("v .eq 2", false), ("uint .eq 1", true)] {
      let schema = format!(
        "root = {{ $$g }}\n$$g //= (v .eq 1)\n$$g //= ({last_choice})\nv = uint .and &(two: 2)"
      );
      let cddl = crate::cddl_from_str(&schema, true).unwrap();
      let Rule::Type { rule, .. } = &cddl.rules[0] else {
        panic!("expected root type rule");
      };
      let Type2::Map { group, .. } = &rule.value.type_choices[0].type1.type2 else {
        panic!("expected root map");
      };
      let GroupEntry::TypeGroupname { ge, .. } = &group.group_choices[0].group_entries[0].0 else {
        panic!("expected group socket");
      };
      let mut validator = CBORValidator::new(
        &cddl,
        Value::Integer(1.into()),
        #[cfg(feature = "additional-controls")]
        None,
      );
      Visitor::<Error<std::io::Error>>::visit_type_groupname_entry(&mut validator, ge).unwrap();
      assert_eq!(validator.errors.is_empty(), succeeds);
    }
  }

  #[cfg(feature = "additional-controls")]
  #[test]
  fn computed_alternatives_do_not_hide_failed_controller_proofs() {
    let cddl = crate::cddl_from_str(
      "root = 0 .plus values\nvalues = 1 / 1\nbound = uint .eq 2",
      true,
    )
    .unwrap();
    let mut validator = CBORValidator::new(&cddl, Value::Integer(1.into()), None);
    validator.controller_domains.push(ControllerDomain {
      target: Type2::Typename {
        ident: Identifier::from("bound"),
        generic_args: None,
        #[cfg(feature = "ast-span")]
        span: (0, 0, 0),
      },
      generic_rules: Vec::new(),
      generic_rule: None,
    });
    Visitor::<Error<std::io::Error>>::visit_rule(&mut validator, &cddl.rules[0]).unwrap();
    assert!(!validator.errors.is_empty());
  }

  #[test]
  fn named_choices_commit_successful_map_claims() {
    let cddl =
      crate::cddl_from_str("root = t\nt = { a: uint, b: uint }\nt /= { a: uint }", true).unwrap();
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Map(vec![(Value::Text("a".into()), Value::Integer(1.into()))]),
      #[cfg(feature = "additional-controls")]
      None,
    );
    validator.add_error("existing diagnostic".into());
    let prior_errors = validator.errors.clone();
    Visitor::<Error<std::io::Error>>::visit_identifier(&mut validator, &Identifier::from("t"))
      .unwrap();
    assert_eq!(validator.errors, prior_errors);
    assert_eq!(validator.claimed_map_entries, BTreeSet::from([0]));
    assert!(validator.state.visited_rules.is_empty());
  }

  #[test]
  fn diagnostic_deduplication_preserves_order_identity_and_resets() {
    let cddl = crate::cddl_from_str("root = any", true).unwrap();
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Null,
      #[cfg(feature = "additional-controls")]
      None,
    );
    validator.add_error("same reason".into());
    let template = validator.errors[0].clone();
    let mut expected = vec![template.clone()];
    for index in 0..4096 {
      let mut error = template.clone();
      error.cbor_location = format!("root[{index}]");
      expected.push(error);
    }
    let mut cddl_location = template.clone();
    cddl_location.cddl_location = "other rule".into();
    expected.push(cddl_location);
    for mask in 1..8 {
      let mut error = template.clone();
      error.is_multi_type_choice = mask & 1 != 0;
      error.is_multi_group_choice = mask & 2 != 0;
      error.is_group_to_choice_enum = mask & 4 != 0;
      expected.push(error);
    }
    let mut group_name = template;
    group_name.type_group_name_entry = Some("group".into());
    expected.push(group_name);

    validator.extend_unique_errors(
      expected
        .iter()
        .cloned()
        .chain(expected.iter().cloned())
        .collect(),
    );
    assert_eq!(validator.errors, expected);
    let saved = std::mem::take(&mut validator.errors);
    validator.extend_unique_errors(saved.iter().rev().cloned().collect());
    assert_eq!(
      validator.errors,
      saved.into_iter().rev().collect::<Vec<_>>()
    );
    validator.errors.truncate(1);
    validator.extend_unique_errors(expected.clone());
    assert_eq!(validator.errors.len(), expected.len());
    assert_eq!(validator.errors[0], expected.last().unwrap().clone());
  }

  #[test]
  fn large_closed_maps_retain_all_unexpected_key_diagnostics() {
    let cddl = crate::cddl_from_str("root = { a: uint }", true).unwrap();
    let mut entries = vec![(Value::Text("a".into()), Value::Integer(1.into()))];
    entries.extend((0..4096u64).map(|key| (Value::Integer(key.into()), Value::Null)));
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Map(entries),
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(Validator::<Error<std::io::Error>>::validate(&mut validator).is_err());
    assert_eq!(validator.errors.len(), 4096);
    for (index, error) in validator.errors.iter().enumerate() {
      assert_eq!(
        error.reason,
        format!("unexpected key {:?}", Value::Integer((index as u64).into()))
      );
    }
  }

  #[test]
  fn ordinary_optional_groups_leave_the_unwrap_budget_unused() {
    let cddl =
      crate::cddl_from_str("root = { ? (a: int // b: int), id: uint } / {}", true).unwrap();
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Map(Vec::new()),
      #[cfg(feature = "additional-controls")]
      None,
    );
    Validator::<Error<std::io::Error>>::validate(&mut validator).unwrap();
    assert_eq!(
      validator
        .map_unwrap_budget
        .remaining
        .load(Ordering::Relaxed),
      MAX_MAP_UNWRAP_REPLAYS
    );
  }

  #[test]
  fn each_validation_gets_its_own_map_unwrap_budget() {
    let cddl = crate::cddl_from_str("root = { ~m }\nm = { a: int // b: tstr }", true).unwrap();
    let mut validator = CBORValidator::new(
      &cddl,
      Value::Map(vec![(Value::Text("b".into()), Value::Text("word".into()))]),
      #[cfg(feature = "additional-controls")]
      None,
    );
    // The second arm requires one replay on each validation.
    for _ in 0..2 {
      Validator::<Error<std::io::Error>>::validate(&mut validator).unwrap();
      assert_eq!(
        validator
          .map_unwrap_budget
          .remaining
          .load(Ordering::Relaxed),
        MAX_MAP_UNWRAP_REPLAYS - 1
      );
    }
  }

  #[cfg(not(feature = "additional-controls"))]
  #[test]
  fn validate() -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        tcpflagbytes = bstr .bits flags
        flags = &(
          fin: 8,
          syn: 9,
          rst: 10,
          psh: 11,
          ack: 12,
          urg: 13,
          ece: 14,
          cwr: 15,
          ns: 0,
        ) / (4..7) ; data offset bits
      "#
    );

    let cbor = Value::Bytes(vec![0x90, 0x6d]);

    let cddl = crate::cddl_from_str(cddl, true)?;

    let mut cv = CBORValidator::new(&cddl, cbor);
    cv.validate()?;

    Ok(())
  }

  #[cfg(feature = "additional-controls")]
  #[test]
  fn validate_abnfb_1() -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        oid = bytes .abnfb ("oid" .det cbor-tags-oid)
        roid = bytes .abnfb ("roid" .det cbor-tags-oid)
 
        cbor-tags-oid = '
          oid = 1*arc
          roid = *arc
          arc = [nlsb] %x00-7f
          nlsb = %x81-ff *%x80-ff
        '
      "#
    );

    let sha256_oid = "2.16.840.1.101.3.4.2.1";

    let cbor = Value::Bytes(sha256_oid.as_bytes().to_vec());

    let cddl = cddl_from_str(cddl, true)?;

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    cv.validate()?;

    Ok(())
  }

  #[cfg(feature = "additional-controls")]
  #[test]
  fn validate_feature() -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        v = JC<"v", 2>
        JC<J, C> = J .feature "json" / C .feature "cbor"
      "#
    );

    let cddl = cddl_from_str(cddl, true);
    if let Err(e) = &cddl {
      println!("{}", e);
    }

    let cbor = Value::Integer(2.into());

    let cddl = cddl.unwrap();

    let mut cv = CBORValidator::new(&cddl, cbor, Some(&["cbor"]));
    cv.validate()?;

    Ok(())
  }

  #[test]
  fn validate_type_choice_alternate() -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        tester = [ $vals ]
        $vals /= 12
        $vals /= 13
      "#
    );

    let cddl = cddl_from_str(cddl, true);
    if let Err(e) = &cddl {
      println!("{}", e);
    }

    let cbor = Value::from(ciborium::cbor!([13]).unwrap());

    let cddl = cddl.unwrap();

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    cv.validate()?;

    Ok(())
  }

  #[test]
  fn validate_group_choice_alternate_in_array(
  ) -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        tester = [$$val]
        $$val //= (
          type: 10,
          data: uint
        )
        $$val //= (
          type: 11,
          data: tstr
        )
      "#
    );

    let cddl = cddl_from_str(cddl, true);
    if let Err(e) = &cddl {
      println!("{}", e);
    }

    let cbor = Value::from(ciborium::cbor!([11, "test"]).unwrap());

    let cddl = cddl.unwrap();

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    cv.validate()?;

    Ok(())
  }

  #[test]
  fn validate_tdate_tag() -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        root = time
      "#
    );

    let cddl = cddl_from_str(cddl, true);
    if let Err(e) = &cddl {
      println!("{}", e);
    }

    let cbor = Value::Tag(1, Box::from(Value::Float(1680965875.01_f64)));

    let cddl = cddl.unwrap();

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    cv.validate()?;

    Ok(())
  }

  #[cfg(feature = "additional-controls")]
  #[test]
  fn validate_abnfb_2() -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        ; Binary ABNF Test Schema
        test_cbor = {
          61285: sub_map
        }
        
        sub_map = {
          1: signature_abnf
        }
        
        signature = bytes .size 64
        
        signature_abnf = signature .abnfb '     
        ANYDATA
        ANYDATA = *OCTET

        OCTET =  %x00-FF
        '
      "#
    );

    let cddl = cddl_from_str(cddl, true);
    if let Err(e) = &cddl {
      println!("{}", e);
    }

    let cbor = Value::Map(vec![(
      Value::Integer(61285.into()),
      Value::Map(vec![(
        Value::Integer(1.into()),
        Value::Bytes(b"test".to_vec()),
      )]),
    )]);

    let cddl = cddl.unwrap();

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    cv.validate()?;

    Ok(())
  }

  #[test]
  fn multi_type_choice_type_rule_array_validation(
  ) -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        Ref = nil / refShort / refFull

        blobSize = uint
        hashID = uint .lt 23
        hashName = text
        hashDigest = bytes
        
        refShort = [ blobSize, hashID, hashDigest ]
        refFull = { 1: blobSize, 2: hashName, 3: hashDigest }
      "#
    );

    let cddl = cddl_from_str(cddl, true);
    if let Err(e) = &cddl {
      println!("{}", e);
    }

    let cbor = Value::Array(vec![
      Value::Integer(3.into()),
      Value::Integer(2.into()),
      Value::Bytes(
        base16::decode("BA7816BF8F01CFEA414140DE5DAE2223B00361A396177A9CB410FF61F20015AD").unwrap(),
      ),
    ]);

    let cddl = cddl.unwrap();

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    cv.validate()?;

    Ok(())
  }

  #[test]
  fn tagged_data_in_array_validation() -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        start = [ * help ]

        help = #6.123(bstr)
      "#
    );

    let cddl = cddl_from_str(cddl, true);
    if let Err(e) = &cddl {
      println!("{}", e);
    }

    let cbor = Value::Array(vec![Value::Tag(
      123,
      Box::from(Value::Bytes(base16::decode("00").unwrap())),
    )]);

    let cddl = cddl.unwrap();

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    cv.validate()?;

    Ok(())
  }

  #[test]
  fn test_conditional_array_validation() {
    let cddl_str = r#"
        NestedPart = [
          disposition: 0,
          language: tstr,
          partIndex: uint,
          ( NullPart // SinglePart )
        ]

        NullPart = ( cardinality: 0 )
        SinglePart = (
            cardinality: 1,
            contentType: tstr,
            content: bstr
        )
    "#;

    let cddl = cddl_from_str(cddl_str, true).unwrap();

    // Test data: A SinglePart with 6 elements (disposition, language, partIndex, cardinality, contentType, content)
    let cbor_data = Value::Array(vec![
      Value::Integer(0.into()),              // disposition
      Value::Text("en".to_string()),         // language: tstr
      Value::Integer(1.into()),              // partIndex: uint
      Value::Integer(1.into()),              // cardinality: single (1)
      Value::Text("text/plain".to_string()), // contentType: tstr
      Value::Bytes(b"hello world".to_vec()), // content: bstr
    ]);

    let mut validator = CBORValidator::new(
      &cddl,
      cbor_data,
      #[cfg(feature = "additional-controls")]
      None,
    );
    let result = validator.validate();

    // This should pass but currently fails
    assert!(
      result.is_ok(),
      "Validation should succeed for SinglePart structure: {:?}",
      result
    );
  }

  #[test]
  fn extract_cbor() {
    let cbor = Value::Float(1.23);
    let cddl = cddl_from_str("start = any", true).unwrap();
    let cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert_eq!(cv.extract_cbor(), Value::Float(1.23));
  }

  #[test]
  fn validate_number_accepts_float_and_int() -> std::result::Result<(), Box<dyn std::error::Error>>
  {
    for (cddl, cbor) in [
      ("x = number", Value::Float(2.0)),
      ("x = number", Value::Integer(5.into())),
      ("x = number .eq 5", Value::Integer(5.into())),
      ("x = number .ge 1.0", Value::Float(2.5)),
    ] {
      let cddl_ast = cddl_from_str(cddl, true)?;
      let mut cv = CBORValidator::new(
        &cddl_ast,
        cbor.clone(),
        #[cfg(feature = "additional-controls")]
        None,
      );
      assert!(cv.validate().is_ok(), "{} should accept {:?}", cddl, cbor);
    }

    Ok(())
  }

  #[test]
  fn validate_bstr_size_range() -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        m = { field: bstr .size (16..1000) }
        "#
    );

    let cddl = cddl_from_str(cddl, true)?;

    // Test valid byte string length
    let valid_bytes = vec![0u8; 100];
    let valid_cbor = Value::Map(vec![(
      Value::Text("field".to_string()),
      Value::Bytes(valid_bytes),
    )]);

    let mut cv = CBORValidator::new(
      &cddl,
      valid_cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(cv.validate().is_ok());

    // Test byte string that's too short
    let short_bytes = vec![0u8; 10];
    let short_cbor = Value::Map(vec![(
      Value::Text("field".to_string()),
      Value::Bytes(short_bytes),
    )]);

    let mut cv = CBORValidator::new(
      &cddl,
      short_cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(cv.validate().is_err());

    // Test byte string that's too long
    let long_bytes = vec![0u8; 1500];
    let long_cbor = Value::Map(vec![(
      Value::Text("field".to_string()),
      Value::Bytes(long_bytes),
    )]);

    let mut cv = CBORValidator::new(
      &cddl,
      long_cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(cv.validate().is_err());

    Ok(())
  }

  #[test]
  fn validate_bstr_size_exclusive_range() -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        m = { field: bstr .size (16...1000) }
      "#
    );

    let cddl = cddl_from_str(cddl, true)?;

    // Test valid byte string length (17 bytes - should pass)
    let valid_bytes = vec![0u8; 17];
    let valid_cbor = Value::Map(vec![(
      Value::Text("field".to_string()),
      Value::Bytes(valid_bytes),
    )]);

    let mut cv = CBORValidator::new(
      &cddl,
      valid_cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(cv.validate().is_ok());

    // Test boundary case (16 bytes - should pass)
    let boundary_bytes = vec![0u8; 16];
    let boundary_cbor = Value::Map(vec![(
      Value::Text("field".to_string()),
      Value::Bytes(boundary_bytes),
    )]);

    let mut cv = CBORValidator::new(
      &cddl,
      boundary_cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(cv.validate().is_ok());

    Ok(())
  }

  #[test]
  fn validate_nested_cbor() -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        root = {
            foo: bstr .cbor bar
        }

        bar = {
            a: text,
            b: int,
            c: bstr
        }
        "#
    );

    let cddl = cddl_from_str(cddl, true)?;

    // Create valid inner CBOR map
    let inner_cbor = ciborium::cbor!({
        "a" => "test",
        "b" => -42,
        "c" => ciborium::value::Value::Bytes(b"bytes".to_vec())
    })?;

    // Serialize inner CBOR to bytes
    let mut inner_bytes = Vec::new();
    ciborium::ser::into_writer(&inner_cbor, &mut inner_bytes)?;

    // Create outer CBOR map containing the bytes
    let outer_cbor = Value::Map(vec![(
      Value::Text("foo".to_string()),
      Value::Bytes(inner_bytes),
    )]);

    // Test valid case
    let mut cv = CBORValidator::new(
      &cddl,
      outer_cbor.clone(),
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(cv.validate().is_ok());

    // Test invalid inner CBOR (missing required field)
    let invalid_inner = ciborium::cbor!({
        "a" => "test",
        "b" => -42
        // missing "c" field
    })?;

    let mut invalid_bytes = Vec::new();
    ciborium::ser::into_writer(&invalid_inner, &mut invalid_bytes)?;

    let invalid_outer = Value::Map(vec![(
      Value::Text("foo".to_string()),
      Value::Bytes(invalid_bytes),
    )]);

    let mut cv = CBORValidator::new(
      &cddl,
      invalid_outer,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(cv.validate().is_err());

    Ok(())
  }

  #[test]
  fn validate_nested_cbor_in_array() -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl = indoc!(
      r#"
        root = [
            foo: bstr .cbor bar
        ]

        bar = {
            a: text,
            b: int,
            c: bstr
        }
        "#
    );

    let cddl = cddl_from_str(cddl, true)?;

    // Create valid inner CBOR map
    let inner_cbor = ciborium::cbor!({
        "a" => "test",
        "b" => -42,
        "c" => ciborium::value::Value::Bytes(b"bytes".to_vec())
    })?;

    // Serialize inner CBOR to bytes
    let mut inner_bytes = Vec::new();
    ciborium::ser::into_writer(&inner_cbor, &mut inner_bytes)?;

    // Create outer CBOR array containing the bytes
    let outer_cbor = Value::Array(vec![Value::Bytes(inner_bytes)]);

    // Test valid case
    let mut cv = CBORValidator::new(
      &cddl,
      outer_cbor.clone(),
      #[cfg(feature = "additional-controls")]
      None,
    );
    cv.validate()?;
    assert!(
      cv.validate().is_ok(),
      // "Nested array with wildcard should validate successfully"
    );

    // Test invalid inner CBOR (missing required field)
    let invalid_inner = ciborium::cbor!({
        "a" => "test",
        "b" => -42
        // missing "c" field
    })?;

    let mut invalid_bytes = Vec::new();
    ciborium::ser::into_writer(&invalid_inner, &mut invalid_bytes)?;

    let invalid_outer = Value::Array(vec![Value::Bytes(invalid_bytes)]);

    let mut cv = CBORValidator::new(
      &cddl,
      invalid_outer,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(cv.validate().is_err());

    Ok(())
  }

  #[test]
  fn validate_nested_arrays() -> std::result::Result<(), Box<dyn std::error::Error>> {
    // Test with explicit array type
    let cddl = indoc!(
      r#"
        array = [0, [* int]]
      "#
    );

    let cbor = Value::from(ciborium::cbor!([0, [1, 2]]).unwrap());
    let cddl = cddl_from_str(cddl, true)?;

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    cv.validate()?;

    // Test with named arrays
    let cddl = indoc!(
      r#"
        root = [0, inner]
        inner = [* int]
      "#
    );

    let cbor = Value::from(ciborium::cbor!([0, [1, 2]]).unwrap());
    let cddl = cddl_from_str(cddl, true)?;

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    cv.validate()?;

    // Test with explicit array literals
    let cddl = indoc!(
      r#"
        direct = [1, [2, 3]]
      "#
    );

    let cbor = Value::from(ciborium::cbor!([1, [2, 3]]).unwrap());
    let cddl = cddl_from_str(cddl, true)?;

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    cv.validate()?; // If this passes, our fix works

    Ok(())
  }

  #[test]
  fn validate_direct_nested_array() -> std::result::Result<(), Box<dyn std::error::Error>> {
    // Simplest possible case with explicit literal array
    let cddl = indoc!(
      r#"
        direct = [1, [2, 3]]
        "#
    );

    let cbor = Value::from(ciborium::cbor!([1, [2, 3]]).unwrap());
    let cddl = cddl_from_str(cddl, true)?;

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );

    // Print detailed information for debugging
    match cv.validate() {
      Ok(_) => println!("Validation successful!"),
      Err(e) => {
        eprintln!("Validation error: {}", e);
        if let Error::Validation(errors) = &e {
          for (i, err) in errors.iter().enumerate() {
            eprintln!("Error {}: {} at {}", i, err.reason, err.cbor_location);
          }
        }
        return Err(e.into());
      }
    }

    Ok(())
  }

  #[test]
  fn validate_recursive_structures() -> std::result::Result<(), Box<dyn std::error::Error>> {
    // Test case for issue #248: stack overflow with recursive structures
    let cddl = indoc!(
      r#"
        Tree = {
          root: Node
        }

        Node = [
          value: text,
          children: [* Node]
        ]
      "#
    );

    let cddl = cddl_from_str(cddl, true)?;

    // Create a nested tree structure
    let cbor = Value::from(ciborium::cbor!({
      "root" => ["value", [["child1", []], ["child2", []]]]
    })?);

    // This should not cause a stack overflow
    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );

    // The validation should complete without stack overflow
    let result = cv.validate();

    // The structure should be valid
    assert!(
      result.is_ok(),
      "Recursive structure validation should not cause stack overflow"
    );

    Ok(())
  }

  #[test]
  fn test_issue_221_empty_map_with_extra_keys_cbor() {
    // This test reproduces issue #221 for CBOR
    // CDDL schema defines an empty map: root = {}
    // CBOR has extra keys
    // This should FAIL validation but currently passes

    let cddl_str = "root = {}";
    let cddl = cddl_from_str(cddl_str, true).unwrap();

    // Create a CBOR map with extra keys
    let cbor_data = Value::Map(vec![(
      Value::Text("x".to_string()),
      Value::Text("y".to_string()),
    )]);

    let mut validator = CBORValidator::new(
      &cddl,
      cbor_data,
      #[cfg(feature = "additional-controls")]
      None,
    );

    // This should fail but currently passes (the bug)
    let result = validator.validate();
    assert!(
      result.is_err(),
      "CBOR validation should fail for extra keys in empty map schema"
    );

    // Verify the error message is what we expect
    if let Err(Error::Validation(errors)) = result {
      assert_eq!(errors.len(), 1);
      assert!(errors[0].reason.contains("expected empty map"));
    } else {
      panic!("Expected validation error but got something else");
    }
  }

  #[test]
  fn test_empty_map_schema_with_empty_cbor() -> std::result::Result<(), Box<dyn std::error::Error>>
  {
    // This should pass - empty map schema with empty CBOR map
    let cddl_str = "root = {}";
    let cddl = cddl_from_str(cddl_str, true)?;

    // Create an empty CBOR map
    let cbor_data = Value::Map(vec![]);

    let mut validator = CBORValidator::new(
      &cddl,
      cbor_data,
      #[cfg(feature = "additional-controls")]
      None,
    );

    let result = validator.validate();
    assert!(
      result.is_ok(),
      "CBOR validation should pass for empty map with empty map schema"
    );

    Ok(())
  }

  #[test]
  fn test_issue_221_reproduce_exact_scenario_cbor(
  ) -> std::result::Result<(), Box<dyn std::error::Error>> {
    // This test reproduces the exact scenario from issue #221 for CBOR
    let cddl_str = "root = {}";
    let cddl = cddl_from_str(cddl_str, true)?;

    // Create CBOR equivalent of {"x": "y"}
    let cbor_data = Value::Map(vec![(
      Value::Text("x".to_string()),
      Value::Text("y".to_string()),
    )]);

    let mut validator = CBORValidator::new(
      &cddl,
      cbor_data,
      #[cfg(feature = "additional-controls")]
      None,
    );

    let result = validator.validate();

    // Before the fix, this would incorrectly pass. After the fix, it should fail.
    match result {
      Err(Error::Validation(errors)) => {
        assert!(!errors.is_empty(), "Should have validation errors");
        let error_message = &errors[0].reason;
        assert!(
          error_message.contains("expected empty map"),
          "Error message should indicate expected empty map, got: {}",
          error_message
        );
      }
      Ok(_) => panic!(
        "Issue #221 bug detected: CBOR validation incorrectly passed for extra keys in empty map"
      ),
      Err(other) => panic!("Unexpected error type: {:?}", other),
    }

    Ok(())
  }

  #[cfg(feature = "additional-controls")]
  #[test]
  fn validate_abnf_with_det_typename_controller(
  ) -> std::result::Result<(), Box<dyn std::error::Error>> {
    let cddl_str = indoc!(
      r#"
        start = modified-date-time

        modified-date-time = text .abnf modified-dt-abnf
        modified-dt-abnf = "modified-dt" .det rfc3339z

        rfc3339z = '
           date-fullyear   = 4DIGIT
           date-month      = 2DIGIT
           date-mday       = 2DIGIT
           time-hour       = 2DIGIT
           time-minute     = 2DIGIT
           time-second     = 2DIGIT
           time-secfrac    = "." 1*DIGIT
           DIGIT           =  %x30-39
           partial-time    = time-hour ":" time-minute ":" time-second [time-secfrac]
           full-date       = date-fullyear "-" date-month "-" date-mday
           modified-dt     = full-date ["T" partial-time "Z"]
        '
      "#
    );

    let cbor = Value::Text("1985-04-12T23:20:50.52Z".to_string());
    let cddl = cddl_from_str(cddl_str, true)?;
    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    cv.validate()?;

    // Also test that an invalid datetime is correctly rejected
    let cbor_invalid = Value::Text("not-a-date".to_string());
    let mut cv_invalid = CBORValidator::new(
      &cddl,
      cbor_invalid,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(
      cv_invalid.validate().is_err(),
      "Expected validation to fail for invalid datetime value"
    );

    Ok(())
  }

  #[test]
  fn multi_type_choice_array_optional_no_error() {
    let cddl_str = r#"
      root = [? item]
      item = uint / tstr
    "#;
    let cddl = cddl_from_str(cddl_str, true).unwrap();
    let cbor = Value::Array(vec![Value::Integer(42.into())]);
    let cbor1 = Value::Array(vec![Value::Text(String::from("test-string"))]);

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    let mut cv1 = CBORValidator::new(
      &cddl,
      cbor1,
      #[cfg(feature = "additional-controls")]
      None,
    );

    assert!(
      cv.validate().is_ok(),
      "Optional multi-type-choice should pass for a valid element"
    );
    assert!(
      cv1.validate().is_ok(),
      "Optional multi-type-choice should pass for a valid element"
    );
  }

  #[test]
  fn multi_type_choice_array_zero_or_more_no_error() {
    let cddl_str = r#"
      root = [* item]
      item = uint / tstr
    "#;
    let cddl = cddl_from_str(cddl_str, true).unwrap();
    let cbor = Value::Array(vec![
      Value::Integer(1.into()),
      Value::Text("hello".to_string()),
    ]);
    let cbor_empty = Value::Array(vec![]);

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    let mut cv_empty = CBORValidator::new(
      &cddl,
      cbor_empty,
      #[cfg(feature = "additional-controls")]
      None,
    );

    assert!(
      cv.validate().is_ok(),
      "Zero-or-more multi-type-choice should pass for valid elements"
    );
    assert!(
      cv_empty.validate().is_ok(),
      "Zero-or-more multi-type-choice should pass for valid elements"
    );
  }

  #[test]
  fn multi_type_choice_array_one_or_more_fails_empty() {
    let cddl_str = r#"
      root = [+ item]
      item = uint / tstr
    "#;
    let cddl = cddl_from_str(cddl_str, true).unwrap();
    let cbor = Value::Array(vec![]);

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(
      cv.validate().is_err(),
      "One-or-more with empty array should fail validation"
    );
  }

  #[test]
  fn multi_type_choice_array_one_or_more_single_type_passes() {
    // One-or-more with a single matching type (not a type choice) should pass.
    let cddl_str = r#"
      root = [+ uint]
    "#;
    let cddl = cddl_from_str(cddl_str, true).unwrap();
    let cbor = Value::Array(vec![Value::Integer(1.into()), Value::Integer(2.into())]);

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(
      cv.validate().is_ok(),
      "One-or-more with matching uint elements should pass"
    );
  }

  #[test]
  fn multi_type_choice_array_wrong_type_single_fails() {
    // Array with element that doesn't match the single expected type should fail.
    let cddl_str = r#"
      root = [+ uint]
    "#;
    let cddl = cddl_from_str(cddl_str, true).unwrap();
    let cbor = Value::Array(vec![Value::Text("not a uint".to_string())]);

    let mut cv = CBORValidator::new(
      &cddl,
      cbor,
      #[cfg(feature = "additional-controls")]
      None,
    );
    assert!(
      cv.validate().is_err(),
      "Array with non-matching type should fail validation"
    );
  }
}
