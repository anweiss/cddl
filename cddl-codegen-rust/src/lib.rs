//! Generate Rust source code from CDDL definitions.
//!
//! This crate contains the code-generation engine used by `cddl-derive`, but
//! exposes it as a regular Rust library for build scripts, command-line tools,
//! and applications that need to transform CDDL before generating code.
//!
//! Use [`generate_rust_code`] for the default configuration, or
//! [`generate_rust_code_with_options`] to customize the generated output.
//!
#![doc = include_str!("../README.md")]

/// The parser and AST version used by this code-generation engine.
pub use cddl;

use cddl::ast::{
  Group, GroupChoice, GroupEntry, MemberKey, Occur, Rule, Type, Type1, Type2, TypeChoice, TypeRule,
  ValueMemberKeyEntry, CDDL,
};
use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write;

/// Errors that can occur during code generation.
#[derive(Debug)]
pub enum CodegenError {
  /// CDDL parsing failed.
  ParseError(String),
  /// A Rust type alias cycle cannot be emitted.
  AliasCycle(String),
  /// A choice can recurse on the same input without consuming a container.
  NonProgressingChoice(String),
  /// An opt-in configuration has conflicting type names.
  ConfigurationError(String),
  /// Formatting error.
  FmtError(std::fmt::Error),
}

impl std::fmt::Display for CodegenError {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self {
      CodegenError::ParseError(msg) => write!(f, "CDDL parse error: {}", msg),
      CodegenError::AliasCycle(name) => write!(f, "cyclic type alias involving '{}'", name),
      CodegenError::NonProgressingChoice(name) => {
        write!(f, "recursive choice '{name}' does not consume input")
      }
      CodegenError::ConfigurationError(msg) => write!(f, "codegen configuration error: {}", msg),
      CodegenError::FmtError(e) => write!(f, "formatting error: {}", e),
    }
  }
}

impl std::error::Error for CodegenError {
  fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
    match self {
      CodegenError::FmtError(error) => Some(error),
      _ => None,
    }
  }
}

impl From<std::fmt::Error> for CodegenError {
  fn from(e: std::fmt::Error) -> Self {
    CodegenError::FmtError(e)
  }
}

/// Caller-supplied configuration for code generation.
///
/// Every field is opt-in; the default is the behaviour that existed before
/// these options were introduced. See
/// <https://github.com/anweiss/cddl/issues/641>.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct CodegenOptions {
  /// Internal lowering mode: retain tag identity until encoding is inferred.
  preserve_tag_names: bool,
  /// Rust type to generate for CDDL `any`. Defaults to `serde_json::Value`.
  ///
  /// Set this to `ciborium::Value` for a CBOR-first schema. Individual fields
  /// can still be overridden through `substitutions`.
  pub any_type: Option<String>,
  /// Emit `#[non_exhaustive]` on generated structs and enums, so that adding a
  /// field or variant later is not a breaking change for downstream crates.
  pub non_exhaustive: bool,
  /// Append an `Other(String)` catch-all variant to generated enums, so that a
  /// value added to the schema later deserializes instead of failing.
  pub other_variant: bool,
  /// Name fundamental CDDL types through generated Rust aliases.
  pub fundamental_aliases: bool,
  /// Replace generated types with hand-written Rust types.
  ///
  /// A key is either a CDDL rule name (`"label"`), which replaces every
  /// reference to that rule and suppresses its definition, or a
  /// rule-qualified field name (`"manifest.data"`), which replaces just that
  /// field.
  pub substitutions: BTreeMap<String, String>,
}

impl CodegenOptions {
  /// The Rust type to use for CDDL `any`.
  fn any_type(&self) -> &str {
    self.any_type.as_deref().unwrap_or(DEFAULT_ANY_TYPE)
  }

  /// Whether any option would change the generated output.
  fn is_default(&self) -> bool {
    *self == Self::default()
  }
}

/// The Rust type CDDL `any` maps to unless overridden.
pub(crate) const DEFAULT_ANY_TYPE: &str = "serde_json::Value";

/// A generated Rust type definition.
#[derive(Debug, Clone, PartialEq)]
pub enum RustTypeDef {
  Struct {
    name: String,
    fields: Vec<RustField>,
    doc: Vec<String>,
    deny_unknown_fields: bool,
  },
  TypeAlias {
    name: String,
    target: String,
    doc: Vec<String>,
  },
  Enum {
    name: String,
    variants: Vec<RustEnumVariant>,
    doc: Vec<String>,
    group_choice: bool,
    preserve_wire: bool,
  },
}

/// A field within a generated Rust struct.
#[derive(Debug, Clone, PartialEq)]
pub struct RustField {
  pub name: String,
  pub original_name: String,
  /// Original containing rule, retained when fields move into group helpers.
  pub source_rule: Option<String>,
  pub integer_key: Option<i128>,
  pub rust_type: String,
  pub is_optional: bool,
  pub doc: Vec<String>,
  pub is_boxed: bool,
  /// The CBOR tag this field's CDDL type carries, if any (see
  /// https://github.com/anweiss/cddl/issues/639).
  pub tag: Option<TaggedPrelude>,
  /// Encoding inferred through aliases, without changing the public Rust type.
  pub encoding: Option<Encoding>,
  /// A typed map key consumes entries from the enclosing map.
  pub flatten: bool,
  /// An included group uses a routed, flattened representation.
  pub flatten_group: bool,
  /// A substituted group retains an opaque flattened object.
  pub flatten_object: bool,
  /// Named keys claimed by this choice, including nested choices.
  pub group_keys: Vec<GroupKey>,
  /// Route this group or typed key without losing CBOR tags in Serde's buffer.
  pub preserve_wire: bool,
  /// Outer tags and catch-all behavior of a flattened map's key type.
  pub key_wire_tags: WireTags,
}

/// Wire key claimed by a flattened group.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum GroupKey {
  Text(String),
  Integer(i128),
}

/// Outer CBOR tags accepted by a type's decoder.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct WireTags {
  pub tags: BTreeSet<u64>,
  pub any: bool,
  /// The decoder has a native, untagged alternative other than null.
  pub bare: bool,
  /// The decoder explicitly accepts untagged null.
  pub null: bool,
}

impl WireTags {
  fn is_plain(&self) -> bool {
    self.tags.is_empty() && !self.any
  }

  fn guard(&self, variable: &str, allow_bare: bool) -> String {
    if self.any {
      return "true".into();
    }
    let patterns = allow_bare
      .then(|| "None".into())
      .into_iter()
      .chain(self.tags.iter().map(|tag| format!("Some({tag})")))
      .collect::<Vec<_>>()
      .join(" | ");
    format!("matches!({variable}, {patterns})")
  }
}

/// Wire encoding to apply separately from a generated Rust type's representation.
#[derive(Debug, Clone, PartialEq)]
pub enum Encoding {
  Bytes,
  Tag(TaggedPrelude),
  ExplicitTag(u64, Option<Box<Encoding>>),
  Container(String, Vec<Option<Encoding>>),
}

impl Encoding {
  fn wire_tag(&self) -> Option<u64> {
    match self {
      Self::Tag(tag) => Some(tag.tag),
      Self::ExplicitTag(tag, _) => Some(*tag),
      Self::Container(base, args) if base == "Option" || base == "Box" => {
        args.first()?.as_ref()?.wire_tag()
      }
      _ => None,
    }
  }

  fn has_tag(&self) -> bool {
    match self {
      Self::Container(_, args) => args.iter().flatten().any(Self::has_tag),
      _ => self.wire_tag().is_some(),
    }
  }

  fn has_bytes(&self) -> bool {
    match self {
      Self::Bytes => true,
      Self::ExplicitTag(_, inner) => inner.as_deref().is_some_and(Self::has_bytes),
      Self::Container(_, args) => args.iter().flatten().any(Self::has_bytes),
      Self::Tag(_) => false,
    }
  }

  fn spec_with_default(&self, tag_mod: &str, default: &str) -> String {
    self.spec_with_bytes(tag_mod, default, "serde_with::Bytes")
  }

  fn spec_with_bytes(&self, tag_mod: &str, default: &str, bytes: &str) -> String {
    match self {
      Self::Bytes => bytes.into(),
      Self::Tag(tag) => format!("{}::{}::Adapter", tag_mod, tag.ident),
      Self::ExplicitTag(tag, inner) => format!(
        "{}::Tagged<{}, {}>",
        tag_mod,
        tag,
        inner.as_ref().map_or_else(
          || "serde_with::Same".into(),
          |e| e.spec_with_bytes(tag_mod, default, bytes)
        )
      ),
      Self::Container(base, args) => {
        let args = args
          .iter()
          .map(|arg| {
            arg
              .as_ref()
              .map(|e| e.spec_with_bytes(tag_mod, default, bytes))
              .unwrap_or_else(|| default.into())
          })
          .collect::<Vec<_>>()
          .join(", ");
        if base.is_empty() {
          format!("({})", args)
        } else {
          format!("{}<{}>", base, args)
        }
      }
    }
  }

  fn tags(&self, tags: &mut Vec<TaggedPrelude>) {
    match self {
      Self::Tag(tag) if !tags.contains(tag) => tags.push(*tag),
      Self::Container(_, args) => {
        for arg in args.iter().flatten() {
          arg.tags(tags);
        }
      }
      Self::ExplicitTag(_, inner) => {
        if let Some(inner) = inner.as_ref() {
          inner.tags(tags);
        }
      }
      _ => {}
    }
  }
}

type AliasMap = BTreeMap<String, (String, Option<TaggedPrelude>)>;

fn alias_encoding(
  ty: &str,
  aliases: &AliasMap,
  visiting: &mut Vec<String>,
) -> Result<Option<Encoding>, CodegenError> {
  let ty = ty.trim();
  if let Some((target, tag)) = aliases.get(ty) {
    if visiting.iter().any(|name| name == ty) {
      return Err(CodegenError::AliasCycle(ty.into()));
    }
    visiting.push(ty.into());
    let encoding = if let Some(tag) = tag {
      Some(Encoding::Tag(*tag))
    } else {
      alias_encoding(target, aliases, visiting)?
    };
    visiting.pop();
    return Ok(encoding);
  }
  if ty == "Vec<u8>" {
    return Ok(Some(Encoding::Bytes));
  }
  let (base, args) = if ty.starts_with('(') && ty.ends_with(')') {
    ("", &ty[1..ty.len() - 1])
  } else if let Some(open) = ty.find('<').filter(|_| ty.ends_with('>')) {
    (&ty[..open], &ty[open + 1..ty.len() - 1])
  } else {
    return Ok(None);
  };
  let args = split_generic_args(args)
    .iter()
    .map(|arg| alias_encoding(arg, aliases, visiting))
    .collect::<Result<Vec<_>, _>>()?;
  if let Some(tag) = base
    .strip_prefix("__CddlExplicitTag")
    .and_then(|s| s.parse().ok())
  {
    return Ok(Some(Encoding::ExplicitTag(
      tag,
      args.into_iter().next().flatten().map(Box::new),
    )));
  }
  Ok(
    args
      .iter()
      .any(Option::is_some)
      .then(|| Encoding::Container(base.into(), args)),
  )
}

fn encoding_aliases(
  defs: &[RustTypeDef],
  metadata: &[RustTypeDef],
  opts: &CodegenOptions,
) -> AliasMap {
  let mut aliases: AliasMap = defs
    .iter()
    .chain(metadata.iter())
    .filter_map(|def| {
      if let RustTypeDef::TypeAlias { name, target, .. } = def {
        Some((name.clone(), (target.clone(), None)))
      } else {
        None
      }
    })
    .collect();
  for tag in TAGGED_PRELUDE_TYPES {
    aliases.insert(tag_encoding_name(tag.ident), (tag.inner.into(), Some(*tag)));
  }
  if opts.fundamental_aliases {
    aliases.insert("Any".into(), (opts.any_type().into(), None));
    for (ident, target) in FUNDAMENTAL_TYPES
      .iter()
      .filter(|(_, ty)| *ty == "Vec<u8>" || *ty == "()")
    {
      aliases
        .entry(to_pascal_case(ident))
        .or_insert_with(|| ((*target).into(), None));
    }
  }
  aliases
}

fn apply_alias_encodings(
  cddl: &CDDL<'_>,
  defs: &mut [RustTypeDef],
  opts: &CodegenOptions,
  root: Option<&str>,
) -> Result<(), CodegenError> {
  let metadata_opts = CodegenOptions {
    preserve_tag_names: true,
    ..opts.clone()
  };
  let metadata = collect_type_defs(cddl, &CommentMap::default(), &metadata_opts, root)?;
  let aliases = encoding_aliases(defs, &metadata, opts);
  for name in aliases.keys() {
    if root.is_none() || root == Some(name.as_str()) {
      alias_encoding(name, &aliases, &mut Vec::new())?;
    }
  }
  let choices: BTreeMap<_, _> = metadata
    .iter()
    .filter_map(|def| match def {
      RustTypeDef::Enum { name, variants, .. } => Some((name.as_str(), variants.as_slice())),
      _ => None,
    })
    .collect();
  let helper_names: BTreeSet<_> = root
    .map(|root| included_group_helpers(defs, root))
    .unwrap_or_default()
    .iter()
    .filter_map(|def| match def {
      RustTypeDef::Struct { name, .. } | RustTypeDef::Enum { name, .. } => Some(name.clone()),
      _ => None,
    })
    .collect();
  for def in defs.iter_mut() {
    let name = def_name(def);
    if root.is_some() && root != Some(name) && !helper_names.contains(name) {
      continue;
    }
    let corresponding = metadata.iter().find(|def| def_name(def) == name);
    match (def, corresponding) {
      (
        RustTypeDef::Struct { name, fields, .. },
        Some(RustTypeDef::Struct {
          fields: original, ..
        }),
      ) => {
        apply_field_encodings(name, fields, original, opts, &aliases, &choices)?;
      }
      (
        RustTypeDef::Enum { variants, .. },
        Some(RustTypeDef::Enum {
          variants: original, ..
        }),
      ) => {
        apply_variant_encodings(variants, original, &aliases, &choices)?;
      }
      _ => {}
    }
  }
  mark_wire_choices(defs, &metadata, opts);
  Ok(())
}

fn apply_variant_encodings(
  variants: &mut [RustEnumVariant],
  original: &[RustEnumVariant],
  aliases: &AliasMap,
  choices: &BTreeMap<&str, &[RustEnumVariant]>,
) -> Result<(), CodegenError> {
  for (variant, original) in variants.iter_mut().zip(original) {
    let Some(ty) = &original.inner_type else {
      continue;
    };
    variant.encoding = alias_encoding(ty, aliases, &mut Vec::new())?;
    collect_wire_tags(
      ty,
      aliases,
      choices,
      &mut BTreeSet::new(),
      &mut variant.wire_tags,
    )?;
  }
  Ok(())
}

fn collect_wire_tags<'a>(
  ty: &'a str,
  aliases: &'a AliasMap,
  choices: &BTreeMap<&'a str, &'a [RustEnumVariant]>,
  visited: &mut BTreeSet<&'a str>,
  wire: &mut WireTags,
) -> Result<(), CodegenError> {
  let ty = ty.trim();
  if !visited.insert(ty) {
    return Ok(());
  }
  if let Some((target, tag)) = aliases.get(ty) {
    if let Some(tag) = tag {
      wire.tags.insert(tag.tag);
    } else {
      collect_wire_tags(target, aliases, choices, visited, wire)?;
    }
  } else if let Some(inner) = transparent_type_inner(ty, "Option") {
    wire.null = true;
    collect_wire_tags(inner, aliases, choices, visited, wire)?;
  } else if let Some(inner) = transparent_type_inner(ty, "Box") {
    collect_wire_tags(inner, aliases, choices, visited, wire)?;
  } else if let Some(tag) = alias_encoding(ty, aliases, &mut Vec::new())?.and_then(|e| e.wire_tag())
  {
    wire.tags.insert(tag);
  } else if ty.trim_start_matches("::") == "ciborium::Value" {
    wire.any = true;
  } else if let Some(variants) = choices.get(ty) {
    for variant in *variants {
      if let Some(inner) = &variant.inner_type {
        collect_wire_tags(inner, aliases, choices, visited, wire)?;
      } else if variant.rename.is_some() {
        wire.bare = true;
      } else {
        wire.null = true;
      }
    }
  } else if ty == "()" {
    wire.null = true;
  } else {
    wire.bare = true;
  }
  Ok(())
}

fn def_name(def: &RustTypeDef) -> &str {
  match def {
    RustTypeDef::Struct { name, .. }
    | RustTypeDef::TypeAlias { name, .. }
    | RustTypeDef::Enum { name, .. } => name,
  }
}

fn type_tokens(ty: &str) -> impl Iterator<Item = &str> {
  ty.split(|c: char| !c.is_alphanumeric() && c != '_' && c != ':' && c != '#')
}

fn has_wire_payload(def: &RustTypeDef) -> bool {
  fn has_bytes(ty: &str) -> bool {
    ty.match_indices("Vec<u8>").any(|(index, _)| {
      !ty[..index]
        .chars()
        .next_back()
        .is_some_and(|c| c.is_alphanumeric() || c == '_' || c == ':')
    })
  }
  match def {
    RustTypeDef::TypeAlias { target, .. } => has_bytes(target),
    RustTypeDef::Struct { fields, .. } => {
      buffers_group_map(fields) || fields.iter().any(|field| has_bytes(&field.rust_type))
    }
    RustTypeDef::Enum {
      variants,
      preserve_wire,
      ..
    } => {
      *preserve_wire
        || variants.iter().any(|variant| {
          variant.inline_payload || variant.inner_type.as_deref().is_some_and(has_bytes)
        })
    }
  }
}

fn is_wire_sensitive_type(ty: &str, opts: &CodegenOptions) -> bool {
  ty.starts_with("__cddl_encoding::")
    || ty.starts_with("__CddlExplicitTag")
    || ty.trim_start_matches("::") == "ciborium::Value"
    || (opts.fundamental_aliases
      && (matches!(ty, "Bstr" | "Bytes" | "Biguint" | "Bignint" | "Bigint")
        || (ty == "Any" && opts.any_type().trim_start_matches("::") == "ciborium::Value")))
}

fn mark_wire_choices(defs: &mut [RustTypeDef], metadata: &[RustTypeDef], opts: &CodegenOptions) {
  let mut wire_sensitive = BTreeSet::new();
  let mut dependents: BTreeMap<_, Vec<_>> = BTreeMap::new();
  let mut pending = Vec::new();
  for def in metadata {
    let name = def_name(def);
    if has_wire_payload(def) && wire_sensitive.insert(name) {
      pending.push(name);
    }
    for ty in referenced_fundamental_aliases(std::slice::from_ref(def)) {
      if is_wire_sensitive_type(&ty, opts) {
        if wire_sensitive.insert(name) {
          pending.push(name);
        }
      } else {
        dependents.entry(ty).or_default().push(name);
      }
    }
  }
  while let Some(name) = pending.pop() {
    for &dependent in dependents.get(name).into_iter().flatten() {
      if wire_sensitive.insert(dependent) {
        pending.push(dependent);
      }
    }
  }
  for def in defs {
    if !wire_sensitive.contains(def_name(def)) {
      continue;
    }
    match def {
      RustTypeDef::Struct { fields, .. } => mark_wire_fields(fields, &wire_sensitive),
      RustTypeDef::Enum { preserve_wire, .. } => *preserve_wire = true,
      RustTypeDef::TypeAlias { .. } => {}
    }
  }
}

fn mark_wire_fields(fields: &mut [RustField], wire_sensitive: &BTreeSet<&str>) {
  for field in fields {
    if field.flatten_group {
      field.preserve_wire = wire_sensitive.contains(field.rust_type.as_str());
    } else if field.flatten {
      field.preserve_wire = generic_args(&field.rust_type)
        .first()
        .is_some_and(|key| type_tokens(key).any(|ty| wire_sensitive.contains(ty)));
    }
  }
}

fn apply_field_encodings(
  name: &str,
  fields: &mut [RustField],
  metadata_fields: &[RustField],
  opts: &CodegenOptions,
  aliases: &AliasMap,
  choices: &BTreeMap<&str, &[RustEnumVariant]>,
) -> Result<(), CodegenError> {
  for field in fields {
    if field.tag.is_some() || field_substitution(name, field, opts).is_some() {
      continue;
    }
    let encoding_type = metadata_fields
      .iter()
      .find(|f| f.name == field.name)
      .map_or(field.rust_type.as_str(), |f| f.rust_type.as_str());
    match alias_encoding(encoding_type, aliases, &mut Vec::new())? {
      Some(Encoding::Tag(tag)) => field.tag = Some(tag),
      encoding => field.encoding = encoding,
    }
    if field.flatten {
      if let Some(key) = generic_args(encoding_type).first() {
        collect_wire_tags(
          key,
          aliases,
          choices,
          &mut BTreeSet::new(),
          &mut field.key_wire_tags,
        )?;
      }
    }
  }
  Ok(())
}

/// A CDDL prelude type that is defined as a CBOR tag wrapping a simpler value.
///
/// RFC 8610 Appendix D defines these as `#6.N(...)`. The generated Rust type is
/// the *inner* type, with a serde helper that applies the tag on the wire.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TaggedPrelude {
  /// The CDDL identifier, e.g. `tdate`.
  pub ident: &'static str,
  /// The CBOR tag number, e.g. 0 for `tdate`.
  pub tag: u64,
  /// The Rust type the tag wraps, e.g. `String`.
  pub inner: &'static str,
}

/// The prelude types that are CBOR tags, and the tag each one carries.
///
/// | CDDL | Definition | Tag |
/// |---|---|---|
/// | `tdate` | `#6.0(tstr)` | 0 |
/// | `time` | `#6.1(number)` | 1 |
/// | `uri` | `#6.32(tstr)` | 32 |
/// | `b64url` | `#6.33(tstr)` | 33 |
/// | `b64legacy` | `#6.34(tstr)` | 34 |
/// | `regexp` | `#6.35(tstr)` | 35 |
const TAGGED_PRELUDE_TYPES: &[TaggedPrelude] = &[
  TaggedPrelude {
    ident: "tdate",
    tag: 0,
    inner: "String",
  },
  TaggedPrelude {
    ident: "time",
    tag: 1,
    inner: EPOCH_TYPE,
  },
  TaggedPrelude {
    ident: "uri",
    tag: 32,
    inner: "String",
  },
  TaggedPrelude {
    ident: "b64url",
    tag: 33,
    inner: "String",
  },
  TaggedPrelude {
    ident: "b64legacy",
    tag: 34,
    inner: "String",
  },
  TaggedPrelude {
    ident: "regexp",
    tag: 35,
    inner: "String",
  },
];

/// Look up the CBOR tag for a CDDL prelude identifier.
pub(crate) fn tagged_prelude(ident: &str) -> Option<TaggedPrelude> {
  TAGGED_PRELUDE_TYPES
    .iter()
    .copied()
    .find(|t| t.ident == ident)
}

/// A variant within a generated Rust enum.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct RustEnumVariant {
  pub name: String,
  pub inner_type: Option<String>,
  pub doc: Vec<String>,
  /// The CDDL string literal this variant corresponds to, used to emit a
  /// `#[serde(rename = ...)]` attribute when it differs from the variant name.
  pub rename: Option<String>,
  /// A generated struct payload owned by this variant.
  pub inline_payload: bool,
  /// Indirection needed to give a recursive variant a finite size.
  pub is_boxed: bool,
  /// CBOR encoding applied to the variant's payload.
  pub encoding: Option<Encoding>,
  /// Outer tags accepted by the variant, including through named choices.
  pub wire_tags: WireTags,
}

impl RustEnumVariant {
  fn payload_type(&self) -> Option<String> {
    self.inner_type.as_ref().map(|inner| {
      if self.is_boxed {
        format!("Box<{inner}>")
      } else {
        inner.clone()
      }
    })
  }

  fn decoded_payload(&self) -> &'static str {
    match (self.encoding.is_some(), self.is_boxed) {
      (true, true) => "Box::new(v.0)",
      (true, false) => "v.0",
      (false, _) => "v",
    }
  }
}

/// Clean a slice of raw comment texts (each the substring following `;`) into
/// trimmed documentation lines, dropping bare newline markers.
fn clean_comment_lines(raw: &[&str]) -> Vec<String> {
  raw
    .iter()
    .filter(|c| **c != "\n")
    .map(|c| c.trim().to_string())
    .filter(|c| !c.is_empty())
    .collect()
}

/// Doc comment lines attached directly to a rule in the AST (the contiguous
/// `; ...` block immediately above it), as populated by the parser.
fn ast_rule_doc(rule: &Rule<'_>) -> Vec<String> {
  rule
    .comments_before_rule()
    .map(|c| clean_comment_lines(&c.0))
    .unwrap_or_default()
}

/// Doc comment lines attached directly to a group entry in the AST: its leading
/// comment block followed by any trailing same-line comment.
fn ast_entry_doc(entry: &GroupEntry<'_>) -> Vec<String> {
  let (leading, trailing) = match entry {
    GroupEntry::ValueMemberKey {
      leading_comments,
      trailing_comments,
      ..
    }
    | GroupEntry::TypeGroupname {
      leading_comments,
      trailing_comments,
      ..
    } => (leading_comments, trailing_comments),
    GroupEntry::InlineGroup { .. } => return Vec::new(),
  };

  let mut docs = Vec::new();
  if let Some(c) = leading {
    docs.extend(clean_comment_lines(&c.0));
  }
  if let Some(c) = trailing {
    docs.extend(clean_comment_lines(&c.0));
  }
  docs
}

/// Prefer the rule's AST-attached doc comments; fall back to recovering them
/// from the raw source via the line-indexed `CommentMap` when the AST carries
/// none (e.g. a build configuration without `ast-comments`).
fn ast_or_map_rule_doc(rule: &Rule<'_>, line: usize, comments: &CommentMap) -> Vec<String> {
  let ast = ast_rule_doc(rule);
  if ast.is_empty() {
    comments.docs_for(line)
  } else {
    ast
  }
}

/// Doc comments extracted from CDDL source, indexed by 1-based source line.
///
/// CDDL comments (`; ...`) that appear on their own line immediately above a
/// rule or field become "leading" documentation, and a comment trailing a
/// definition on the same line is appended after it. Together they are emitted
/// as Rust doc comments on the generated types and fields.
#[derive(Debug, Default)]
pub(crate) struct CommentMap {
  /// For each 1-based line, the cleaned text of a stand-alone comment line.
  pure: Vec<Option<String>>,
  /// For each 1-based line, the cleaned text of a trailing comment.
  trailing: Vec<Option<String>>,
}

impl CommentMap {
  /// Build a comment map from raw CDDL source text.
  pub(crate) fn new(source: &str) -> Self {
    // Index 0 is a placeholder so that lines are addressable 1-based.
    let mut pure = vec![None];
    let mut trailing = vec![None];

    for line in source.lines() {
      let (code, comment) = split_comment(line);
      match comment {
        Some(c) => {
          let cleaned = c.trim().to_string();
          if code.trim().is_empty() {
            pure.push(Some(cleaned));
            trailing.push(None);
          } else {
            pure.push(None);
            trailing.push(Some(cleaned));
          }
        }
        None => {
          pure.push(None);
          trailing.push(None);
        }
      }
    }

    CommentMap { pure, trailing }
  }

  /// Collect the doc comment lines associated with the given 1-based source
  /// line: any contiguous stand-alone comment lines directly above it, followed
  /// by a trailing comment on the line itself.
  pub(crate) fn docs_for(&self, line: usize) -> Vec<String> {
    let mut docs = Vec::new();

    // Walk upward over contiguous stand-alone comment lines. The range is empty
    // when `line <= 1`, so there is no risk of unsigned underflow.
    for l in (1..line).rev() {
      match self.pure.get(l).and_then(|c| c.as_ref()) {
        Some(c) => docs.push(c.clone()),
        None => break,
      }
    }
    docs.reverse();

    if let Some(Some(c)) = self.trailing.get(line) {
      docs.push(c.clone());
    }

    docs
  }
}

/// Split a CDDL source line into its code portion and an optional trailing
/// comment (the text following `;`, excluding the `;` itself). Semicolons
/// inside text strings (`"..."`) or byte strings (`'...'`) are ignored.
fn split_comment(line: &str) -> (&str, Option<&str>) {
  let bytes = line.as_bytes();
  let mut in_dquote = false;
  let mut in_squote = false;
  let mut i = 0;
  while i < bytes.len() {
    match bytes[i] {
      b'\\' if in_dquote || in_squote => {
        // Skip escaped character.
        i += 1;
      }
      b'"' if !in_squote => in_dquote = !in_dquote,
      b'\'' if !in_dquote => in_squote = !in_squote,
      b';' if !in_dquote && !in_squote => {
        return (&line[..i], Some(&line[i + 1..]));
      }
      _ => {}
    }
    i += 1;
  }
  (line, None)
}

fn rule_substitutions(opts: &CodegenOptions) -> BTreeMap<String, String> {
  opts
    .substitutions
    .iter()
    .filter(|(key, _)| !key.contains('.'))
    .map(|(key, value)| (to_pascal_case(key), value.clone()))
    .collect()
}

/// Apply caller-supplied options to the collected type definitions.
///
/// Lowering retains substituted group references; this rewrites their types
/// along with the other already-generated Rust type strings.
fn apply_options(defs: &mut Vec<RustTypeDef>, opts: &CodegenOptions) {
  if opts.is_default() {
    return;
  }

  // Rule-level substitutions replace every reference to a rule, so the rule's
  // own definition is dropped.
  let rule_subs = rule_substitutions(opts);

  if !rule_subs.is_empty() {
    defs.retain(|d| {
      let name = match d {
        RustTypeDef::Struct { name, .. }
        | RustTypeDef::TypeAlias { name, .. }
        | RustTypeDef::Enum { name, .. } => name,
      };
      !rule_subs.contains_key(name)
    });
  }

  let any_type = opts.any_type();

  for def in defs.iter_mut() {
    match def {
      RustTypeDef::Struct { name, fields, .. } => {
        for field in fields.iter_mut() {
          if let Some(sub) = field_substitution(name, field, opts) {
            // An explicit substitution replaces the type outright, so any CBOR
            // tag inferred from the original prelude type no longer applies.
            field.rust_type.clone_from(sub);
            field.tag = None;
            continue;
          }

          rewrite_type(&mut field.rust_type, &rule_subs, any_type);
        }
      }
      RustTypeDef::TypeAlias { target, .. } => {
        rewrite_type(target, &rule_subs, any_type);
      }
      RustTypeDef::Enum { variants, .. } => {
        for variant in variants.iter_mut() {
          if let Some(inner) = variant.inner_type.as_mut() {
            rewrite_type(inner, &rule_subs, any_type);
          }
        }
      }
    }
  }
}

/// Rewrite a generated Rust type string in place, applying rule substitutions
/// and the configured `any` type.
///
/// Types are matched on identifier boundaries so that a substitution for rule
/// `Label` does not also rewrite `LabelSet`, and so that substitutions apply
/// inside containers such as `Vec<Label>` and `Option<Label>`.
fn rewrite_type(ty: &mut String, rule_subs: &BTreeMap<String, String>, any_type: &str) {
  if rule_subs.is_empty() && any_type == DEFAULT_ANY_TYPE {
    return;
  }

  let mut out = String::with_capacity(ty.len());
  let mut token = String::new();

  let flush = |token: &mut String, out: &mut String| {
    if token.is_empty() {
      return;
    }
    if token == DEFAULT_ANY_TYPE {
      out.push_str(any_type);
    } else if let Some(sub) = rule_subs.get(token.as_str()) {
      out.push_str(sub);
    } else {
      out.push_str(token);
    }
    token.clear();
  };

  for c in ty.chars() {
    if c.is_alphanumeric() || c == '_' || c == ':' || c == '#' {
      token.push(c);
    } else {
      flush(&mut token, &mut out);
      out.push(c);
    }
  }
  flush(&mut token, &mut out);

  *ty = out;
}

/// Convert a generated Rust type name back to the CDDL-style name used as a
/// substitution key, so that callers can write `"manifest.data"` rather than
/// having to know the PascalCase name codegen chose.
fn to_cddl_lookup_name(rust_name: &str) -> String {
  pascal_to_cddl_name(rust_name)
}

fn field_substitution<'a>(
  name: &str,
  field: &RustField,
  opts: &'a CodegenOptions,
) -> Option<&'a String> {
  let rule = field
    .source_rule
    .as_deref()
    .map(to_pascal_case)
    .unwrap_or_else(|| name.to_owned());
  let key = format!("{}.{}", to_cddl_lookup_name(&rule), field.original_name);
  opts.substitutions.get(&key).or_else(|| {
    field.source_rule.as_ref().and_then(|rule| {
      opts
        .substitutions
        .get(&format!("{}.{}", rule, field.original_name))
    })
  })
}

/// Generate Rust source code for all rules in a CDDL document using default
/// options.
pub fn generate_rust_code(source: &str) -> Result<String, CodegenError> {
  generate_rust_code_with_options(source, &CodegenOptions::default())
}

/// Generate Rust source code for all rules in a CDDL document.
pub fn generate_rust_code_with_options(
  source: &str,
  opts: &CodegenOptions,
) -> Result<String, CodegenError> {
  let cddl = cddl::pest_bridge::cddl_from_pest_str(source)
    .map_err(|error| CodegenError::ParseError(error.to_string()))?;
  generate_rust_code_from_ast(&cddl, source, opts)
}

/// Generate Rust source code for one named rule in a CDDL document.
///
/// `rule_name` is the CDDL identifier. `output_name` can override the
/// generated Rust type name. Lookup normalizes `rule_name` to its generated
/// PascalCase name, as the attribute macro does.
pub fn generate_rust_code_for_rule(
  source: &str,
  rule_name: &str,
  output_name: Option<&str>,
  opts: &CodegenOptions,
) -> Result<String, CodegenError> {
  let cddl = cddl::pest_bridge::cddl_from_pest_str(source)
    .map_err(|error| CodegenError::ParseError(error.to_string()))?;
  generate_rust_code_for_rule_from_ast(&cddl, source, rule_name, output_name, opts)
}

/// Generate Rust source code for all rules in a parsed CDDL AST.
///
/// `source` supplies fallback documentation for nodes without AST comments;
/// its line numbers must correspond to the AST spans. For an AST assembled
/// from multiple documents, pass `""` to use only AST-attached comments and
/// avoid associating nodes with unrelated source lines. The caller is
/// responsible for resolving duplicate rules and conflicting fields.
pub fn generate_rust_code_from_ast(
  cddl: &CDDL<'_>,
  source: &str,
  opts: &CodegenOptions,
) -> Result<String, CodegenError> {
  let defs = lower_rust_types_from_ast(cddl, source, opts)?;
  render_rust_types(&defs, opts)
}

/// Lower a parsed CDDL document into editable Rust type definitions.
///
/// The returned definitions include expanded group helpers, inferred field
/// encodings, recursive boxing, and aliases and substitutions requested in
/// `opts`. See [`generate_rust_code_from_ast`] for the `source` contract.
pub fn lower_rust_types_from_ast(
  cddl: &CDDL<'_>,
  source: &str,
  opts: &CodegenOptions,
) -> Result<Vec<RustTypeDef>, CodegenError> {
  let comments = CommentMap::new(source);
  let mut type_defs = collect_type_defs(cddl, &comments, opts, None)?;
  reject_nonprogressing_choices(&type_defs, None)?;
  append_fundamental_aliases(cddl, &mut type_defs, opts, true)?;
  apply_alias_encodings(cddl, &mut type_defs, opts, None)?;
  Ok(type_defs)
}

/// Render editable Rust type definitions, normally using the same options as
/// [`lower_rust_types_from_ast`].
///
/// Lowering options are already reflected in `defs`; rendering does not
/// reapply substitutions or infer encodings from CDDL. If you change a type
/// or wire key, update its associated encoding and group routing metadata as
/// necessary. The caller must keep references and generated names consistent.
pub fn render_rust_types(
  defs: &[RustTypeDef],
  opts: &CodegenOptions,
) -> Result<String, CodegenError> {
  render_type_defs(defs, opts)
}

/// Generate Rust source code for a single named rule in a parsed CDDL AST.
///
/// `rule_name` is the CDDL identifier. If `output_name` is provided, the
/// generated type will use that name instead of the name derived from the CDDL
/// rule. Lookup normalizes `rule_name` to its generated PascalCase name, as the
/// attribute macro does. See [`generate_rust_code_from_ast`] for the `source`
/// contract.
pub fn generate_rust_code_for_rule_from_ast(
  cddl: &CDDL<'_>,
  source: &str,
  rule_name: &str,
  output_name: Option<&str>,
  opts: &CodegenOptions,
) -> Result<String, CodegenError> {
  let comments = CommentMap::new(source);
  let rust_rule_name = to_pascal_case(rule_name);
  let mut type_defs = collect_type_defs(cddl, &comments, opts, Some(&rust_rule_name))?;
  reject_nonprogressing_choices(&type_defs, Some(&rust_rule_name))?;
  let mut fundamental_aliases = append_fundamental_aliases(cddl, &mut type_defs, opts, false)?;
  apply_alias_encodings(cddl, &mut type_defs, opts, Some(&rust_rule_name))?;
  let mut key_aliases = known_type_aliases(&type_defs);
  let mut group_helpers = included_group_helpers(&type_defs, &rust_rule_name);
  let mut matching = find_type_def(type_defs, &rust_rule_name, rule_name)?;
  let mut output = String::new();
  let emit_name = output_name.unwrap_or(&rust_rule_name);
  let tag_mod = single_tag_module(emit_name);
  let epoch_type = format!("{tag_mod}::Epoch");
  let replacements = BTreeMap::from([(EPOCH_TYPE.into(), epoch_type.clone())]);
  for def in std::iter::once(&mut matching)
    .chain(group_helpers.iter_mut())
    .chain(fundamental_aliases.iter_mut())
  {
    rewrite_def_types(def, &replacements);
  }
  render_fundamental_aliases(
    &mut output,
    &mut matching,
    &mut group_helpers,
    &fundamental_aliases,
    emit_name,
    &mut key_aliases,
  )?;
  let exact_name = emit_name.strip_prefix("r#").unwrap_or(emit_name);
  scope_group_helpers(
    &mut matching,
    &mut group_helpers,
    &rust_rule_name,
    emit_name,
    &format!("__cddl_groups_{}", exact_name),
  );
  render_single_type(
    &mut output,
    &matching,
    emit_name,
    opts,
    &group_helpers,
    &key_aliases,
    &tag_mod,
  )?;
  Ok(output)
}

fn find_type_def(
  type_defs: Vec<RustTypeDef>,
  rust_rule_name: &str,
  rule_name: &str,
) -> Result<RustTypeDef, CodegenError> {
  type_defs
    .into_iter()
    .find(|d| match d {
      RustTypeDef::Struct { name, .. }
      | RustTypeDef::TypeAlias { name, .. }
      | RustTypeDef::Enum { name, .. } => name == rust_rule_name,
    })
    .ok_or_else(|| {
      CodegenError::ParseError(format!(
        "no rule matching '{}' found in CDDL definition",
        rule_name
      ))
    })
}

fn render_fundamental_aliases(
  output: &mut String,
  matching: &mut RustTypeDef,
  group_helpers: &mut [RustTypeDef],
  fundamental_aliases: &[RustTypeDef],
  emit_name: &str,
  key_aliases: &mut BTreeMap<String, String>,
) -> Result<(), CodegenError> {
  let exact_name = emit_name.strip_prefix("r#").unwrap_or(emit_name);
  let alias_mod = format!("__cddl_prelude_{}", exact_name);
  let mut scoped_defs = group_helpers.to_vec();
  scoped_defs.push(matching.clone());
  let used = referenced_fundamental_aliases(&scoped_defs);
  let aliases: Vec<_> = fundamental_aliases
    .iter()
    .filter(|def| matches!(def, RustTypeDef::TypeAlias { name, .. } if used.contains(name)))
    .collect();
  if aliases.is_empty() {
    return Ok(());
  }

  writeln!(output, "#[doc(hidden)]")?;
  writeln!(output, "#[allow(non_snake_case)]")?;
  writeln!(output, "pub mod {} {{", alias_mod)?;
  // Unqualified configured types retain their caller-module meaning.
  writeln!(output, "    #[allow(unused_imports)] use super::*;")?;
  let mut scoped: BTreeMap<String, String> = BTreeMap::new();
  for def in aliases {
    if let RustTypeDef::TypeAlias { name, target, doc } = def {
      let target = render_fundamental_alias(output, name, target, doc, &alias_mod, &mut scoped)?;
      key_aliases.insert(format!("{}::{}", alias_mod, name), target);
    }
  }
  writeln!(output, "}}")?;
  for def in std::iter::once(matching).chain(group_helpers.iter_mut()) {
    rewrite_def_types(def, &scoped);
  }
  Ok(())
}

fn render_fundamental_alias(
  output: &mut String,
  name: &str,
  target: &str,
  doc: &[String],
  alias_mod: &str,
  scoped: &mut BTreeMap<String, String>,
) -> Result<String, CodegenError> {
  let paths: BTreeMap<_, _> = target
    .split(|c: char| !c.is_alphanumeric() && c != '_' && c != ':' && c != '#')
    .filter_map(|token| {
      if let Some(path) = token.strip_prefix("self::") {
        Some((token.into(), format!("super::{}", path)))
      } else if token.starts_with("super::") {
        Some((token.into(), format!("super::{}", token)))
      } else {
        None
      }
    })
    .collect();
  let mut target = target.to_string();
  rewrite_type(&mut target, &paths, DEFAULT_ANY_TYPE);
  render_type_alias(output, name, &target, doc)?;
  scoped.insert(name.to_string(), format!("{}::{}", alias_mod, name));
  Ok(target)
}

fn render_single_type(
  output: &mut String,
  matching: &RustTypeDef,
  emit_name: &str,
  opts: &CodegenOptions,
  group_helpers: &[RustTypeDef],
  key_aliases: &BTreeMap<String, String>,
  tag_mod: &str,
) -> Result<(), CodegenError> {
  let exact_name = emit_name.strip_prefix("r#").unwrap_or(emit_name);
  let group_mod = format!("__cddl_groups_{}", exact_name);
  let mut scoped_defs = group_helpers.to_vec();
  scoped_defs.push(matching.clone());
  let used = referenced_fundamental_aliases(&scoped_defs);
  render_tag_helpers(
    output,
    tag_mod,
    &scoped_defs,
    used.contains(&format!("{tag_mod}::Epoch"))
      || (opts.fundamental_aliases && used.contains(&format!("__cddl_prelude_{exact_name}::Time"))),
  )?;
  match matching {
    RustTypeDef::Struct {
      fields,
      doc,
      deny_unknown_fields,
      ..
    } => {
      render_struct(
        output,
        emit_name,
        fields,
        doc,
        tag_mod,
        opts,
        *deny_unknown_fields,
      )?;
    }
    RustTypeDef::TypeAlias { target, doc, .. } => {
      render_type_alias(output, emit_name, target, doc)?;
    }
    RustTypeDef::Enum {
      variants,
      doc,
      group_choice,
      preserve_wire,
      ..
    } => {
      render_enum(
        output,
        emit_name,
        variants,
        doc,
        opts,
        key_aliases,
        (*group_choice, *preserve_wire, tag_mod),
      )?;
    }
  }
  if !group_helpers.is_empty() {
    writeln!(
      output,
      "#[doc(hidden)] #[allow(non_snake_case)] pub mod {group_mod} {{"
    )?;
    writeln!(output, "    #[allow(unused_imports)] use super::*;")?;
    let tag_mod = format!("super::{tag_mod}");
    for def in group_helpers {
      render_definition(output, def, opts, key_aliases, &tag_mod)?;
    }
    writeln!(output, "}}")?;
  }
  Ok(())
}

fn single_tag_module(emit_name: &str) -> String {
  let suffix = emit_name.strip_prefix("r#").unwrap_or(emit_name);
  format!("{TAG_HELPER_MOD}_{suffix}")
}

fn rewrite_def_types(def: &mut RustTypeDef, replacements: &BTreeMap<String, String>) {
  match def {
    RustTypeDef::Struct { fields, .. } => {
      for field in fields {
        rewrite_type(&mut field.rust_type, replacements, DEFAULT_ANY_TYPE);
      }
    }
    RustTypeDef::TypeAlias { target, .. } => rewrite_type(target, replacements, DEFAULT_ANY_TYPE),
    RustTypeDef::Enum { variants, .. } => {
      for inner in variants.iter_mut().filter_map(|v| v.inner_type.as_mut()) {
        rewrite_type(inner, replacements, DEFAULT_ANY_TYPE);
      }
    }
  }
}

fn scope_group_helpers(
  root: &mut RustTypeDef,
  helpers: &mut [RustTypeDef],
  rule_name: &str,
  output_name: &str,
  module: &str,
) {
  let root_name = BTreeMap::from([(rule_name.to_string(), output_name.to_string())]);
  rewrite_def_types(root, &root_name);
  let mut qualified = BTreeMap::new();
  for helper in helpers {
    // Explicit caller-relative substitutions move one level into the helper
    // module; bare names retain their meaning through `use super::*`.
    let paths = referenced_fundamental_aliases(std::slice::from_ref(helper))
      .into_iter()
      .filter_map(|path| {
        if let Some(tail) = path.strip_prefix("self::") {
          Some((path.clone(), format!("super::{}", tail)))
        } else if path.starts_with("super::") {
          Some((path.clone(), format!("super::{}", path)))
        } else {
          None
        }
      })
      .collect();
    rewrite_def_types(helper, &paths);
    rewrite_def_types(helper, &root_name);
    if let RustTypeDef::Struct { name, .. } | RustTypeDef::Enum { name, .. } = helper {
      qualified.insert(name.clone(), format!("{}::{}", module, name));
    }
  }
  rewrite_def_types(root, &qualified);
}

fn known_type_aliases(defs: &[RustTypeDef]) -> BTreeMap<String, String> {
  defs
    .iter()
    .filter_map(|def| match def {
      RustTypeDef::TypeAlias { name, target, .. } => Some((name.clone(), target.clone())),
      _ => None,
    })
    .collect()
}

/// Convert a PascalCase struct name to a CDDL-style kebab-case identifier.
pub fn pascal_to_cddl_name(pascal: &str) -> String {
  let mut result = String::with_capacity(pascal.len() + 4);
  for (i, c) in pascal.chars().enumerate() {
    if c.is_uppercase() {
      if i > 0 {
        result.push('-');
      }
      result.push(c.to_lowercase().next().unwrap());
    } else {
      result.push(c);
    }
  }
  result
}

#[cfg(test)]
fn generate_all_types(
  cddl: &CDDL<'_>,
  source: &str,
  opts: &CodegenOptions,
) -> Result<String, CodegenError> {
  generate_rust_code_from_ast(cddl, source, opts)
}

#[cfg(test)]
fn generate_single_type(
  cddl: &CDDL<'_>,
  rule_name: &str,
  output_name: Option<&str>,
  source: &str,
  opts: &CodegenOptions,
) -> Result<String, CodegenError> {
  generate_rust_code_for_rule_from_ast(cddl, source, rule_name, output_name, opts)
}

// --- Internal helpers (unchanged from original codegen) ---

fn collect_type_defs(
  cddl: &CDDL<'_>,
  comments: &CommentMap,
  opts: &CodegenOptions,
  root: Option<&str>,
) -> Result<Vec<RustTypeDef>, CodegenError> {
  // Group type rules by their generated Rust name in a single pass so that
  // socket/plug alternates (e.g. `$foo /= int` and `$foo /= tstr`) can be
  // merged into a single enum instead of producing duplicate definitions.
  let mut type_rule_alternates: std::collections::HashMap<String, Vec<&Rule<'_>>> =
    std::collections::HashMap::new();
  for rule in &cddl.rules {
    if let Rule::Type {
      rule: type_rule, ..
    } = rule
    {
      type_rule_alternates
        .entry(to_pascal_case(type_rule.name.ident))
        .or_default()
        .push(rule);
    }
  }

  let mut defs = Vec::new();
  let rule_subs = rule_substitutions(opts);
  let mut groups = GroupLowerer::new(cddl, comments, opts, &rule_subs);
  let mut merged: std::collections::HashSet<String> = std::collections::HashSet::new();
  for rule in cddl
    .rules
    .iter()
    .filter(|rule| !rule_is_substituted(rule, &rule_subs))
  {
    match rule {
      Rule::Type {
        rule: type_rule, ..
      } => {
        let name = to_pascal_case(type_rule.name.ident);
        let alternates = type_rule_alternates.get(&name);
        if alternates.map(|a| a.len()).unwrap_or(0) > 1 {
          // Multiple type rules share this name (socket/plug alternates).
          // Merge all of their type choices into a single enum, emitting it
          // once at the position of the first alternate.
          if merged.insert(name.clone()) {
            let doc = ast_or_map_rule_doc(rule, type_rule.name.span.2, comments);
            defs.push(merge_type_rules_to_enum(
              &name,
              alternates.unwrap(),
              comments,
              doc,
              &mut groups,
            )?);
          }
        } else {
          let doc = ast_or_map_rule_doc(rule, type_rule.name.span.2, comments);
          if let Some(def) = type_rule_to_rust_def(type_rule, comments, doc, opts, &mut groups)? {
            defs.push(def);
          }
        }
      }
      Rule::Group {
        rule: group_rule, ..
      } => {
        let name = to_pascal_case(group_rule.name.ident);
        let doc = ast_or_map_rule_doc(rule, group_rule.name.span.2, comments);
        let fields = groups.entry_fields(&group_rule.entry, &name, group_rule.name.ident)?;
        defs.push(RustTypeDef::Struct {
          name,
          fields,
          doc,
          deny_unknown_fields: false,
        });
      }
    }
  }
  defs.extend(groups.helpers);
  apply_recursive_boxing(&mut defs);
  apply_options(&mut defs, opts);
  reject_unsupported_tag_choices(&defs, root, &groups.unsupported_tag_choices)?;
  Ok(defs)
}

fn reject_unsupported_tag_choices(
  defs: &[RustTypeDef],
  root: Option<&str>,
  unsupported: &BTreeSet<String>,
) -> Result<(), CodegenError> {
  if unsupported.is_empty() {
    return Ok(());
  }
  let affects_output = root.is_none_or(|root| {
    let index = defs
      .iter()
      .enumerate()
      .map(|(index, def)| (def_name(def), index))
      .collect();
    reachable_definitions(root, defs, &index)
      .into_iter()
      .any(|i| unsupported.contains(def_name(&defs[i])))
  });
  if affects_output {
    return Err(CodegenError::ConfigurationError(
      "non-literal tag constraints in choices are not supported".into(),
    ));
  }
  Ok(())
}

fn rule_is_substituted(rule: &Rule<'_>, substitutions: &BTreeMap<String, String>) -> bool {
  let name = match rule {
    Rule::Type { rule, .. } => rule.name.ident,
    Rule::Group { rule, .. } => rule.name.ident,
  };
  substitutions.contains_key(&to_pascal_case(name))
}

/// Merge the type choices of several socket/plug type rule alternates into a
/// single enum definition.
fn merge_type_rules_to_enum<'b>(
  name: &str,
  rules: &[&Rule<'b>],
  comments: &CommentMap,
  doc: Vec<String>,
  groups: &mut GroupLowerer<'_, 'b>,
) -> Result<RustTypeDef, CodegenError> {
  let mut variants = Vec::new();
  for rule in rules {
    if let Rule::Type {
      rule: alternate, ..
    } = rule
    {
      for (index, tc) in alternate.value.type_choices.iter().enumerate() {
        let mut variant = groups.type_variant(tc, name, alternate.name.ident)?;
        if index == 0 {
          let mut alternate_doc = ast_or_map_rule_doc(rule, alternate.name.span.2, comments);
          append_choice_docs(&mut alternate_doc, variant.doc);
          variant.doc = alternate_doc;
        }
        variants.push(variant);
      }
    }
  }
  Ok(RustTypeDef::Enum {
    name: name.to_string(),
    variants,
    doc,
    group_choice: false,
    preserve_wire: false,
  })
}

fn definition_references(def: &RustTypeDef) -> Vec<&str> {
  match def {
    RustTypeDef::Struct { fields, .. } => fields.iter().map(|f| f.rust_type.as_str()).collect(),
    RustTypeDef::TypeAlias { target, .. } => vec![target],
    RustTypeDef::Enum { variants, .. } => variants
      .iter()
      .filter_map(|v| v.inner_type.as_deref())
      .collect(),
  }
}

fn transparent_type_inner<'a>(ty: &'a str, base: &str) -> Option<&'a str> {
  ty.strip_prefix(base)?.strip_prefix('<')?.strip_suffix('>')
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum RecursionEdge {
  InlineSize,
  SameInput,
}

fn recursive_targets(
  ty: &str,
  index_by_name: &BTreeMap<&str, usize>,
  defs: &[RustTypeDef],
  kind: RecursionEdge,
) -> Vec<usize> {
  let mut pending = vec![ty.to_string()];
  let mut visited = BTreeSet::new();
  let mut targets = Vec::new();
  while let Some(ty) = pending.pop() {
    let ty = ty.trim();
    if !visited.insert(ty.to_string()) {
      continue;
    }
    if let Some(&index) = index_by_name.get(ty) {
      match &defs[index] {
        RustTypeDef::TypeAlias { target, .. } => pending.push(target.clone()),
        _ => targets.push(index),
      }
    } else if let Some(inner) = transparent_type_inner(ty, "Option").or_else(|| {
      (kind == RecursionEdge::SameInput)
        .then(|| transparent_type_inner(ty, "Box"))
        .flatten()
    }) {
      pending.push(inner.into());
    } else if ty.starts_with("__CddlExplicitTag") {
      pending.extend(generic_args(ty));
    } else if kind == RecursionEdge::InlineSize && ty.starts_with('(') && ty.ends_with(')') {
      pending.extend(split_generic_args(&ty[1..ty.len() - 1]));
    }
  }
  targets
}

fn reachable_definitions(
  root: &str,
  defs: &[RustTypeDef],
  index_by_name: &BTreeMap<&str, usize>,
) -> BTreeSet<usize> {
  let mut pending = index_by_name
    .get(root)
    .copied()
    .into_iter()
    .collect::<Vec<_>>();
  let mut reached = BTreeSet::new();
  while let Some(index) = pending.pop() {
    if reached.insert(index) {
      pending.extend(
        definition_references(&defs[index])
          .into_iter()
          .flat_map(type_tokens)
          .filter_map(|name| index_by_name.get(name).copied()),
      );
    }
  }
  reached
}

fn reject_nonprogressing_choices(
  defs: &[RustTypeDef],
  root: Option<&str>,
) -> Result<(), CodegenError> {
  let index_by_name: BTreeMap<_, _> = defs
    .iter()
    .enumerate()
    .map(|(index, def)| (def_name(def), index))
    .collect();
  let reached = root.map(|root| reachable_definitions(root, defs, &index_by_name));
  let edges: Vec<Vec<usize>> = defs
    .iter()
    .map(|def| match def {
      RustTypeDef::Enum {
        group_choice: false,
        ..
      } => definition_references(def)
        .into_iter()
        .flat_map(|ty| recursive_targets(ty, &index_by_name, defs, RecursionEdge::SameInput))
        .collect(),
      _ => Vec::new(),
    })
    .collect();
  let scc_ids = compute_scc_ids(&edges);
  for (index, targets) in edges.iter().enumerate() {
    if reached
      .as_ref()
      .is_none_or(|reached| reached.contains(&index))
      && targets.iter().any(|&dst| scc_ids[index] == scc_ids[dst])
    {
      return Err(CodegenError::NonProgressingChoice(
        def_name(&defs[index]).into(),
      ));
    }
  }
  Ok(())
}

fn apply_recursive_boxing(defs: &mut [RustTypeDef]) {
  let names: Vec<_> = defs.iter().map(|def| def_name(def).to_string()).collect();
  let index_by_name: BTreeMap<_, _> = names
    .iter()
    .enumerate()
    .map(|(idx, name)| (name.as_str(), idx))
    .collect();
  let targets: BTreeMap<_, _> = defs
    .iter()
    .flat_map(definition_references)
    .map(|ty| {
      (
        ty.to_string(),
        recursive_targets(ty, &index_by_name, defs, RecursionEdge::InlineSize),
      )
    })
    .collect();

  let edges: Vec<Vec<usize>> = defs
    .iter()
    .map(|def| {
      definition_references(def)
        .into_iter()
        .flat_map(|target| targets[target].iter().copied())
        .collect()
    })
    .collect();

  let scc_ids = compute_scc_ids(&edges);
  for (src, def) in defs.iter_mut().enumerate() {
    let needs_box = |target: &str| {
      targets[target]
        .iter()
        .any(|&dst| scc_ids[src] == scc_ids[dst] && names[src] >= names[dst])
    };
    match def {
      RustTypeDef::Struct { fields, .. } => {
        for field in fields {
          field.is_boxed = needs_box(&field.rust_type);
        }
      }
      RustTypeDef::Enum { variants, .. } => {
        for variant in variants {
          variant.is_boxed = variant.inner_type.as_deref().is_some_and(needs_box);
        }
      }
      RustTypeDef::TypeAlias { .. } => {}
    }
  }
}

fn compute_scc_ids(edges: &[Vec<usize>]) -> Vec<usize> {
  const UNVISITED: usize = usize::MAX;

  fn dfs(node: usize, edges: &[Vec<usize>], visited: &mut [bool], order: &mut Vec<usize>) {
    if visited[node] {
      return;
    }
    visited[node] = true;
    for &next in &edges[node] {
      dfs(next, edges, visited, order);
    }
    order.push(node);
  }

  fn reverse_dfs(node: usize, rev_edges: &[Vec<usize>], scc_id: usize, scc_ids: &mut [usize]) {
    if scc_ids[node] != UNVISITED {
      return;
    }
    scc_ids[node] = scc_id;
    for &next in &rev_edges[node] {
      reverse_dfs(next, rev_edges, scc_id, scc_ids);
    }
  }

  let mut order = Vec::with_capacity(edges.len());
  let mut visited = vec![false; edges.len()];
  for node in 0..edges.len() {
    dfs(node, edges, &mut visited, &mut order);
  }

  let mut rev_edges = vec![Vec::new(); edges.len()];
  for (src, targets) in edges.iter().enumerate() {
    for &dst in targets {
      rev_edges[dst].push(src);
    }
  }

  let mut scc_ids = vec![UNVISITED; edges.len()];
  let mut next_scc = 0;
  while let Some(node) = order.pop() {
    if scc_ids[node] == UNVISITED {
      reverse_dfs(node, &rev_edges, next_scc, &mut scc_ids);
      next_scc += 1;
    }
  }

  scc_ids
}

fn type_rule_to_rust_def<'b>(
  rule: &TypeRule<'b>,
  comments: &CommentMap,
  doc: Vec<String>,
  opts: &CodegenOptions,
  groups: &mut GroupLowerer<'_, 'b>,
) -> Result<Option<RustTypeDef>, CodegenError> {
  let name = to_pascal_case(rule.name.ident);
  let ty = &rule.value;

  if ty.type_choices.len() > 1 {
    return Ok(Some(type_choices_to_enum(
      &name,
      ty,
      doc,
      groups,
      rule.name.ident,
    )?));
  }

  if let Some(tc) = ty.type_choices.first() {
    let type1 = &tc.type1;
    match &type1.type2 {
      Type2::Map { group, .. } => {
        let fields = groups.fields(group, &name, rule.name.ident)?;
        Ok(Some(RustTypeDef::Struct {
          name,
          fields,
          doc,
          deny_unknown_fields: false,
        }))
      }
      Type2::Array { group, .. } => {
        let rust_type = array_group_to_type(group, opts)?;
        Ok(Some(RustTypeDef::TypeAlias {
          name,
          target: rust_type,
          doc,
        }))
      }
      Type2::Typename { ident, .. } => {
        let target = cddl_ident_to_rust_type(ident.ident, opts);
        Ok(Some(RustTypeDef::TypeAlias { name, target, doc }))
      }
      Type2::ParenthesizedType { pt, .. } => {
        if pt.type_choices.len() > 1 {
          return Ok(Some(type_choices_to_enum(
            &name,
            pt,
            doc,
            groups,
            rule.name.ident,
          )?));
        }
        let target = type_to_rust_string(pt, opts)?;
        Ok(Some(RustTypeDef::TypeAlias { name, target, doc }))
      }
      Type2::Unwrap { ident, .. } | Type2::ChoiceFromGroup { ident, .. } => {
        let target = to_pascal_case(ident.ident);
        Ok(Some(RustTypeDef::TypeAlias { name, target, doc }))
      }
      Type2::IntValue { .. }
      | Type2::UintValue { .. }
      | Type2::FloatValue { .. }
      | Type2::TextValue { .. }
      | Type2::TaggedData { .. } => {
        // Literal value rules (e.g. `color = "red"`) and numeric range rules
        // (e.g. `scale = 1..10`, whose lower bound is parsed as a value) are
        // emitted as type aliases to the underlying Rust type so that other
        // rules referencing them resolve to a defined type.
        let target = type1_to_rust_string(type1, opts)?;
        Ok(Some(RustTypeDef::TypeAlias { name, target, doc }))
      }
      Type2::ChoiceFromInlineGroup { group, .. } => {
        let variants = group_to_enum_variants(group, comments, opts)?;
        Ok(Some(RustTypeDef::Enum {
          name,
          variants,
          doc,
          group_choice: false,
          preserve_wire: false,
        }))
      }
      _ => Ok(None),
    }
  } else {
    Ok(None)
  }
}

fn type_choices_to_enum<'b>(
  name: &str,
  ty: &Type<'b>,
  doc: Vec<String>,
  groups: &mut GroupLowerer<'_, 'b>,
  source_rule: &str,
) -> Result<RustTypeDef, CodegenError> {
  let mut variants = Vec::new();
  for tc in &ty.type_choices {
    let variant = groups.type_variant(tc, name, source_rule)?;
    variants.push(variant);
  }
  Ok(RustTypeDef::Enum {
    name: name.to_string(),
    variants,
    doc,
    group_choice: false,
    preserve_wire: false,
  })
}

fn type_choice_to_variant(
  tc: &TypeChoice<'_>,
  comments: &CommentMap,
  opts: &CodegenOptions,
) -> Result<RustEnumVariant, CodegenError> {
  let type1 = &tc.type1;
  let mut doc = Vec::new();
  for attached in [&tc.comments_before_type, &tc.comments_after_type]
    .into_iter()
    .flatten()
  {
    doc.extend(clean_comment_lines(&attached.0));
  }
  append_choice_docs(&mut doc, comments.docs_for(type1.span.2));
  let ty = match unparenthesized_type2(&type1.type2) {
    unwrapped @ (Type2::Map { .. } | Type2::TaggedData { .. }) => unwrapped,
    _ => &type1.type2,
  };
  match ty {
    Type2::Typename { ident, .. } => {
      let ident_str = ident.ident;
      let variant_name = to_pascal_case(ident_str);
      let inner = if is_prelude_type(ident_str) {
        Some(cddl_ident_to_rust_type(ident_str, opts))
      } else {
        Some(variant_name.clone())
      };
      Ok(RustEnumVariant {
        name: variant_name,
        inner_type: inner,
        doc,
        ..Default::default()
      })
    }
    Type2::TextValue { value, .. } => Ok(RustEnumVariant {
      name: to_pascal_case(value),
      inner_type: None,
      doc,
      rename: Some(value.to_string()),
      ..Default::default()
    }),
    Type2::IntValue { value, .. } => {
      let variant_name = if *value < 0 {
        format!("Neg{}", value.unsigned_abs())
      } else {
        format!("N{}", value)
      };
      Ok(RustEnumVariant {
        name: variant_name,
        inner_type: None,
        doc,
        ..Default::default()
      })
    }
    Type2::UintValue { value, .. } => Ok(RustEnumVariant {
      name: format!("N{}", value),
      inner_type: None,
      doc,
      ..Default::default()
    }),
    Type2::FloatValue { value, .. } => Ok(RustEnumVariant {
      name: format!("F{}", value.to_string().replace(['.', '-'], "_")),
      inner_type: None,
      doc,
      ..Default::default()
    }),
    Type2::Map { group, .. } => {
      let fields = group_to_fields(group, comments, opts)?;
      let variant_name = if fields.is_empty() {
        "Empty".to_string()
      } else {
        fields
          .iter()
          .map(|f| {
            to_pascal_case(if f.integer_key.is_some() {
              &f.name
            } else {
              &f.original_name
            })
          })
          .collect::<Vec<_>>()
          .join("")
      };
      Ok(RustEnumVariant {
        name: variant_name,
        inner_type: None,
        doc,
        ..Default::default()
      })
    }
    Type2::Array { .. } => Ok(RustEnumVariant {
      name: "Array".to_string(),
      inner_type: Some("Vec<()>".to_string()),
      doc,
      ..Default::default()
    }),
    Type2::ParenthesizedType { pt, .. } => {
      let rust_type = type_to_rust_string(pt, opts)?;
      let variant_name = to_pascal_case(&rust_type);
      Ok(RustEnumVariant {
        name: variant_name,
        inner_type: Some(rust_type),
        doc,
        ..Default::default()
      })
    }
    Type2::TaggedData { tag: Some(tag), .. } => {
      let name = tag
        .as_literal()
        .map_or_else(|| "Tagged".into(), |tag| format!("Tag{tag}"));
      Ok(RustEnumVariant {
        name,
        inner_type: Some(type2_to_rust_string(ty, opts)?),
        doc,
        ..Default::default()
      })
    }
    _ => Ok(RustEnumVariant {
      name: "Unknown".to_string(),
      inner_type: None,
      doc,
      ..Default::default()
    }),
  }
}

fn unparenthesized_type2<'s, 'a>(mut ty: &'s Type2<'a>) -> &'s Type2<'a> {
  while let Type2::ParenthesizedType { pt, .. } = ty {
    let [choice] = pt.type_choices.as_slice() else {
      break;
    };
    if choice.type1.operator.is_some() {
      break;
    }
    ty = &choice.type1.type2;
  }
  ty
}

/// Resolve group inclusions in map position, without changing ordinary typed
/// fields or array/tuple lowering.
struct GroupLowerer<'a, 'b> {
  cddl: &'a CDDL<'b>,
  comments: &'a CommentMap,
  opts: &'a CodegenOptions,
  substitutions: &'a BTreeMap<String, String>,
  helpers: Vec<RustTypeDef>,
  names: std::collections::HashSet<String>,
  visiting: Vec<String>,
  unsupported_tag_choices: BTreeSet<String>,
}

fn included_group_helpers(defs: &[RustTypeDef], root: &str) -> Vec<RustTypeDef> {
  let mut names = std::collections::BTreeSet::new();
  names.insert(root.to_string());
  loop {
    let before = names.len();
    for def in defs {
      match def {
        RustTypeDef::Struct { name, fields, .. } if names.contains(name) => {
          names.extend(
            fields
              .iter()
              .filter(|f| f.flatten_group)
              .map(|f| f.rust_type.clone()),
          );
        }
        RustTypeDef::Enum {
          name,
          variants,
          group_choice,
          ..
        } if names.contains(name) => {
          names.extend(
            variants
              .iter()
              .filter(|v| *group_choice || v.inline_payload)
              .filter_map(|v| v.inner_type.clone()),
          );
        }
        _ => {}
      }
    }
    if names.len() == before {
      break;
    }
  }
  names.remove(root);
  defs
    .iter()
    .filter(|def| match def {
      RustTypeDef::Struct { name, .. } | RustTypeDef::Enum { name, .. } => names.contains(name),
      _ => false,
    })
    .cloned()
    .collect()
}

impl<'a, 'b> GroupLowerer<'a, 'b> {
  fn type_variant(
    &mut self,
    choice: &TypeChoice<'b>,
    parent: &str,
    source_rule: &str,
  ) -> Result<RustEnumVariant, CodegenError> {
    let mut variant = type_choice_to_variant(choice, self.comments, self.opts)?;
    let ty = unparenthesized_type2(&choice.type1.type2);
    if matches!(ty, Type2::TaggedData { tag: Some(tag), .. } if tag.as_literal().is_none()) {
      self.unsupported_tag_choices.insert(parent.into());
    }
    if let Some((group, tag)) = Self::inline_choice_map(ty) {
      let payload = self.helper_name(parent);
      let fields = self.fields(group, &payload, source_rule)?;
      self.helpers.push(RustTypeDef::Struct {
        name: payload.clone(),
        fields,
        doc: Vec::new(),
        deny_unknown_fields: true,
      });
      variant.inner_type = Some(match tag.filter(|_| self.opts.preserve_tag_names) {
        Some(tag) => format!("__CddlExplicitTag{tag}<{payload}>"),
        None => payload,
      });
      variant.inline_payload = true;
    }
    Ok(variant)
  }

  fn inline_choice_map<'c>(ty: &'c Type2<'b>) -> Option<(&'c Group<'b>, Option<u64>)> {
    match ty {
      Type2::Map { group, .. } => Some((group, None)),
      Type2::TaggedData {
        tag: Some(tag), t, ..
      } => {
        let tag = tag.as_literal()?;
        let [inner] = t.type_choices.as_slice() else {
          return None;
        };
        match (
          unparenthesized_type2(&inner.type1.type2),
          &inner.type1.operator,
        ) {
          (Type2::Map { group, .. }, None) => Some((group, Some(tag))),
          _ => None,
        }
      }
      _ => None,
    }
  }

  fn new(
    cddl: &'a CDDL<'b>,
    comments: &'a CommentMap,
    opts: &'a CodegenOptions,
    substitutions: &'a BTreeMap<String, String>,
  ) -> Self {
    let names = cddl
      .rules
      .iter()
      .map(|rule| match rule {
        Rule::Type { rule, .. } => to_pascal_case(rule.name.ident),
        Rule::Group { rule, .. } => to_pascal_case(rule.name.ident),
      })
      .collect();
    Self {
      cddl,
      comments,
      opts,
      substitutions,
      helpers: Vec::new(),
      names,
      visiting: Vec::new(),
      unsupported_tag_choices: BTreeSet::new(),
    }
  }

  fn helper_name(&mut self, parent: &str) -> String {
    for index in 1.. {
      let name = format!("{}Group{}", parent, index);
      if self.names.insert(name.clone()) {
        return name;
      }
    }
    unreachable!()
  }

  fn fields(
    &mut self,
    group: &Group<'b>,
    parent: &str,
    source_rule: &str,
  ) -> Result<Vec<RustField>, CodegenError> {
    if group.group_choices.len() > 1 {
      return self.choice_field(group, parent, source_rule);
    }
    let mut fields = Vec::new();
    for choice in &group.group_choices {
      for (entry, _) in &choice.group_entries {
        fields.extend(self.entry_fields(entry, parent, source_rule)?);
      }
    }
    deduplicate_field_names(&mut fields);
    Ok(fields)
  }

  fn entry_fields(
    &mut self,
    entry: &GroupEntry<'b>,
    parent: &str,
    source_rule: &str,
  ) -> Result<Vec<RustField>, CodegenError> {
    let (mut fields, optional) = match entry {
      GroupEntry::TypeGroupname { ge, .. } => {
        let included = self.cddl.rules.iter().find_map(|rule| match rule {
          Rule::Group { rule, .. } if rule.name.ident == ge.name.ident => Some(&rule.entry),
          _ => None,
        });
        if let Some(included) = included {
          if self
            .substitutions
            .contains_key(&to_pascal_case(ge.name.ident))
          {
            let mut fields =
              group_entry_to_fields(entry, self.comments, self.opts)?.unwrap_or_default();
            for field in &mut fields {
              field.flatten_object = true;
              field.source_rule = Some(source_rule.into());
            }
            return Ok(fields);
          }
          if self.visiting.iter().any(|name| name == ge.name.ident) {
            return Err(CodegenError::ConfigurationError(format!(
              "recursive group inclusion involving '{}'",
              ge.name.ident
            )));
          }
          self.visiting.push(ge.name.ident.into());
          let fields = self.entry_fields(included, parent, source_rule)?;
          self.visiting.pop();
          (
            fields,
            ge.occur
              .as_ref()
              .is_some_and(|o| matches!(o.occur, Occur::Optional { .. })),
          )
        } else {
          (
            group_entry_to_fields(entry, self.comments, self.opts)?.unwrap_or_default(),
            false,
          )
        }
      }
      GroupEntry::InlineGroup { group, occur, .. } => (
        self.fields(group, parent, source_rule)?,
        occur
          .as_ref()
          .is_some_and(|o| matches!(o.occur, Occur::Optional { .. })),
      ),
      _ => (
        group_entry_to_fields(entry, self.comments, self.opts)?.unwrap_or_default(),
        false,
      ),
    };
    for field in &mut fields {
      field.source_rule = Some(source_rule.into());
    }
    if optional {
      return self.optional_fields(fields, parent);
    }
    Ok(fields)
  }

  fn optional_fields(
    &mut self,
    mut fields: Vec<RustField>,
    parent: &str,
  ) -> Result<Vec<RustField>, CodegenError> {
    if fields.len() > 1 && fields.iter().any(|field| !field.is_optional) {
      if fields
        .iter()
        .any(|field| field.flatten || field.flatten_object)
      {
        return Err(CodegenError::ConfigurationError(
          "optional multi-field groups combined with typed map entries or substituted groups are not supported"
            .into(),
        ));
      }
      let name = self.helper_name(parent);
      let group_keys = group_field_keys(&fields);
      self.helpers.push(RustTypeDef::Struct {
        name: name.clone(),
        fields,
        doc: Vec::new(),
        deny_unknown_fields: true,
      });
      return Ok(vec![routed_group_field(name, group_keys, true)]);
    }
    for field in &mut fields {
      field.is_optional = true;
    }
    Ok(fields)
  }

  fn choice_field(
    &mut self,
    group: &Group<'b>,
    parent: &str,
    source_rule: &str,
  ) -> Result<Vec<RustField>, CodegenError> {
    let name = self.helper_name(parent);
    let mut variants = Vec::new();
    let mut group_keys = BTreeSet::new();
    for (index, choice) in group.group_choices.iter().enumerate() {
      let mut variant_name = match choice.group_entries.as_slice() {
        [(GroupEntry::TypeGroupname { ge, .. }, _)] => to_pascal_case(ge.name.ident),
        _ => format!("Choice{}", index + 1),
      };
      if variants
        .iter()
        .any(|variant: &RustEnumVariant| variant.name == variant_name)
      {
        variant_name = format!("{}Choice{}", variant_name, index + 1);
      }
      let payload = self.helper_name(&name);
      let mut fields = Vec::new();
      for (entry, _) in &choice.group_entries {
        fields.extend(self.entry_fields(entry, &payload, source_rule)?);
      }
      deduplicate_field_names(&mut fields);
      if fields
        .iter()
        .any(|field| field.flatten || field.flatten_object)
      {
        return Err(CodegenError::ConfigurationError(
          "group choices combined with typed map entries or substituted groups are not supported"
            .into(),
        ));
      }
      group_keys.extend(group_field_keys(&fields));
      // Optional fields must not let the first untagged branch swallow keys
      // belonging to another branch.
      self.helpers.push(RustTypeDef::Struct {
        name: payload.clone(),
        fields,
        doc: Vec::new(),
        deny_unknown_fields: true,
      });
      variants.push(RustEnumVariant {
        name: variant_name,
        inner_type: Some(payload),
        doc: Vec::new(),
        ..Default::default()
      });
    }
    self.helpers.push(RustTypeDef::Enum {
      name: name.clone(),
      variants,
      doc: Vec::new(),
      group_choice: true,
      preserve_wire: group_keys
        .iter()
        .any(|key| matches!(key, GroupKey::Integer(_))),
    });
    Ok(vec![routed_group_field(name, group_keys, false)])
  }
}

fn field_wire_key(field: &RustField) -> GroupKey {
  match field.integer_key {
    Some(key) => GroupKey::Integer(key),
    None => GroupKey::Text(field.original_name.clone()),
  }
}

fn group_field_keys(fields: &[RustField]) -> BTreeSet<GroupKey> {
  fields
    .iter()
    .flat_map(|field| {
      if field.flatten_group {
        field.group_keys.clone()
      } else {
        vec![field_wire_key(field)]
      }
    })
    .collect()
}

fn routed_group_field(
  name: String,
  group_keys: BTreeSet<GroupKey>,
  is_optional: bool,
) -> RustField {
  let field_name = to_snake_case(&name);
  RustField {
    name: field_name.clone(),
    original_name: field_name,
    source_rule: None,
    integer_key: None,
    rust_type: name,
    is_optional,
    doc: Vec::new(),
    is_boxed: false,
    tag: None,
    encoding: None,
    flatten: false,
    flatten_group: true,
    flatten_object: false,
    group_keys: group_keys.into_iter().collect(),
    preserve_wire: false,
    key_wire_tags: WireTags::default(),
  }
}

fn group_to_fields(
  group: &Group<'_>,
  comments: &CommentMap,
  opts: &CodegenOptions,
) -> Result<Vec<RustField>, CodegenError> {
  let mut fields = Vec::new();
  for gc in &group.group_choices {
    let gc_fields = group_choice_to_fields(gc, comments, opts)?;
    fields.extend(gc_fields);
  }
  deduplicate_field_names(&mut fields);
  Ok(fields)
}

/// Give every field in a struct a unique name.
///
/// Wildcard entries (`* tstr => int`) have no key to name themselves after, so
/// they are all emitted as `entries`. A map may legitimately contain more than
/// one of them (`{ * tstr => int, * int => tstr }`), which would otherwise emit
/// the same field twice and fail to compile with "field `entries` specified
/// more than once". Repeats get a `_1`, `_2`, ... suffix.
///
/// Reserve initial Rust names before choosing suffixes. Only rename synthetic
/// wire names on flattened typed entries; named CDDL keys stay unchanged.
///
/// See https://github.com/anweiss/cddl/issues/640
fn deduplicate_field_names(fields: &mut [RustField]) {
  let reserved: BTreeSet<String> = fields.iter().map(|field| field.name.clone()).collect();
  let mut used = BTreeSet::new();
  let mut suffixes = BTreeMap::new();
  for field in fields.iter_mut() {
    let base = field.name.clone();
    if used.insert(base.clone()) {
      continue;
    }
    let suffix = suffixes.entry(base.clone()).or_insert(0);
    let unique = loop {
      *suffix += 1;
      let candidate = format!("{base}_{suffix}");
      if !reserved.contains(&candidate) && !used.contains(&candidate) {
        break candidate;
      }
    };
    used.insert(unique.clone());
    if field.flatten && field.original_name == base {
      field.original_name = unique.clone();
    }
    field.name = unique;
  }
}

fn group_choice_to_fields(
  gc: &GroupChoice<'_>,
  comments: &CommentMap,
  opts: &CodegenOptions,
) -> Result<Vec<RustField>, CodegenError> {
  let mut fields = Vec::new();
  for (entry, _optional_comma) in &gc.group_entries {
    if let Some(mut entry_fields) = group_entry_to_fields(entry, comments, opts)? {
      fields.append(&mut entry_fields);
    }
  }
  Ok(fields)
}

fn group_entry_to_fields(
  entry: &GroupEntry<'_>,
  comments: &CommentMap,
  opts: &CodegenOptions,
) -> Result<Option<Vec<RustField>>, CodegenError> {
  match entry {
    GroupEntry::ValueMemberKey { ge, .. } => {
      if let Some(mut field) = value_member_key_to_field(ge, comments, opts)? {
        let ast_doc = ast_entry_doc(entry);
        if !ast_doc.is_empty() {
          field.doc = ast_doc;
        }
        Ok(Some(vec![field]))
      } else {
        Ok(None)
      }
    }
    GroupEntry::TypeGroupname { ge, .. } => {
      let ident = ge.name.ident;
      let rust_type = cddl_ident_to_rust_type(ident, opts);
      let field_name = to_snake_case(ident);
      let is_optional = ge
        .occur
        .as_ref()
        .map(|o| matches!(o.occur, Occur::Optional { .. }))
        .unwrap_or(false);
      let ast_doc = ast_entry_doc(entry);
      let doc = if ast_doc.is_empty() {
        comments.docs_for(ge.name.span.2)
      } else {
        ast_doc
      };
      Ok(Some(vec![RustField {
        name: field_name,
        original_name: ident.to_string(),
        source_rule: None,
        integer_key: None,
        rust_type,
        is_optional,
        doc,
        is_boxed: false,
        tag: tagged_prelude(ident),
        encoding: None,
        flatten: false,
        flatten_group: false,
        flatten_object: false,
        group_keys: Vec::new(),
        preserve_wire: false,
        key_wire_tags: WireTags::default(),
      }]))
    }
    GroupEntry::InlineGroup { group, occur, .. } => {
      let is_optional = occur
        .as_ref()
        .map(|o| matches!(o.occur, Occur::Optional { .. }))
        .unwrap_or(false);
      let mut fields = group_to_fields(group, comments, opts)?;
      if is_optional {
        for f in &mut fields {
          f.is_optional = true;
        }
      }
      Ok(Some(fields))
    }
  }
}

fn value_member_key_to_field(
  vmke: &ValueMemberKeyEntry<'_>,
  comments: &CommentMap,
  opts: &CodegenOptions,
) -> Result<Option<RustField>, CodegenError> {
  let doc = comments.docs_for(vmke_line(vmke));
  let (field_name, original_name) = match &vmke.member_key {
    Some(MemberKey::Bareword { ident, .. }) => {
      (to_snake_case(ident.ident), ident.ident.to_string())
    }
    Some(MemberKey::Value { value, .. }) => {
      let s = value.to_string();
      let s = s.trim_matches('"');
      (to_snake_case(s), s.to_string())
    }
    Some(MemberKey::Type1 { t1, .. }) if literal_text_key(t1).is_some() => {
      let s = literal_text_key(t1).unwrap();
      (to_snake_case(s), s.to_string())
    }
    Some(MemberKey::Type1 { t1, .. }) if literal_integer_key(t1).is_some() => {
      let key = literal_integer_key(t1).unwrap();
      let field_name = if key < 0 {
        format!("n_neg{}", key.unsigned_abs())
      } else {
        format!("n{}", key)
      };
      (field_name, key.to_string())
    }
    Some(MemberKey::Type1 { t1, .. }) => {
      let key_type = type1_to_rust_string(t1, opts)?;
      let value_type = type_to_rust_string(&vmke.entry_type, opts)?;
      let rust_type = format!("std::collections::HashMap<{}, {}>", key_type, value_type);
      return Ok(Some(RustField {
        name: "entries".to_string(),
        original_name: "entries".to_string(),
        source_rule: None,
        integer_key: None,
        rust_type,
        is_optional: false,
        doc,
        is_boxed: false,
        tag: None,
        encoding: None,
        flatten: true,
        flatten_group: false,
        flatten_object: false,
        group_keys: Vec::new(),
        preserve_wire: false,
        key_wire_tags: WireTags::default(),
      }));
    }
    None => {
      let rust_type = type_to_rust_string(&vmke.entry_type, opts)?;
      return Ok(Some(RustField {
        name: "value".to_string(),
        original_name: "value".to_string(),
        source_rule: None,
        integer_key: None,
        rust_type,
        is_optional: false,
        doc,
        is_boxed: false,
        tag: type_tagged_prelude(&vmke.entry_type),
        encoding: None,
        flatten: false,
        flatten_group: false,
        flatten_object: false,
        group_keys: Vec::new(),
        preserve_wire: false,
        key_wire_tags: WireTags::default(),
      }));
    }
    _ => return Ok(None),
  };

  let is_optional = vmke
    .occur
    .as_ref()
    .map(|o| matches!(o.occur, Occur::Optional { .. }))
    .unwrap_or(false);

  let is_vec = vmke
    .occur
    .as_ref()
    .map(|o| is_vec_occurrence(&o.occur))
    .unwrap_or(false);

  let rust_type = type_to_rust_string(&vmke.entry_type, opts)?;

  let final_type = if is_vec {
    format!("Vec<{}>", rust_type)
  } else {
    rust_type
  };

  Ok(Some(RustField {
    name: field_name,
    original_name,
    source_rule: None,
    integer_key: match &vmke.member_key {
      Some(MemberKey::Type1 { t1, .. }) => literal_integer_key(t1),
      _ => None,
    },
    rust_type: final_type,
    is_optional,
    doc,
    is_boxed: false,
    // Only an unwrapped occurrence carries the tag directly; `* tdate` becomes
    // Vec<String> and is handled as a follow-up.
    tag: if is_vec {
      None
    } else {
      type_tagged_prelude(&vmke.entry_type)
    },
    encoding: None,
    flatten: false,
    flatten_group: false,
    flatten_object: false,
    group_keys: Vec::new(),
    preserve_wire: false,
    key_wire_tags: WireTags::default(),
  }))
}

fn literal_text_key<'a>(t1: &'a Type1<'_>) -> Option<&'a str> {
  if t1.operator.is_some() {
    return None;
  }
  match &t1.type2 {
    Type2::TextValue { value, .. } => Some(value),
    Type2::ParenthesizedType { pt, .. } if pt.type_choices.len() == 1 => {
      literal_text_key(&pt.type_choices[0].type1)
    }
    _ => None,
  }
}

fn literal_integer_key(t1: &Type1<'_>) -> Option<i128> {
  if t1.operator.is_some() {
    return None;
  }
  match &t1.type2 {
    Type2::IntValue { value, .. } => Some(*value as i128),
    Type2::UintValue { value, .. } => Some(*value as i128),
    Type2::ParenthesizedType { pt, .. } if pt.type_choices.len() == 1 => {
      literal_integer_key(&pt.type_choices[0].type1)
    }
    _ => None,
  }
}

/// If a CDDL type is exactly one of the tagged prelude identifiers, return it.
///
/// Only a bare, single-choice reference is matched. Type choices and types
/// nested inside containers keep their untagged representation.
fn type_tagged_prelude(t: &Type<'_>) -> Option<TaggedPrelude> {
  if t.type_choices.len() != 1 {
    return None;
  }

  match &t.type_choices[0].type1.type2 {
    Type2::Typename { ident, .. } => tagged_prelude(ident.ident),
    Type2::ParenthesizedType { pt, .. } => type_tagged_prelude(pt),
    _ => None,
  }
}

/// Determine the 1-based source line for a value member key entry, preferring
/// the member key identifier/value and falling back to the entry type.
fn vmke_line(vmke: &ValueMemberKeyEntry<'_>) -> usize {
  match &vmke.member_key {
    Some(MemberKey::Bareword { ident, .. }) => ident.span.2,
    Some(MemberKey::Value { span, .. }) => span.2,
    Some(MemberKey::Type1 { span, .. }) => span.2,
    _ => vmke.entry_type.span.2,
  }
}

fn is_vec_occurrence(occur: &Occur) -> bool {
  match occur {
    Occur::ZeroOrMore { .. } | Occur::OneOrMore { .. } => true,
    Occur::Exact { upper: Some(u), .. } => *u > 1,
    _ => false,
  }
}

fn array_group_to_type(group: &Group<'_>, opts: &CodegenOptions) -> Result<String, CodegenError> {
  if group.group_choices.len() == 1 {
    let gc = &group.group_choices[0];
    if gc.group_entries.len() == 1 {
      let (entry, _) = &gc.group_entries[0];
      match entry {
        GroupEntry::ValueMemberKey { ge, .. } => {
          let element_type = type_to_rust_string(&ge.entry_type, opts)?;
          return Ok(format!("Vec<{}>", element_type));
        }
        GroupEntry::TypeGroupname { ge, .. } => {
          let element_type = cddl_ident_to_rust_type(ge.name.ident, opts);
          return Ok(format!("Vec<{}>", element_type));
        }
        _ => {}
      }
    }
    if !gc.group_entries.is_empty() {
      let mut types = Vec::new();
      for (entry, _) in &gc.group_entries {
        match entry {
          GroupEntry::ValueMemberKey { ge, .. } => {
            types.push(type_to_rust_string(&ge.entry_type, opts)?);
          }
          GroupEntry::TypeGroupname { ge, .. } => {
            types.push(cddl_ident_to_rust_type(ge.name.ident, opts));
          }
          _ => types.push("()".to_string()),
        }
      }
      if types.len() == 1 {
        return Ok(format!("Vec<{}>", types[0]));
      }
      return Ok(format!("({})", types.join(", ")));
    }
  }
  Ok("Vec<()>".to_string())
}

fn type_to_rust_string(ty: &Type<'_>, opts: &CodegenOptions) -> Result<String, CodegenError> {
  if ty.type_choices.len() == 1 {
    return type1_to_rust_string(&ty.type_choices[0].type1, opts);
  }
  if ty.type_choices.len() == 2 {
    let (a, b) = (&ty.type_choices[0].type1, &ty.type_choices[1].type1);
    if is_null_type(&b.type2) {
      let inner = type1_to_rust_string(a, opts)?;
      return Ok(format!("Option<{}>", inner));
    }
    if is_null_type(&a.type2) {
      let inner = type1_to_rust_string(b, opts)?;
      return Ok(format!("Option<{}>", inner));
    }
  }
  Ok("serde_json::Value".to_string())
}

fn type1_to_rust_string(type1: &Type1<'_>, opts: &CodegenOptions) -> Result<String, CodegenError> {
  type2_to_rust_string(&type1.type2, opts)
}

fn type2_to_rust_string(type2: &Type2<'_>, opts: &CodegenOptions) -> Result<String, CodegenError> {
  match type2 {
    Type2::Typename { ident, .. } => Ok(cddl_ident_to_rust_type(ident.ident, opts)),
    Type2::Map { group, .. } => {
      if let Some(field) = detect_table_type(group, opts)? {
        Ok(field)
      } else {
        Ok("serde_json::Value".to_string())
      }
    }
    Type2::Array { group, .. } => array_group_to_type(group, opts),
    Type2::TextValue { .. } => Ok("String".to_string()),
    Type2::IntValue { .. } => Ok("i64".to_string()),
    Type2::UintValue { .. } => Ok("u64".to_string()),
    Type2::FloatValue { .. } => Ok("f64".to_string()),
    Type2::UTF8ByteString { .. } | Type2::B16ByteString { .. } | Type2::B64ByteString { .. } => {
      Ok("Vec<u8>".to_string())
    }
    Type2::ParenthesizedType { pt, .. } => type_to_rust_string(pt, opts),
    Type2::Unwrap { ident, .. } => Ok(to_pascal_case(ident.ident)),
    Type2::TaggedData { tag, t, .. } => {
      let inner = type_to_rust_string(t, opts)?;
      if let Some(tag) = tag
        .as_ref()
        .and_then(|tag| tag.as_literal())
        .filter(|_| opts.preserve_tag_names)
      {
        Ok(format!("__CddlExplicitTag{}<{}>", tag, inner))
      } else {
        Ok(inner)
      }
    }
    Type2::Any { .. } => Ok("serde_json::Value".to_string()),
    Type2::ChoiceFromInlineGroup { .. } | Type2::ChoiceFromGroup { .. } => {
      Ok("serde_json::Value".to_string())
    }
    Type2::DataMajorType { mt, .. } => Ok(major_type_to_rust(*mt)),
  }
}

fn detect_table_type(
  group: &Group<'_>,
  opts: &CodegenOptions,
) -> Result<Option<String>, CodegenError> {
  if group.group_choices.len() != 1 {
    return Ok(None);
  }
  let gc = &group.group_choices[0];
  if gc.group_entries.len() != 1 {
    return Ok(None);
  }
  let (entry, _) = &gc.group_entries[0];
  if let GroupEntry::ValueMemberKey { ge, .. } = entry {
    if let Some(MemberKey::Type1 { t1, .. }) = &ge.member_key {
      if literal_text_key(t1).is_some() {
        return Ok(None);
      }
      let key_type = type1_to_rust_string(t1, opts)?;
      let value_type = type_to_rust_string(&ge.entry_type, opts)?;
      return Ok(Some(format!(
        "std::collections::HashMap<{}, {}>",
        key_type, value_type
      )));
    }
  }
  Ok(None)
}

fn is_null_type(type2: &Type2<'_>) -> bool {
  matches!(type2, Type2::Typename { ident, .. } if ident.ident == "null" || ident.ident == "nil")
}

fn group_to_enum_variants(
  group: &Group<'_>,
  comments: &CommentMap,
  opts: &CodegenOptions,
) -> Result<Vec<RustEnumVariant>, CodegenError> {
  let mut variants = Vec::new();
  for gc in &group.group_choices {
    for (entry, _) in &gc.group_entries {
      let variant = group_entry_to_variant(entry, comments, opts)?;
      variants.push(variant);
    }
  }
  Ok(variants)
}

fn group_entry_to_variant(
  entry: &GroupEntry<'_>,
  comments: &CommentMap,
  opts: &CodegenOptions,
) -> Result<RustEnumVariant, CodegenError> {
  match entry {
    GroupEntry::ValueMemberKey { ge, .. } => {
      let doc = comments.docs_for(vmke_line(ge));
      let variant_name = match &ge.member_key {
        Some(MemberKey::Bareword { ident, .. }) => to_pascal_case(ident.ident),
        Some(MemberKey::Value { value, .. }) => {
          let s = value.to_string();
          to_pascal_case(s.trim_matches('"'))
        }
        _ => "Variant".to_string(),
      };
      let inner = type_to_rust_string(&ge.entry_type, opts)?;
      Ok(RustEnumVariant {
        name: variant_name,
        inner_type: Some(inner),
        doc,
        ..Default::default()
      })
    }
    GroupEntry::TypeGroupname { ge, .. } => {
      let doc = comments.docs_for(ge.name.span.2);
      let variant_name = to_pascal_case(ge.name.ident);
      let inner = cddl_ident_to_rust_type(ge.name.ident, opts);
      Ok(RustEnumVariant {
        name: variant_name.clone(),
        inner_type: if is_prelude_type(ge.name.ident) {
          Some(inner)
        } else {
          Some(variant_name)
        },
        doc,
        ..Default::default()
      })
    }
    GroupEntry::InlineGroup { .. } => Ok(RustEnumVariant {
      name: "Group".to_string(),
      inner_type: None,
      doc: Vec::new(),
      ..Default::default()
    }),
  }
}

const FUNDAMENTAL_TYPES: &[(&str, &str)] = &[
  ("bool", "bool"),
  ("true", "bool"),
  ("false", "bool"),
  ("uint", "u64"),
  ("unsigned", "u64"),
  ("nint", "i64"),
  ("int", "i64"),
  ("integer", "i64"),
  ("float16", "f64"),
  ("float32", "f64"),
  ("float64", "f64"),
  ("float16-32", "f64"),
  ("float32-64", "f64"),
  ("float", "f64"),
  ("number", "f64"),
  ("tstr", "String"),
  ("text", "String"),
  ("bstr", "Vec<u8>"),
  ("bytes", "Vec<u8>"),
  ("null", "()"),
  ("nil", "()"),
  ("any", DEFAULT_ANY_TYPE),
  ("undefined", "()"),
  ("tdate", "String"),
  ("time", EPOCH_TYPE),
  ("uri", "String"),
  ("b64url", "String"),
  ("b64legacy", "String"),
  ("regexp", "String"),
  ("biguint", "Vec<u8>"),
  ("bignint", "Vec<u8>"),
  ("bigint", "Vec<u8>"),
];

fn tag_encoding_name(ident: &str) -> String {
  format!("__cddl_encoding::{}", ident)
}

fn cddl_ident_to_rust_type(ident: &str, opts: &CodegenOptions) -> String {
  if opts.preserve_tag_names && tagged_prelude(ident).is_some() {
    return tag_encoding_name(ident);
  }
  match FUNDAMENTAL_TYPES.iter().find(|(name, _)| *name == ident) {
    Some((_, target)) if !opts.fundamental_aliases => (*target).into(),
    _ => to_pascal_case(ident),
  }
}

fn referenced_fundamental_aliases(defs: &[RustTypeDef]) -> std::collections::BTreeSet<String> {
  let mut used = std::collections::BTreeSet::new();
  for def in defs {
    let types: Vec<&str> = match def {
      RustTypeDef::Struct { fields, .. } => fields.iter().map(|f| f.rust_type.as_str()).collect(),
      RustTypeDef::TypeAlias { target, .. } => vec![target],
      RustTypeDef::Enum { variants, .. } => variants
        .iter()
        .filter_map(|v| v.inner_type.as_deref())
        .collect(),
    };
    for ty in types {
      used.extend(type_tokens(ty).map(str::to_owned));
    }
  }
  used
}

fn append_fundamental_aliases(
  cddl: &CDDL<'_>,
  defs: &mut Vec<RustTypeDef>,
  opts: &CodegenOptions,
  same_scope: bool,
) -> Result<Vec<RustTypeDef>, CodegenError> {
  if !opts.fundamental_aliases {
    return Ok(Vec::new());
  }
  let available: BTreeMap<_, _> = FUNDAMENTAL_TYPES
    .iter()
    .map(|(ident, target)| {
      (
        to_pascal_case(ident),
        if *ident == "any" {
          opts.any_type()
        } else {
          *target
        },
      )
    })
    .collect();
  for key in opts.substitutions.keys().filter(|key| !key.contains('.')) {
    if available.contains_key(&to_pascal_case(key)) {
      return Err(CodegenError::ConfigurationError(format!(
        "cannot substitute fundamental type '{}'; substitute a schema field or a user-defined alias instead",
        key
      )));
    }
  }
  for rule in &cddl.rules {
    let ident = match rule {
      Rule::Type { rule, .. } => rule.name.ident,
      Rule::Group { rule, .. } => rule.name.ident,
    };
    let name = to_pascal_case(ident);
    if available.contains_key(&name) {
      return Err(CodegenError::ConfigurationError(format!(
        "generated name '{}' conflicts with a fundamental alias; rename the rule or disable fundamental_aliases", name
      )));
    }
  }
  let used = referenced_fundamental_aliases(defs);
  for target in opts.substitutions.values().chain(opts.any_type.iter()) {
    for token in target.split(|c: char| !c.is_alphanumeric() && c != '_' && c != ':' && c != '#') {
      let mut segments = token.split("::");
      let root = segments.next().unwrap_or_default();
      let root = root.strip_prefix("r#").unwrap_or(root);
      if same_scope && root == "self" {
        let next = segments.next().unwrap_or_default();
        let next = next.strip_prefix("r#").unwrap_or(next);
        if available.contains_key(next) {
          return Err(CodegenError::ConfigurationError(format!(
            "custom type '{}' refers to a reserved alias in the generated module; use an independent type outside that alias namespace",
            token
          )));
        }
      }
      if available.contains_key(root) {
        return Err(CodegenError::ConfigurationError(format!(
          "custom type '{}' conflicts with a fundamental alias; use a qualified path such as crate::{}",
          token, token
        )));
      }
    }
  }
  let aliases: Vec<_> = available
    .into_iter()
    .filter(|(name, _)| used.contains(name))
    .map(|(name, target)| RustTypeDef::TypeAlias {
      name,
      target: target.into(),
      doc: vec!["Rust representation of a fundamental CDDL type.".into()],
    })
    .collect();
  defs.extend(aliases.iter().cloned());
  Ok(aliases)
}

fn major_type_to_rust(mt: u8) -> String {
  match mt {
    0 => "u64".to_string(),
    1 => "i64".to_string(),
    2 => "Vec<u8>".to_string(),
    3 => "String".to_string(),
    4 => "Vec<serde_json::Value>".to_string(),
    5 => "std::collections::HashMap<String, serde_json::Value>".to_string(),
    7 => "bool".to_string(),
    _ => "serde_json::Value".to_string(),
  }
}

fn is_prelude_type(ident: &str) -> bool {
  FUNDAMENTAL_TYPES.iter().any(|(name, _)| *name == ident)
}

/// Name of the module holding the CBOR tag serde helpers for a whole file.
const TAG_HELPER_MOD: &str = "__cddl_tag_helpers";
const EPOCH_TYPE: &str = "__cddl_tag_helpers::Epoch";

/// Emit serde helper modules for each CBOR tag used by the generated types.
///
/// CDDL prelude types such as `tdate` and `uri` are CBOR tags wrapping a
/// simpler value (RFC 8610 Appendix D). The generated struct keeps the inner
/// Rust type (`String`), and these helpers apply the tag on the wire.
///
/// The helpers are format-aware: CBOR (and any other non-human-readable
/// format) gets the tag, while human-readable formats such as JSON keep the
/// bare value, so the same type round-trips through both. Deserialization
/// accepts an untagged value as well as a tagged one.
///
/// See https://github.com/anweiss/cddl/issues/639
fn render_tag_helpers(
  output: &mut String,
  mod_name: &str,
  defs: &[RustTypeDef],
  epoch: bool,
) -> Result<(), CodegenError> {
  let tags = collect_tags(defs);
  let adapters = needs_tag_adapters(defs);
  let explicit_tags = needs_explicit_tags(defs);
  let buffered_choices = has_buffered_cbor_choices(defs);
  let (plain_presence, encoded_presence) = optional_field_helpers(defs);
  if tags.is_empty()
    && !explicit_tags
    && !epoch
    && !buffered_choices
    && !plain_presence
    && !encoded_presence
  {
    return Ok(());
  }

  writeln!(output, "#[doc(hidden)]")?;
  writeln!(output, "#[allow(non_snake_case, unused_imports)]")?;
  writeln!(output, "pub mod {} {{", mod_name)?;

  if buffered_choices {
    render_cbor_choice_budget(output);
  }
  render_choice_byte_adapter(output, defs);
  if epoch || tags.iter().any(|tag| tag.ident == "time") {
    writeln!(output, "    pub use ::cddl_codegen_runtime::Epoch;")?;
  }
  render_optional_field_helpers(output, plain_presence, encoded_presence);
  if explicit_tags {
    render_explicit_tag_wrapper(output);
  }

  fn render_cbor_choice_budget(output: &mut String) {
    output.push_str(
      r#"
      pub(super) use ::cddl_codegen_runtime::CborChoiceBudget;

      #[derive(PartialEq, Eq, PartialOrd, Ord)]
      enum ChoiceWire<'a> {
          Integer(i128),
          Float(u64),
          Bytes(&'a [u8]),
          Text(&'a str),
          Bool(bool),
          Null,
          Tag(u64, Box<Self>),
          Array(Vec<Self>),
          Map(Vec<(Self, Self)>),
      }

      impl<'a> ChoiceWire<'a> {
          fn from_value(value: &'a ciborium::Value) -> Option<Self> {
              use ciborium::Value;
              Some(match value {
                  Value::Integer(value) => Self::Integer(i128::from(*value)),
                  Value::Float(value) => Self::Float(value.to_bits()),
                  Value::Bytes(value) => Self::Bytes(value),
                  Value::Text(value) => Self::Text(value),
                  Value::Bool(value) => Self::Bool(*value),
                  Value::Null => Self::Null,
                  Value::Tag(tag, inner) => Self::Tag(*tag, Box::new(Self::from_value(inner)?)),
                  Value::Array(values) => {
                      Self::Array(values.iter().map(Self::from_value).collect::<Option<_>>()?)
                  }
                  Value::Map(values) => {
                      // Map entry order is not part of CBOR value identity.
                      let mut entries = values.iter().map(|(key, value)| {
                          Some((Self::from_value(key)?, Self::from_value(value)?))
                      }).collect::<Option<Vec<_>>>()?;
                      entries.sort_unstable();
                      Self::Map(entries)
                  }
                  _ => return None,
              })
          }
      }

      #[allow(dead_code)]
      pub(super) fn same_choice_wire<T: serde::Serialize>(
          value: &ciborium::Value,
          candidate: &T,
      ) -> bool {
          let Ok(serialized) = ciborium::Value::serialized(candidate) else {
              return false;
          };
          match (ChoiceWire::from_value(value), ChoiceWire::from_value(&serialized)) {
              (Some(original), Some(actual)) => original == actual,
              _ => false,
          }
      }

      pub(super) fn cbor_weight(value: &ciborium::Value) -> usize {
          let mut pending = vec![value];
          let mut weight = 0usize;
          while let Some(value) = pending.pop() {
              weight = weight.saturating_add(1);
              match value {
                  ciborium::Value::Text(text) => weight = weight.saturating_add(text.len()),
                  ciborium::Value::Bytes(bytes) => weight = weight.saturating_add(bytes.len()),
                  ciborium::Value::Tag(_, inner) => pending.push(inner),
                  ciborium::Value::Array(items) => pending.extend(items),
                  ciborium::Value::Map(entries) => {
                      for (key, value) in entries {
                          pending.extend([key, value]);
                      }
                  }
                  _ => {}
              }
          }
          weight
      }
  "#,
    );
  }

  for t in tags {
    render_tag_module(output, t, adapters)?;
    render_optional_tag_module(output, t)?;
  }

  writeln!(output, "}}")?;
  writeln!(output)?;
  Ok(())
}

fn render_choice_byte_adapter(output: &mut String, defs: &[RustTypeDef]) {
  if defs.iter().any(|def| {
    matches!(def, RustTypeDef::Enum { variants, .. }
      if variants.iter().filter_map(|variant| variant.encoding.as_ref()).any(Encoding::has_bytes))
  }) {
    output.push_str(
      r#"
    pub(super) struct ChoiceBytes;
    impl<'de> serde_with::DeserializeAs<'de, Vec<u8>> for ChoiceBytes {
        fn deserialize_as<D: serde::Deserializer<'de>>(d: D) -> Result<Vec<u8>, D::Error> {
            if d.is_human_readable() {
                serde::Deserialize::deserialize(d)
            } else {
                <serde_with::Bytes as serde_with::DeserializeAs<'de, Vec<u8>>>::deserialize_as(d)
            }
        }
    }
"#,
    );
  }
}

fn render_explicit_tag_wrapper(output: &mut String) {
  output.push_str(r#"
    pub struct Tagged<const TAG: u64, A>(std::marker::PhantomData<A>);
    impl<T: ?Sized, const TAG: u64, A: serde_with::SerializeAs<T>> serde_with::SerializeAs<T> for Tagged<TAG, A> {
        fn serialize_as<S: serde::Serializer>(v: &T, s: S) -> Result<S::Ok, S::Error> {
            let wrapped = serde_with::ser::SerializeAsWrap::<T, A>::new(v);
            if s.is_human_readable() {
                serde::Serialize::serialize(&wrapped, s)
            } else {
                serde::Serialize::serialize(&ciborium::tag::Required::<_, TAG>(wrapped), s)
            }
        }
    }
    impl<'de, T, const TAG: u64, A: serde_with::DeserializeAs<'de, T>> serde_with::DeserializeAs<'de, T> for Tagged<TAG, A> {
        fn deserialize_as<D: serde::Deserializer<'de>>(d: D) -> Result<T, D::Error> {
            use serde::Deserialize;
            if d.is_human_readable() {
                Ok(serde_with::de::DeserializeAsWrap::<T, A>::deserialize(d)?.into_inner())
            } else {
                Ok(ciborium::tag::Accepted::<serde_with::de::DeserializeAsWrap<T, A>, TAG>::deserialize(d)?.0.into_inner())
            }
        }
    }
"#);
}

fn render_tag_module(
  output: &mut String,
  tagged: TaggedPrelude,
  adapters: bool,
) -> Result<(), CodegenError> {
  let TaggedPrelude { ident, tag, inner } = tagged;
  let module = ident.replace('-', "_");
  writeln!(
    output,
    "    /// serde helper for CDDL `{}` (CBOR tag {}).",
    ident, tag
  )?;
  writeln!(output, "    pub mod {} {{", module)?;
  if inner == EPOCH_TYPE {
    render_epoch_tag_module(output, false);
    if adapters {
      render_epoch_tag_adapter(output);
    }
    writeln!(output, "    }}")?;
    return Ok(());
  }
  writeln!(
    output,
    "        use serde::{{Deserialize, Deserializer, Serialize, Serializer}};"
  )?;
  writeln!(output)?;
  render_tag_serialize_fn(output, inner, tag)?;
  render_tag_deserialize_fn(output, inner, tag)?;
  if adapters {
    render_tag_adapter(output, inner)?;
  }
  writeln!(output, "    }}")?;
  writeln!(output)?;
  Ok(())
}

fn render_epoch_tag_module(output: &mut String, optional: bool) {
  output.push_str(if optional {
    r#"
        use serde::{Deserialize, Deserializer, Serializer};
        pub fn serialize<T: serde::Serialize, S: Serializer>(v: &Option<T>, s: S) -> Result<S::Ok, S::Error> {
            match v {
                Some(v) if !s.is_human_readable() => s.serialize_some(&ciborium::tag::Required::<_, 1>(v)),
                _ => serde::Serialize::serialize(v, s),
            }
        }
        pub fn deserialize<'de, T: Deserialize<'de>, D: Deserializer<'de>>(d: D) -> Result<Option<T>, D::Error> {
            if d.is_human_readable() { Option::deserialize(d) }
            else { Ok(Option::<ciborium::tag::Accepted<T, 1>>::deserialize(d)?.map(|v| v.0)) }
        }
"#
  } else {
    r#"
        use serde::{Deserialize, Deserializer, Serialize, Serializer};
        pub fn serialize<T: Serialize, S: Serializer>(v: &T, s: S) -> Result<S::Ok, S::Error> {
            if s.is_human_readable() { v.serialize(s) }
            else { ciborium::tag::Required::<_, 1>(v).serialize(s) }
        }
        pub fn deserialize<'de, T: Deserialize<'de>, D: Deserializer<'de>>(d: D) -> Result<T, D::Error> {
            if d.is_human_readable() { T::deserialize(d) }
            else { Ok(ciborium::tag::Accepted::<T, 1>::deserialize(d)?.0) }
        }
"#
  });
}

fn render_epoch_tag_adapter(output: &mut String) {
  output.push_str(
    r#"
        pub struct Adapter;
        impl<T: Serialize> serde_with::SerializeAs<T> for Adapter {
            fn serialize_as<S: Serializer>(v: &T, s: S) -> Result<S::Ok, S::Error> { serialize(v, s) }
        }
        impl<'de, T: Deserialize<'de>> serde_with::DeserializeAs<'de, T> for Adapter {
            fn deserialize_as<D: Deserializer<'de>>(d: D) -> Result<T, D::Error> { deserialize(d) }
        }
"#,
  );
}

fn render_tag_serialize_fn(output: &mut String, inner: &str, tag: u64) -> Result<(), CodegenError> {
  writeln!(
    output,
    "        pub fn serialize<S: Serializer>(v: &{}, s: S) -> Result<S::Ok, S::Error> {{",
    inner
  )?;
  writeln!(output, "            if s.is_human_readable() {{")?;
  writeln!(output, "                v.serialize(s)")?;
  writeln!(output, "            }} else {{")?;
  writeln!(
    output,
    "                ciborium::tag::Required::<&{}, {}>(v).serialize(s)",
    inner, tag
  )?;
  writeln!(output, "            }}")?;
  writeln!(output, "        }}")?;
  writeln!(output)?;
  Ok(())
}

fn render_tag_deserialize_fn(
  output: &mut String,
  inner: &str,
  tag: u64,
) -> Result<(), CodegenError> {
  writeln!(
    output,
    "        pub fn deserialize<'de, D: Deserializer<'de>>(d: D) -> Result<{}, D::Error> {{",
    inner
  )?;
  writeln!(output, "            if d.is_human_readable() {{")?;
  writeln!(output, "                {}::deserialize(d)", inner)?;
  writeln!(output, "            }} else {{")?;
  writeln!(
    output,
    "                Ok(ciborium::tag::Accepted::<{}, {}>::deserialize(d)?.0)",
    inner, tag
  )?;
  writeln!(output, "            }}")?;
  writeln!(output, "        }}")?;
  Ok(())
}

fn render_tag_adapter(output: &mut String, inner: &str) -> Result<(), CodegenError> {
  writeln!(output, "        pub struct Adapter;")?;
  writeln!(
    output,
    "        impl serde_with::SerializeAs<{}> for Adapter {{",
    inner
  )?;
  writeln!(output, "            fn serialize_as<S: Serializer>(v: &{}, s: S) -> Result<S::Ok, S::Error> {{ serialize(v, s) }}", inner)?;
  writeln!(output, "        }}")?;
  writeln!(
    output,
    "        impl<'de> serde_with::DeserializeAs<'de, {}> for Adapter {{",
    inner
  )?;
  writeln!(output, "            fn deserialize_as<D: Deserializer<'de>>(d: D) -> Result<{}, D::Error> {{ deserialize(d) }}", inner)?;
  writeln!(output, "        }}")?;
  Ok(())
}

fn render_optional_tag_module(
  output: &mut String,
  tagged: TaggedPrelude,
) -> Result<(), CodegenError> {
  let TaggedPrelude { ident, tag, inner } = tagged;
  let module = ident.replace('-', "_");
  writeln!(
    output,
    "    /// serde helper for an optional CDDL `{}`.",
    ident
  )?;
  writeln!(output, "    pub mod {}_opt {{", module)?;
  if inner == EPOCH_TYPE {
    render_epoch_tag_module(output, true);
    writeln!(output, "    }}")?;
    return Ok(());
  }
  writeln!(
    output,
    "        use serde::{{Deserialize, Deserializer, Serializer}};"
  )?;
  writeln!(output)?;
  render_optional_tag_serialize_fn(output, inner, tag)?;
  render_optional_tag_deserialize_fn(output, inner, tag)?;
  writeln!(output, "    }}")?;
  Ok(())
}

fn render_optional_tag_serialize_fn(
  output: &mut String,
  inner: &str,
  tag: u64,
) -> Result<(), CodegenError> {
  writeln!(
    output,
    "        pub fn serialize<S: Serializer>(v: &Option<{}>, s: S) -> Result<S::Ok, S::Error> {{",
    inner
  )?;
  writeln!(output, "            match v {{")?;
  writeln!(output, "                Some(v) => {{")?;
  writeln!(output, "                    if s.is_human_readable() {{")?;
  writeln!(output, "                        s.serialize_some(v)")?;
  writeln!(output, "                    }} else {{")?;
  writeln!(
    output,
    "                        s.serialize_some(&ciborium::tag::Required::<&{}, {}>(v))",
    inner, tag
  )?;
  writeln!(output, "                    }}")?;
  writeln!(output, "                }}")?;
  writeln!(output, "                None => s.serialize_none(),")?;
  writeln!(output, "            }}")?;
  writeln!(output, "        }}")?;
  writeln!(output)?;
  Ok(())
}

fn render_optional_tag_deserialize_fn(
  output: &mut String,
  inner: &str,
  tag: u64,
) -> Result<(), CodegenError> {
  writeln!(output, "        pub fn deserialize<'de, D: Deserializer<'de>>(d: D) -> Result<Option<{}>, D::Error> {{", inner)?;
  writeln!(output, "            if d.is_human_readable() {{")?;
  writeln!(
    output,
    "                Option::<{}>::deserialize(d)",
    inner
  )?;
  writeln!(output, "            }} else {{")?;
  writeln!(
    output,
    "                Ok(Option::<ciborium::tag::Accepted<{}, {}>>::deserialize(d)?.map(|a| a.0))",
    inner, tag
  )?;
  writeln!(output, "            }}")?;
  writeln!(output, "        }}")?;
  Ok(())
}

/// Collect the distinct CBOR tags referenced by a set of generated types.
fn collect_tags(defs: &[RustTypeDef]) -> Vec<TaggedPrelude> {
  let mut tags: Vec<TaggedPrelude> = Vec::new();
  for def in defs {
    if let RustTypeDef::Struct { fields, .. } = def {
      for field in fields {
        if let Some(t) = field.tag {
          if !tags.iter().any(|existing| existing.ident == t.ident) {
            tags.push(t);
          }
        }
      }
    }
    for encoding in definition_encodings(def) {
      encoding.tags(&mut tags);
    }
  }
  tags
}

fn needs_tag_adapters(defs: &[RustTypeDef]) -> bool {
  defs.iter().any(|def| match def {
    RustTypeDef::Enum { .. } => definition_encodings(def)
      .into_iter()
      .any(|encoding| !matches!(encoding, Encoding::Tag(_)) && encoding.has_tag()),
    _ => definition_encodings(def).into_iter().any(Encoding::has_tag),
  })
}

fn definition_encodings(def: &RustTypeDef) -> Vec<&Encoding> {
  match def {
    RustTypeDef::Struct { fields, .. } => fields
      .iter()
      .filter_map(|field| field.encoding.as_ref())
      .collect(),
    RustTypeDef::Enum { variants, .. } => variants
      .iter()
      .filter_map(|variant| variant.encoding.as_ref())
      .collect(),
    RustTypeDef::TypeAlias { .. } => Vec::new(),
  }
}

fn needs_explicit_tags(defs: &[RustTypeDef]) -> bool {
  fn contains(encoding: &Encoding) -> bool {
    match encoding {
      Encoding::ExplicitTag(..) => true,
      Encoding::Container(_, args) => args.iter().flatten().any(contains),
      _ => false,
    }
  }
  defs.iter().flat_map(definition_encodings).any(contains)
}

fn preserves_cbor_wire(variants: &[RustEnumVariant], preserve_wire: bool) -> bool {
  preserve_wire
    || variants
      .iter()
      .any(|variant| variant.encoding.is_some() || !variant.wire_tags.is_plain())
}

fn has_buffered_cbor_choices(defs: &[RustTypeDef]) -> bool {
  defs.iter().any(|def| {
    matches!(def, RustTypeDef::Enum { variants, preserve_wire, .. }
      if preserves_cbor_wire(variants, *preserve_wire)
        && (variants.is_empty() || !variants.iter().all(is_string_literal_variant)))
  })
}

fn render_type_defs(defs: &[RustTypeDef], opts: &CodegenOptions) -> Result<String, CodegenError> {
  let mut output = String::new();
  let key_aliases = known_type_aliases(defs);

  render_tag_helpers(
    &mut output,
    TAG_HELPER_MOD,
    defs,
    referenced_fundamental_aliases(defs).contains(EPOCH_TYPE),
  )?;

  for (idx, def) in defs.iter().enumerate() {
    if idx > 0 {
      output.push('\n');
    }
    render_definition(&mut output, def, opts, &key_aliases, TAG_HELPER_MOD)?;
  }

  Ok(output)
}

fn render_definition(
  output: &mut String,
  def: &RustTypeDef,
  opts: &CodegenOptions,
  aliases: &BTreeMap<String, String>,
  tag_mod: &str,
) -> Result<(), CodegenError> {
  match def {
    RustTypeDef::Struct {
      name,
      fields,
      doc,
      deny_unknown_fields,
    } => render_struct(
      output,
      name,
      fields,
      doc,
      tag_mod,
      opts,
      *deny_unknown_fields,
    ),
    RustTypeDef::TypeAlias { name, target, doc } => render_type_alias(output, name, target, doc),
    RustTypeDef::Enum {
      name,
      variants,
      doc,
      group_choice,
      preserve_wire,
    } => render_enum(
      output,
      name,
      variants,
      doc,
      opts,
      aliases,
      (*group_choice, *preserve_wire, tag_mod),
    ),
  }
}

/// Write doc comment lines (each rendered as a Rust `///` line) with the given
/// indentation prefix.
fn render_doc(output: &mut String, doc: &[String], indent: &str) -> Result<(), CodegenError> {
  for line in doc {
    if line.is_empty() {
      writeln!(output, "{}///", indent)?;
    } else {
      writeln!(output, "{}/// {}", indent, line)?;
    }
  }
  Ok(())
}

/// Build a `serde_with` conversion spec for a generated field type, or `None`
/// when the type contains no byte strings.
///
/// CDDL `bstr` / `bytes` map to `Vec<u8>`, which serde encodes as an *array of
/// integers* rather than a CBOR byte string (major type 2). Annotating the
/// field with `#[serde_as(as = "serde_with::Bytes")]` restores the correct
/// encoding without changing the public type of the field.
///
/// The spec mirrors the shape of the Rust type, replacing each `Vec<u8>` with
/// `serde_with::Bytes` and every other position with `_`, so byte strings
/// nested inside containers are handled too:
///
/// | Rust type | Spec |
/// |---|---|
/// | `Vec<u8>` | `serde_with::Bytes` |
/// | `Vec<Vec<u8>>` | `Vec<serde_with::Bytes>` |
/// | `std::collections::HashMap<String, Vec<u8>>` | `std::collections::HashMap<_, serde_with::Bytes>` |
/// | `String` | `None` |
///
/// See https://github.com/anweiss/cddl/issues/638
fn serde_as_spec(rust_type: &str) -> Option<String> {
  let rust_type = rust_type.trim();

  if rust_type == "Vec<u8>" {
    return Some("serde_with::Bytes".to_string());
  }

  let open = rust_type.find('<')?;
  if !rust_type.ends_with('>') {
    return None;
  }

  let base = &rust_type[..open];
  let args = split_generic_args(&rust_type[open + 1..rust_type.len() - 1]);

  let specs = args
    .iter()
    .map(|arg| serde_as_spec(arg))
    .collect::<Vec<_>>();

  if specs.iter().all(Option::is_none) {
    return None;
  }

  let rendered = specs
    .into_iter()
    .map(|spec| spec.unwrap_or_else(|| "_".to_string()))
    .collect::<Vec<_>>()
    .join(", ");

  Some(format!("{}<{}>", base, rendered))
}

/// Split the inside of a generic argument list on top-level commas, ignoring
/// commas nested inside further generic arguments.
fn split_generic_args(args: &str) -> Vec<String> {
  let mut out = Vec::new();
  let mut depth = 0usize;
  let mut current = String::new();

  for c in args.chars() {
    match c {
      '<' | '(' | '[' => {
        depth += 1;
        current.push(c);
      }
      '>' | ')' | ']' => {
        depth = depth.saturating_sub(1);
        current.push(c);
      }
      ',' if depth == 0 => {
        out.push(current.trim().to_string());
        current.clear();
      }
      _ => current.push(c),
    }
  }

  if !current.trim().is_empty() {
    out.push(current.trim().to_string());
  }

  out
}

fn ensure_disjoint_group_keys(fields: &[RustField]) -> Result<(), CodegenError> {
  let mut routed = BTreeSet::new();
  let direct: BTreeSet<_> = fields
    .iter()
    .filter(|field| !field.flatten_group && !field.flatten && !field.flatten_object)
    .map(field_wire_key)
    .collect();
  for field in fields.iter().filter(|field| field.flatten_group) {
    for key in &field.group_keys {
      if direct.contains(key) || !routed.insert(key) {
        let label = match key {
          GroupKey::Text(text) => text.clone(),
          GroupKey::Integer(value) => value.to_string(),
        };
        return Err(CodegenError::ConfigurationError(format!(
          "overlapping flattened group keys ('{label}') require backtracking and are not supported"
        )));
      }
    }
  }
  Ok(())
}

fn validate_group_layout(fields: &[RustField]) -> Result<(), CodegenError> {
  ensure_disjoint_group_keys(fields)?;
  if fields
    .iter()
    .any(|field| field.flatten_group || field.flatten_object)
    && fields.iter().any(|field| field.flatten)
  {
    return Err(CodegenError::ConfigurationError(
      "flattened groups and group choices combined with typed map entries are not supported".into(),
    ));
  }
  if fields.iter().any(|field| field.flatten_object)
    && (fields.iter().any(|field| field.integer_key.is_some()) || numeric_group_map(fields))
  {
    return Err(CodegenError::ConfigurationError(
      "substituted groups combined with integer literal keys are not supported".into(),
    ));
  }
  if fields.iter().any(|field| field.flatten_object)
    && fields.iter().any(|field| field.preserve_wire)
  {
    return Err(CodegenError::ConfigurationError(
      "substituted groups combined with wire-preserving group choices are not supported".into(),
    ));
  }
  Ok(())
}

fn buffers_group_map(fields: &[RustField]) -> bool {
  numeric_group_map(fields)
    || fields
      .iter()
      .any(|field| field.flatten_group && field.preserve_wire)
}

fn numeric_group_map(fields: &[RustField]) -> bool {
  fields.iter().any(|field| field.flatten_group)
    && fields.iter().any(|field| {
      field.integer_key.is_some()
        || field
          .group_keys
          .iter()
          .any(|key| matches!(key, GroupKey::Integer(_)))
    })
}

fn field_encoding_spec(field: &RustField, tag_mod: &str) -> Option<String> {
  let default = if field.integer_key.is_some() {
    "serde_with::Same"
  } else {
    "_"
  };
  field
    .encoding
    .as_ref()
    .map(|e| e.spec_with_default(tag_mod, default))
    .or_else(|| serde_as_spec(&field.rust_type))
}

fn render_struct(
  output: &mut String,
  name: &str,
  fields: &[RustField],
  doc: &[String],
  tag_mod: &str,
  opts: &CodegenOptions,
  deny_unknown_fields: bool,
) -> Result<(), CodegenError> {
  validate_group_layout(fields)?;
  render_doc(output, doc, "")?;

  // Byte-string fields need serde_with to encode as CBOR major type 2 rather
  // than as an array of integers. The attribute must precede the derive.
  let field_specs = fields
    .iter()
    .map(|field| field_encoding_spec(field, tag_mod))
    .collect::<Vec<_>>();

  if field_specs.iter().any(Option::is_some) {
    writeln!(output, "#[serde_with::serde_as]")?;
  }

  // serde's flatten buffers unknown entries in a format-neutral representation
  // that drops CBOR tags and cannot dispatch between differently keyed maps, so
  // typed-key entries and integer literal keys decode through a generated map
  // visitor. Group-choice fields use serde's flattened enum handling instead.
  let buffered_groups = buffers_group_map(fields);
  let custom_de = buffered_groups || fields.iter().any(|f| f.flatten || f.integer_key.is_some());
  let derives = if custom_de {
    "Clone, Debug, serde::Serialize"
  } else {
    "Clone, Debug, serde::Deserialize, serde::Serialize"
  };
  writeln!(output, "#[derive({})]", derives)?;
  if deny_unknown_fields {
    writeln!(output, "#[serde(deny_unknown_fields)]")?;
  }
  if opts.non_exhaustive {
    writeln!(output, "#[non_exhaustive]")?;
  }
  writeln!(output, "pub struct {} {{", name)?;
  render_struct_fields(
    output,
    name,
    fields,
    &field_specs,
    tag_mod,
    !buffered_groups,
  )?;
  if buffered_groups {
    render_buffered_group_deserialize(
      output,
      name,
      fields,
      &field_specs,
      tag_mod,
      deny_unknown_fields,
    )?;
    render_buffered_text_group_deserializers(output, name, fields)?;
  } else if custom_de {
    render_flatten_deserialize(output, name, fields, &field_specs, tag_mod)?;
  }
  Ok(())
}

fn render_buffered_text_group_deserializers(
  output: &mut String,
  name: &str,
  fields: &[RustField],
) -> Result<(), CodegenError> {
  if !numeric_group_map(fields) {
    for field in fields.iter().filter(|field| field.flatten_group) {
      render_group_field_deserializer(output, name, field)?;
    }
  }
  Ok(())
}

fn render_struct_fields(
  output: &mut String,
  name: &str,
  fields: &[RustField],
  specs: &[Option<String>],
  tag_mod: &str,
  route_text_fields: bool,
) -> Result<(), CodegenError> {
  for (field, spec) in fields.iter().zip(specs) {
    if route_text_fields && field.flatten_group {
      writeln!(
        output,
        "    #[serde(deserialize_with = {:?})]",
        format!("__cddl_group_{}_{}", name, field.name)
      )?;
    }
    let serializer = field
      .integer_key
      .map(|_| format!("__cddl_integer_{}_{}", to_snake_case(name), field.name));
    render_struct_field(output, field, spec.clone(), tag_mod, serializer.as_deref())?;
  }
  writeln!(output, "}}")?;
  for (field, spec) in fields.iter().zip(specs) {
    if let Some(key) = field.integer_key {
      render_integer_field_serializer(output, name, field, key, spec.as_deref(), tag_mod)?;
    } else if route_text_fields && field.flatten_group {
      render_group_field_deserializer(output, name, field)?;
    }
  }
  Ok(())
}

fn render_group_field_deserializer(
  output: &mut String,
  name: &str,
  field: &RustField,
) -> Result<(), CodegenError> {
  let helper = format!("__cddl_group_{}_{}", name, field.name);
  let field_type = wrap_field_type(field, field.rust_type.clone());
  writeln!(output, "#[allow(non_snake_case)]")?;
  writeln!(
    output,
    "fn {helper}<'de, __CddlD: serde::Deserializer<'de>>(d: __CddlD) -> Result<{field_type}, __CddlD::Error> {{"
  )?;
  writeln!(output, "    struct Routed<D>(D);")?;
  writeln!(
    output,
    "    impl<'de, D: serde::Deserializer<'de>> serde::Deserializer<'de> for Routed<D> {{"
  )?;
  writeln!(output, "        type Error = D::Error;")?;
  // FlatMapDeserializer claims the struct's known keys before the untagged
  // enum buffers the map. Unrelated sibling entries remain unconsumed.
  writeln!(output, "        fn deserialize_any<V: serde::de::Visitor<'de>>(self, visitor: V) -> Result<V::Value, Self::Error> {{")?;
  writeln!(
    output,
    "            self.0.deserialize_struct(\"CDDL group choice\", &{:?}, visitor)",
    field
      .group_keys
      .iter()
      .filter_map(|key| match key {
        GroupKey::Text(text) => Some(text.as_str()),
        GroupKey::Integer(_) => None,
      })
      .collect::<Vec<_>>()
  )?;
  writeln!(output, "        }}")?;
  writeln!(
    output,
    "        fn is_human_readable(&self) -> bool {{ self.0.is_human_readable() }}"
  )?;
  writeln!(output, "        serde::forward_to_deserialize_any! {{ bool i8 i16 i32 i64 u8 u16 u32 u64 f32 f64 char str string bytes byte_buf option unit unit_struct newtype_struct seq tuple tuple_struct map struct enum identifier ignored_any }}")?;
  writeln!(output, "    }}")?;
  if field.is_optional {
    let inner_type = if field.is_boxed {
      format!("Box<{}>", field.rust_type)
    } else {
      field.rust_type.clone()
    };
    writeln!(
      output,
      "    #[derive(serde::Deserialize)] #[serde(deny_unknown_fields)] struct Empty {{}}"
    )?;
    writeln!(output, "    #[derive(serde::Deserialize)] #[serde(untagged)] enum Optional {{ Absent(Empty), Present({inner_type}) }}")?;
    writeln!(output, "    match <Optional as serde::Deserialize>::deserialize(Routed(d))? {{ Optional::Absent(_) => Ok(None), Optional::Present(value) => Ok(Some(value)) }}")?;
  } else {
    writeln!(
      output,
      "    <{field_type} as serde::Deserialize>::deserialize(Routed(d))"
    )?;
  }
  writeln!(output, "}}")?;
  Ok(())
}

fn render_buffered_group_deserialize(
  output: &mut String,
  name: &str,
  fields: &[RustField],
  specs: &[Option<String>],
  tag_mod: &str,
  deny_unknown_fields: bool,
) -> Result<(), CodegenError> {
  let numeric = numeric_group_map(fields);
  writeln!(
    output,
    "impl<'de> serde::Deserialize<'de> for {name} {{
    fn deserialize<__CddlD: serde::Deserializer<'de>>(d: __CddlD) -> Result<Self, __CddlD::Error> {{"
  )?;
  if numeric {
    writeln!(
      output,
      "        if d.is_human_readable() {{
            return Err(serde::de::Error::custom(\"integer-keyed CDDL group maps require CBOR decoding\"));
        }}"
    )?;
  } else {
    render_text_group_decode(output, name, fields, specs, tag_mod, deny_unknown_fields)?;
  }
  writeln!(
    output,
    "
        use ciborium::Value as __CddlValue;
        use serde::de::Error as _;
        let __CddlValue::Map(entries) = <__CddlValue as serde::Deserialize>::deserialize(d)? else {{
            return Err(__CddlD::Error::custom(\"expected a CDDL map\"));
        }};"
  )?;
  for (i, (field, spec)) in fields.iter().zip(specs).enumerate() {
    if field.flatten_group {
      writeln!(output, "        let mut __f{i} = Vec::new();")?;
    } else {
      render_flatten_value_wrapper(output, i, field, spec.clone(), tag_mod)?;
      writeln!(output, "        let mut __f{i} = None;")?;
    }
  }
  render_buffered_group_routes(output, fields, deny_unknown_fields, !numeric)?;
  writeln!(output, "        Ok(Self {{")?;
  render_buffered_group_field_init(output, fields, numeric)?;
  writeln!(output, "        }})\n    }}\n}}")?;
  Ok(())
}

fn render_buffered_group_field_init(
  output: &mut String,
  fields: &[RustField],
  numeric: bool,
) -> Result<(), CodegenError> {
  for (i, field) in fields.iter().enumerate() {
    if field.flatten_group {
      let value =
        format!("__CddlValue::Map(__f{i}).deserialized().map_err(__CddlD::Error::custom)?");
      let value = if field.is_optional {
        format!("if __f{i}.is_empty() {{ None }} else {{ Some({value}) }}")
      } else {
        value
      };
      writeln!(output, "            {}: {value},", field.name)?;
    } else if field.is_optional && !numeric && !uses_field_presence(field) {
      writeln!(
        output,
        "            {}: __f{i}.unwrap_or_default(),",
        field.name
      )?;
    } else {
      render_flatten_field_init(output, i, field)?;
    }
  }
  Ok(())
}

fn render_text_group_decode(
  output: &mut String,
  name: &str,
  fields: &[RustField],
  specs: &[Option<String>],
  tag_mod: &str,
  deny_unknown_fields: bool,
) -> Result<(), CodegenError> {
  writeln!(output, "        if d.is_human_readable() {{")?;
  if specs.iter().any(Option::is_some) {
    writeln!(output, "            #[serde_with::serde_as]")?;
  }
  writeln!(output, "            #[derive(serde::Deserialize)]")?;
  if deny_unknown_fields {
    writeln!(output, "            #[serde(deny_unknown_fields)]")?;
  }
  writeln!(output, "            struct __CddlHuman {{")?;
  for (field, spec) in fields.iter().zip(specs) {
    if field.flatten_group {
      writeln!(
        output,
        "    #[serde(deserialize_with = {:?})]",
        format!("__cddl_group_{name}_{}", field.name)
      )?;
    }
    render_struct_field(output, field, spec.clone(), tag_mod, None)?;
  }
  writeln!(
    output,
    "            }}
            let value = <__CddlHuman as serde::Deserialize>::deserialize(d)?;
            return Ok(Self {{"
  )?;
  for field in fields {
    writeln!(
      output,
      "                {}: value.{},",
      field.name, field.name
    )?;
  }
  writeln!(output, "            }});\n        }}")?;
  Ok(())
}

fn render_buffered_group_routes(
  output: &mut String,
  fields: &[RustField],
  deny_unknown_fields: bool,
  text_optionals: bool,
) -> Result<(), CodegenError> {
  let mut text = String::new();
  let mut integers = String::new();
  for (i, field) in fields.iter().enumerate() {
    let keys = if field.flatten_group {
      field.group_keys.clone()
    } else {
      vec![field_wire_key(field)]
    };
    for key in keys {
      match key {
        GroupKey::Text(key) => writeln!(text, "                    {key:?} => Some({i}),")?,
        GroupKey::Integer(key) => {
          writeln!(integers, "                    {key}i128 => Some({i}),")?
        }
      }
    }
  }
  writeln!(
    output,
    "        for (key, value) in entries {{
            let route = match &key {{
                __CddlValue::Text(key) => match key.as_str() {{
{text}                    _ => None,
                }},
                __CddlValue::Integer(key) => match i128::from(*key) {{
{integers}                    _ => None,
                }},
                _ => None,
            }};
            match route {{"
  )?;
  for (i, field) in fields.iter().enumerate() {
    if field.flatten_group {
      writeln!(
        output,
        "                Some({i}) => __f{i}.push((key, value)),"
      )?;
    } else {
      let payload = if text_optionals && field.is_optional && !uses_field_presence(field) {
        format!("value.deserialized::<Option<__CddlValue{i}>>().map_err(__CddlD::Error::custom)?.map(|v| v.0)")
      } else {
        format!("value.deserialized::<__CddlValue{i}>().map_err(__CddlD::Error::custom)?.0")
      };
      writeln!(
        output,
        "                Some({i}) => {{
                    if __f{i}.is_some() {{ return Err(__CddlD::Error::duplicate_field({:?})); }}
                    __f{i} = Some({payload});
                }},",
        field.original_name
      )?;
    }
  }
  let unknown = if deny_unknown_fields {
    "return Err(__CddlD::Error::custom(\"unknown CDDL group key\"))"
  } else {
    "{}"
  };
  writeln!(
    output,
    "                _ => {unknown},\n            }}\n        }}"
  )?;
  Ok(())
}

fn render_integer_field_serializer(
  output: &mut String,
  name: &str,
  field: &RustField,
  key: i128,
  spec: Option<&str>,
  tag_mod: &str,
) -> Result<(), CodegenError> {
  let helper = format!("__cddl_integer_{}_{}", to_snake_case(name), field.name);
  let value_type = if field.is_boxed {
    format!("Box<{}>", field.rust_type)
  } else {
    field.rust_type.clone()
  };
  writeln!(
    output,
    "fn {helper}<__CddlSerializer: serde::Serializer>(value: &{}, serializer: __CddlSerializer) -> Result<__CddlSerializer::Ok, __CddlSerializer::Error> {{",
    wrap_field_type(field, field.rust_type.clone())
  )?;
  writeln!(output, "    use serde::ser::SerializeMap;")?;
  writeln!(
    output,
    "    struct __CddlIntegerValue<'a>(&'a {value_type});"
  )?;
  writeln!(output, "    impl serde::Serialize for __CddlIntegerValue<'_> {{\n        fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {{")?;
  let serialize = if let Some(spec) = spec {
    let spec = if field.is_boxed {
      format!("Box<{spec}>")
    } else {
      spec.to_string()
    };
    format!("serde_with::As::<{spec}>::serialize")
  } else if let Some(tag) = field.tag {
    format!("{}::{}::serialize", tag_mod, tag.ident.replace('-', "_"))
  } else {
    "serde::Serialize::serialize".into()
  };
  writeln!(
    output,
    "            {serialize}(self.0, serializer)\n        }}\n    }}"
  )?;
  if field.is_optional {
    writeln!(output, "    let mut map = serializer.serialize_map(Some(usize::from(value.is_some())))?;\n    if let Some(value) = value {{")?;
  } else {
    writeln!(
      output,
      "    let mut map = serializer.serialize_map(Some(1))?;"
    )?;
  }
  let key_type = if key < 0 { "i64" } else { "u64" };
  writeln!(
    output,
    "    map.serialize_entry(&({key}{key_type}), &__CddlIntegerValue(value))?;"
  )?;
  if field.is_optional {
    writeln!(output, "    }}")?;
  }
  writeln!(output, "    map.end()\n}}")?;
  Ok(())
}

/// Emit a hand-written `Deserialize` that reads each value directly from the
/// map, so values keep their wire representation (including CBOR tags).
fn render_flatten_deserialize(
  output: &mut String,
  name: &str,
  fields: &[RustField],
  specs: &[Option<String>],
  tag_mod: &str,
) -> Result<(), CodegenError> {
  writeln!(output, "impl<'de> serde::Deserialize<'de> for {} {{", name)?;
  writeln!(
    output,
    "    fn deserialize<__CddlDeserializer: serde::Deserializer<'de>>(d: __CddlDeserializer) -> Result<Self, __CddlDeserializer::Error> {{"
  )?;
  for (i, (field, spec)) in fields.iter().zip(specs).enumerate() {
    render_flatten_value_wrapper(output, i, field, spec.clone(), tag_mod)?;
    if let Some(key) = field.integer_key {
      render_literal_key_wrapper(output, i, key)?;
    }
  }
  let keys: Vec<Option<(String, Option<String>)>> = fields
    .iter()
    .zip(specs)
    .map(|(field, spec)| flatten_key(field, spec.as_ref()))
    .collect();
  for (i, key) in keys.iter().enumerate() {
    if let Some((key_type, Some(key_spec))) = key {
      render_flatten_key_wrapper(output, i, key_type, key_spec)?;
    }
  }
  let wire_keys = render_flatten_keys(output, fields, &keys)?;
  writeln!(output, "        struct __CddlVisitor;")?;
  writeln!(
    output,
    "        impl<'de> serde::de::Visitor<'de> for __CddlVisitor {{"
  )?;
  writeln!(output, "            type Value = {};", name)?;
  writeln!(output, "            fn expecting(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {{ f.write_str(\"a map\") }}")?;
  writeln!(output, "            fn visit_map<__CddlMapAccess: serde::de::MapAccess<'de>>(self, mut map: __CddlMapAccess) -> Result<Self::Value, __CddlMapAccess::Error> {{")?;
  render_flatten_visit_body(output, name, fields, &keys, wire_keys)?;
  writeln!(output, "            }}\n        }}")?;
  writeln!(
    output,
    "        d.deserialize_map(__CddlVisitor)\n    }}\n}}"
  )?;
  Ok(())
}

fn render_literal_key_wrapper(
  output: &mut String,
  index: usize,
  key: i128,
) -> Result<(), CodegenError> {
  let wire_type = if key < 0 { "i64" } else { "u64" };
  writeln!(output, "        struct __CddlLiteralKey{};", index)?;
  writeln!(
    output,
    "        impl<'de> serde::Deserialize<'de> for __CddlLiteralKey{} {{",
    index
  )?;
  writeln!(
    output,
    "            fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {{"
  )?;
  writeln!(
    output,
    "                let value = <{} as serde::Deserialize>::deserialize(d)? as i128;",
    wire_type
  )?;
  writeln!(
    output,
    "                if value == {} {{ Ok(Self) }} else {{ Err(serde::de::Error::custom(\"unexpected integer map key\")) }}",
    key
  )?;
  writeln!(output, "            }}\n        }}")?;
  Ok(())
}

/// The generic arguments of a rendered type such as `HashMap<K, V>`.
fn generic_args(ty: &str) -> Vec<String> {
  match ty.find('<').filter(|_| ty.ends_with('>')) {
    Some(open) => split_generic_args(&ty[open + 1..ty.len() - 1]),
    None => Vec::new(),
  }
}

/// The key type of a flattened entries field, plus the serde adapter its keys
/// need while decoding (for example `serde_with::Bytes` for `bstr` keys).
fn flatten_key(field: &RustField, spec: Option<&String>) -> Option<(String, Option<String>)> {
  if !field.flatten {
    return None;
  }
  let key_type = generic_args(&field.rust_type)
    .into_iter()
    .next()
    .unwrap_or_else(|| "String".into());
  let key_spec = spec
    .and_then(|spec| generic_args(spec).into_iter().next())
    .filter(|spec| spec != "_");
  Some((key_type, key_spec))
}

/// A transparent newtype that applies a flattened field's key encoding while
/// decoding one map key.
fn render_flatten_key_wrapper(
  output: &mut String,
  index: usize,
  key_type: &str,
  key_spec: &str,
) -> Result<(), CodegenError> {
  writeln!(output, "        #[serde_with::serde_as]")?;
  writeln!(
    output,
    "        #[derive(serde::Deserialize, serde::Serialize)]\n        #[serde(transparent)]"
  )?;
  writeln!(output, "        struct __CddlKeyEntry{}(", index)?;
  writeln!(
    output,
    "            #[serde_as(as = \"{}\", no_default)]",
    key_spec
  )?;
  writeln!(output, "            {},\n        );", key_type)?;
  Ok(())
}

/// A transparent newtype carrying a field's codec attributes, used to read one
/// map value. Flattened fields are read one entry value at a time.
fn render_flatten_value_wrapper(
  output: &mut String,
  index: usize,
  field: &RustField,
  spec: Option<String>,
  tag_mod: &str,
) -> Result<(), CodegenError> {
  let (ty, spec) = if field.flatten {
    let value_spec = spec
      .and_then(|s| generic_args(&s).get(1).cloned())
      .filter(|s| s != "_");
    let value_type = generic_args(&field.rust_type)
      .get(1)
      .cloned()
      .unwrap_or_else(|| field.rust_type.clone());
    (value_type, value_spec)
  } else {
    let mut value_field = field.clone();
    value_field.is_optional = false;
    (
      wrap_field_type(&value_field, field.rust_type.clone()),
      spec.map(|spec| wrap_field_type(&value_field, spec)),
    )
  };
  if spec.is_some() {
    writeln!(output, "        #[serde_with::serde_as]")?;
  }
  writeln!(
    output,
    "        #[derive(serde::Deserialize)]\n        #[serde(transparent)]"
  )?;
  writeln!(output, "        struct __CddlValue{}(", index)?;
  if let Some(spec) = spec {
    writeln!(
      output,
      "            #[serde_as(as = \"{}\", no_default)]",
      spec
    )?;
  }
  if let Some(t) = field.tag.filter(|_| !field.flatten) {
    writeln!(
      output,
      "            #[serde(with = \"{}::{}\")]",
      tag_mod,
      t.ident.replace('-', "_")
    )?;
  }
  writeln!(output, "            {},\n        );", ty)?;
  Ok(())
}

/// Map keys are tried as named fields first, then as each typed key in order.
fn render_flatten_keys(
  output: &mut String,
  fields: &[RustField],
  keys: &[Option<(String, Option<String>)>],
) -> Result<bool, CodegenError> {
  let named = fields.iter().any(|f| !f.flatten && f.integer_key.is_none());
  if named {
    render_named_map_keys(output, fields)?;
  }
  let mut variants = Vec::new();
  for (i, field) in fields.iter().enumerate() {
    if field.integer_key.is_some() {
      variants.push((format!("Literal{i}"), format!("__CddlLiteralKey{i}"), None));
    }
  }
  if named {
    variants.push(("Field".into(), "__CddlField".into(), None));
  }
  for (i, key) in keys.iter().enumerate() {
    let Some((key_type, key_spec)) = key else {
      continue;
    };
    let ty = if key_spec.is_some() {
      format!("__CddlKeyEntry{i}")
    } else {
      key_type.clone()
    };
    let mut wire = fields[i].key_wire_tags.clone();
    wire
      .tags
      .extend(flatten_key_encoding(&fields[i]).and_then(Encoding::wire_tag));
    variants.push((format!("Entries{i}"), ty, Some(wire)));
  }
  writeln!(
    output,
    "        #[derive(serde::Deserialize)]\n        #[serde(untagged)]\n        enum __CddlKey {{"
  )?;
  for (name, ty, _) in &variants {
    writeln!(output, "            {name}({ty}),")?;
  }
  writeln!(output, "        }}")?;
  let wire_keys = variants
    .iter()
    .any(|(_, _, wire)| wire.as_ref().is_some_and(|wire| !wire.is_plain()))
    || fields.iter().any(flatten_key_preserves_contents);
  if wire_keys {
    render_wire_keys(output, &variants)?;
  }
  Ok(wire_keys)
}

fn render_named_map_keys(output: &mut String, fields: &[RustField]) -> Result<(), CodegenError> {
  writeln!(
    output,
    "        #[derive(serde::Deserialize)]\n        enum __CddlField {{"
  )?;
  for (i, field) in fields
    .iter()
    .enumerate()
    .filter(|(_, f)| !f.flatten && f.integer_key.is_none())
  {
    writeln!(
      output,
      "            #[serde(rename = {:?})] F{},",
      field.original_name, i
    )?;
  }
  writeln!(output, "        }}")?;
  Ok(())
}

fn flatten_key_preserves_contents(field: &RustField) -> bool {
  field.flatten
    && (field.preserve_wire || flatten_key_encoding(field).is_some_and(Encoding::has_tag))
}

fn flatten_key_encoding(field: &RustField) -> Option<&Encoding> {
  let Encoding::Container(_, args) = field.encoding.as_ref()? else {
    return None;
  };
  args.first()?.as_ref()
}

type MapKeyVariant = (String, String, Option<WireTags>);

fn render_wire_keys(output: &mut String, variants: &[MapKeyVariant]) -> Result<(), CodegenError> {
  output.push_str(
    r#"
        struct __CddlWireKey(__CddlKey);
        impl<'de> serde::Deserialize<'de> for __CddlWireKey {
            fn deserialize<__CddlD: serde::Deserializer<'de>>(d: __CddlD) -> Result<Self, __CddlD::Error> {
                if d.is_human_readable() {
                    return <__CddlKey as serde::Deserialize>::deserialize(d).map(Self);
                }
                let key = <ciborium::Value as serde::Deserialize>::deserialize(d)?;
"#,
  );
  let mut ordered: Vec<_> = variants.iter().collect();
  ordered.sort_by_key(|(_, _, wire)| wire.as_ref().is_some_and(|wire| wire.any));
  if ordered
    .iter()
    .any(|(_, _, wire)| wire.as_ref().is_none_or(|wire| !wire.any))
  {
    writeln!(output, "                let tag = match &key {{ ciborium::Value::Tag(tag, _) => Some(*tag), _ => None }};")?;
  }
  let has_fallback = ordered
    .iter()
    .any(|(_, _, wire)| wire.as_ref().is_some_and(|wire| !wire.any));
  if has_fallback {
    writeln!(output, "                let mut fallback = None;")?;
  }
  for (name, ty, wire) in ordered {
    let guard = wire
      .as_ref()
      .map_or_else(|| "tag.is_none()".into(), |wire| wire.guard("tag", true));
    writeln!(
      output,
      "                if {guard} {{ if let Ok(v) = key.deserialized::<{ty}>() {{"
    )?;
    if wire.as_ref().is_some_and(|wire| !wire.any) {
      writeln!(output, "                    let native = ciborium::Value::serialized(&v).is_ok_and(|actual| actual == key);")?;
      writeln!(
        output,
        "                    let candidate = Self(__CddlKey::{name}(v));"
      )?;
      writeln!(
        output,
        "                    if native {{ return Ok(candidate); }}"
      )?;
      writeln!(
        output,
        "                    if fallback.is_none() {{ fallback = Some(candidate); }}"
      )?;
    } else {
      writeln!(
        output,
        "                    return Ok(Self(__CddlKey::{name}(v)));"
      )?;
    }
    writeln!(output, "                }} }}")?;
  }
  if has_fallback {
    writeln!(
      output,
      "                if let Some(key) = fallback {{ return Ok(key); }}"
    )?;
  }
  output.push_str(
    r#"
                Err(serde::de::Error::custom("no matching CDDL map key"))
            }
        }
"#,
  );
  Ok(())
}

fn render_flatten_visit_body(
  output: &mut String,
  name: &str,
  fields: &[RustField],
  keys: &[Option<(String, Option<String>)>],
  wire_keys: bool,
) -> Result<(), CodegenError> {
  render_flatten_accumulators(output, fields)?;
  let next = if wire_keys {
    "map.next_key::<__CddlWireKey>()?.map(|key| key.0)"
  } else {
    "map.next_key::<__CddlKey>()?"
  };
  writeln!(
    output,
    "                while let Some(key) = {next} {{\n                    match key {{"
  )?;
  for (i, field) in fields.iter().enumerate() {
    render_flatten_match_arm(output, i, field, keys.get(i).and_then(|k| k.as_ref()))?;
  }
  writeln!(output, "                    }}\n                }}")?;
  writeln!(output, "                Ok({} {{", name)?;
  for (i, field) in fields.iter().enumerate() {
    render_flatten_field_init(output, i, field)?;
  }
  writeln!(output, "                }})")?;
  Ok(())
}

fn render_flatten_accumulators(
  output: &mut String,
  fields: &[RustField],
) -> Result<(), CodegenError> {
  for (i, field) in fields.iter().enumerate() {
    if field.flatten {
      // The accumulator uses the (possibly substituted) field type, so custom
      // map types such as BTreeMap keep working.
      writeln!(
        output,
        "                let mut __f{} = <{} as Default>::default();",
        i, field.rust_type
      )?;
    } else {
      writeln!(output, "                let mut __f{} = None;", i)?;
    }
  }
  Ok(())
}

fn render_flatten_match_arm(
  output: &mut String,
  i: usize,
  field: &RustField,
  key: Option<&(String, Option<String>)>,
) -> Result<(), CodegenError> {
  if field.flatten {
    let key_expr = if key.is_some_and(|(_, spec)| spec.is_some()) {
      "k.0"
    } else {
      "k"
    };
    writeln!(output, "                        __CddlKey::Entries{i}(k) => {{ __f{i}.insert({key_expr}, map.next_value::<__CddlValue{i}>()?.0); }}")?;
  } else if field.integer_key.is_some() {
    writeln!(
      output,
      "                        __CddlKey::Literal{i}(_) => {{\n                            if __f{i}.is_some() {{ return Err(serde::de::Error::duplicate_field({:?})); }}\n                            __f{i} = Some(map.next_value::<__CddlValue{i}>()?.0);\n                        }}",
      field.original_name
    )?;
  } else {
    writeln!(output, "                        __CddlKey::Field(__CddlField::F{i}) => {{\n                            if __f{i}.is_some() {{ return Err(serde::de::Error::duplicate_field({:?})); }}\n                            __f{i} = Some(map.next_value::<__CddlValue{i}>()?.0);\n                        }}", field.original_name)?;
  }
  Ok(())
}

fn render_flatten_field_init(
  output: &mut String,
  i: usize,
  field: &RustField,
) -> Result<(), CodegenError> {
  match (field.flatten, field.is_optional) {
    (true, true) => {
      // A wildcard matches any number of entries, including none, so an
      // optional wildcard group is absent exactly when nothing matched.
      writeln!(
        output,
        "                    {}: (!__f{}.is_empty()).then_some(__f{}),",
        field.name, i, i
      )?;
    }
    (true, false) => writeln!(output, "                    {}: __f{},", field.name, i)?,
    (false, true) => writeln!(output, "                    {}: __f{},", field.name, i)?,
    (false, false) => writeln!(
      output,
      "                    {}: __f{}.ok_or_else(|| serde::de::Error::missing_field({:?}))?,",
      field.name, i, field.original_name
    )?,
  }
  Ok(())
}
fn wrap_field_type(field: &RustField, ty: String) -> String {
  let ty = if field.is_boxed {
    format!("Box<{}>", ty)
  } else {
    ty
  };
  if field.is_optional {
    format!("Option<{}>", ty)
  } else {
    ty
  }
}

fn uses_field_presence(field: &RustField) -> bool {
  field.is_optional
    && field.tag.is_none()
    && !field.flatten
    && !field.flatten_group
    && !field.flatten_object
}

fn optional_field_helpers(defs: &[RustTypeDef]) -> (bool, bool) {
  let mut plain = false;
  let mut encoded = false;
  for def in defs {
    if let RustTypeDef::Struct { fields, .. } = def {
      for field in fields
        .iter()
        .filter(|field| uses_field_presence(field) && field.integer_key.is_none())
      {
        if field_encoding_spec(field, "").is_some() {
          encoded = true;
        } else {
          plain = true;
        }
      }
    }
  }
  (plain, encoded)
}

fn render_optional_field_helpers(output: &mut String, plain: bool, encoded: bool) {
  if plain {
    output.push_str(
      r#"
    #[allow(dead_code)]
    pub(super) fn present<'de, D: serde::Deserializer<'de>, T: serde::Deserialize<'de>>(
        d: D,
    ) -> Result<Option<T>, D::Error> {
        T::deserialize(d).map(Some)
    }
"#,
    );
  }
  if encoded {
    output.push_str(r#"
    #[allow(dead_code)]
    pub(super) struct Present<A>(std::marker::PhantomData<A>);
    impl<'de, T, A: serde_with::DeserializeAs<'de, T>> serde_with::DeserializeAs<'de, Option<T>> for Present<A> {
        fn deserialize_as<D: serde::Deserializer<'de>>(d: D) -> Result<Option<T>, D::Error> {
            A::deserialize_as(d).map(Some)
        }
    }
"#);
  }
}

fn render_struct_field(
  output: &mut String,
  field: &RustField,
  spec: Option<String>,
  tag_mod: &str,
  integer_serializer: Option<&str>,
) -> Result<(), CodegenError> {
  render_doc(output, &field.doc, "    ")?;
  if let Some(serializer) = integer_serializer {
    return render_integer_struct_field(output, field, serializer);
  }
  if field.flatten || field.flatten_group || field.flatten_object {
    writeln!(output, "    #[serde(flatten)]")?;
  }
  if uses_field_presence(field) {
    render_field_presence_attributes(output, field, spec, tag_mod)?;
  } else if let Some(spec) = spec {
    let spec = wrap_field_type(field, spec);
    writeln!(output, "    #[serde_as(as = \"{}\")]", spec)?;
  }
  if let Some(t) = field.tag {
    let module = t.ident.replace('-', "_");
    if field.is_optional {
      // serde drops the implicit Option default once a custom
      // deserializer is attached, so an absent key would otherwise fail.
      writeln!(
        output,
        "    #[serde(default, with = \"{}::{}_opt\")]",
        tag_mod, module
      )?;
    } else {
      writeln!(output, "    #[serde(with = \"{}::{}\")]", tag_mod, module)?;
    }
  }
  if field.name != field.original_name {
    writeln!(output, "    #[serde(rename = {:?})]", field.original_name)?;
  }
  if field.is_optional {
    writeln!(
      output,
      "    #[serde(skip_serializing_if = \"Option::is_none\")]"
    )?;
  }
  let field_type = wrap_field_type(field, field.rust_type.clone());
  writeln!(output, "    pub {}: {},", field.name, field_type)?;
  Ok(())
}

fn render_field_presence_attributes(
  output: &mut String,
  field: &RustField,
  spec: Option<String>,
  tag_mod: &str,
) -> Result<(), CodegenError> {
  if let Some(spec) = spec {
    let serial = wrap_field_type(field, spec.clone());
    let mut value = field.clone();
    value.is_optional = false;
    let payload = wrap_field_type(&value, spec);
    writeln!(output, "    #[serde(default)]")?;
    writeln!(
      output,
      "    #[serde_as(serialize_as = {serial:?}, deserialize_as = {:?}, no_default)]",
      format!("{tag_mod}::Present<{payload}>")
    )?;
  } else {
    writeln!(
      output,
      "    #[serde(default, deserialize_with = \"{tag_mod}::present\")]"
    )?;
  }
  Ok(())
}

fn render_integer_struct_field(
  output: &mut String,
  field: &RustField,
  serializer: &str,
) -> Result<(), CodegenError> {
  writeln!(
    output,
    "    #[serde(flatten, serialize_with = {:?})]",
    serializer
  )?;
  if field.is_optional {
    writeln!(
      output,
      "    #[serde(skip_serializing_if = \"Option::is_none\")]"
    )?;
  }
  writeln!(
    output,
    "    pub {}: {},",
    field.name,
    wrap_field_type(field, field.rust_type.clone())
  )?;
  Ok(())
}

fn render_type_alias(
  output: &mut String,
  name: &str,
  target: &str,
  doc: &[String],
) -> Result<(), CodegenError> {
  render_doc(output, doc, "")?;
  writeln!(output, "pub type {} = {};", name, target)?;
  Ok(())
}

fn append_choice_docs(doc: &mut Vec<String>, extra: Vec<String>) {
  if !extra.is_empty() && !doc.windows(extra.len()).any(|block| block == extra) {
    if !doc.is_empty() {
      doc.push(String::new());
    }
    doc.extend(extra);
  }
}

fn unique_enum_variants(variants: &[RustEnumVariant]) -> Vec<RustEnumVariant> {
  let mut seen: BTreeMap<_, Vec<usize>> = BTreeMap::new();
  let mut unique: Vec<RustEnumVariant> = Vec::new();
  for variant in variants {
    let key = (&variant.name, &variant.inner_type, &variant.rename);
    let candidates = seen.entry(key).or_default();
    if let Some(&index) = candidates.iter().find(|&&i| {
      unique[i].encoding == variant.encoding
        && unique[i].wire_tags == variant.wire_tags
        && unique[i].is_boxed == variant.is_boxed
    }) {
      append_choice_docs(&mut unique[index].doc, variant.doc.clone());
    } else {
      candidates.push(unique.len());
      unique.push(variant.clone());
    }
  }
  let mut reserved: BTreeSet<_> = unique.iter().map(|v| v.name.clone()).collect();
  let mut used = BTreeSet::new();
  for variant in &mut unique {
    if used.insert(variant.name.clone()) {
      continue;
    }
    // Keep distinct payloads and wire literals even when their Rust names
    // collide, without taking a name belonging to a later variant.
    let mut suffix = 2;
    let mut name = format!("{}{}", variant.name, suffix);
    while reserved.contains(&name) {
      suffix += 1;
      name = format!("{}{}", variant.name, suffix);
    }
    reserved.insert(name.clone());
    used.insert(name.clone());
    variant.name = name;
  }
  unique
}

fn render_enum(
  output: &mut String,
  name: &str,
  variants: &[RustEnumVariant],
  doc: &[String],
  opts: &CodegenOptions,
  aliases: &BTreeMap<String, String>,
  layout: (bool, bool, &str),
) -> Result<(), CodegenError> {
  let (group_choice, preserve_wire, tag_mod) = layout;
  let preserve_wire = preserves_cbor_wire(variants, preserve_wire);
  let mut opts = opts.clone();
  opts.other_variant &= !group_choice;
  let opts = &opts;
  let unique = unique_enum_variants(variants);
  let variants = unique.as_slice();
  // An enum whose variants are all string literals (`a = "x" / "y"`) is a
  // closed set of strings on the wire. serde's untagged representation cannot
  // express that -- it deserializes a unit variant from `null` only -- so such
  // enums get a string-based representation instead.
  let string_enum = !variants.is_empty() && variants.iter().all(is_string_literal_variant);

  if string_enum {
    return render_string_enum(output, name, variants, doc, opts);
  }
  if preserve_wire
    || variants
      .iter()
      .any(|variant| is_string_literal_variant(variant) || plain_unit_payload(variant, aliases))
  {
    return render_mixed_enum(
      output,
      name,
      variants,
      doc,
      opts,
      aliases,
      preserve_wire.then_some((tag_mod, group_choice)),
    );
  }

  render_doc(output, doc, "")?;
  writeln!(
    output,
    "#[derive(Clone, Debug, serde::Deserialize, serde::Serialize{})]",
    enum_key_derives(variants, aliases)
  )?;
  writeln!(output, "#[serde(untagged)]")?;
  if opts.non_exhaustive {
    writeln!(output, "#[non_exhaustive]")?;
  }
  writeln!(output, "pub enum {} {{", name)?;
  render_untagged_variants(output, variants)?;
  if opts.other_variant && !variants.iter().any(|v| v.name == "Other") {
    render_other_variant_doc(output)?;
    writeln!(output, "    Other(String),")?;
  }
  writeln!(output, "}}")?;
  Ok(())
}

fn render_cbor_choice_body(
  output: &mut String,
  variants: &[RustEnumVariant],
  group_choice: bool,
  tag_mod: &str,
  synthesized_other: bool,
) -> Result<(), CodegenError> {
  let variants = &variants[..variants.len() - usize::from(synthesized_other)];
  let has_tagged_branch = variants
    .iter()
    .any(|variant| choice_wire_tag(variant).is_some() || !variant.wire_tags.is_plain());
  let allow_bare_tagged = !variants.iter().any(|variant| variant.wire_tags.any);
  let mut ordered: Vec<_> = variants
    .iter()
    .enumerate()
    .filter(|(_, v)| !is_string_literal_variant(v))
    .map(|(i, v)| {
      (
        i,
        v,
        cbor_choice_guard(v, group_choice, has_tagged_branch, allow_bare_tagged),
      )
    })
    .collect();
  ordered.sort_by_key(|(_, variant, _)| variant.wire_tags.any);
  let has_fallback = ordered
    .iter()
    .any(|(_, variant, _)| checks_native_choice(variant));
  writeln!(
    output,
    "        if !d.is_human_readable() {{
            let budget = {tag_mod}::CborChoiceBudget::enter().map_err(serde::de::Error::custom)?;
            let value = <ciborium::Value as serde::Deserialize>::deserialize(d)?;
            let weight = {tag_mod}::cbor_weight(&value);
            budget.buffer(weight).map_err(serde::de::Error::custom)?;"
  )?;
  if ordered
    .iter()
    .any(|(_, variant, guard)| variant.inner_type.is_some() && guard.contains("wire_tag"))
  {
    writeln!(
      output,
      "            let wire_tag = match &value {{ ciborium::Value::Tag(tag, _) => Some(*tag), _ => None }};"
    )?;
  }
  if has_fallback {
    writeln!(output, "            let mut fallback = None;")?;
  }
  for variant in variants.iter().filter(|v| is_string_literal_variant(v)) {
    writeln!(output, "            if matches!(&value, ciborium::Value::Text(s) if s == {:?}) {{ return Ok(Self::{}); }}", variant.rename.as_ref().unwrap(), variant.name)?;
  }
  for (i, variant, guard) in ordered {
    if let Some(inner) = variant.payload_type() {
      render_cbor_payload_arm(output, i, variant, inner, &guard, tag_mod)?;
    } else {
      writeln!(
        output,
        "            if matches!(value, ciborium::Value::Null) {{ return Ok(Self::{}); }}",
        variant.name
      )?;
    }
  }
  if has_fallback {
    writeln!(
      output,
      "            if let Some(value) = fallback {{ return Ok(value); }}"
    )?;
  }
  if synthesized_other {
    writeln!(output, "            if let ciborium::Value::Text(other) = value {{ return Ok(Self::Other(other)); }}")?;
  }
  writeln!(
    output,
    "            return Err(serde::de::Error::custom(\"no matching CDDL alternative\"));
        }}"
  )?;
  Ok(())
}

fn checks_native_choice(variant: &RustEnumVariant) -> bool {
  variant.inner_type.is_some() && !variant.wire_tags.any
}

fn render_cbor_payload_arm(
  output: &mut String,
  index: usize,
  variant: &RustEnumVariant,
  inner: String,
  guard: &str,
  tag_mod: &str,
) -> Result<(), CodegenError> {
  let encoded = variant.encoding.is_some();
  let ty = if encoded {
    format!("__CddlEncoded{index}")
  } else {
    inner
  };
  let payload = variant.decoded_payload();
  writeln!(
    output,
    "            if {guard} {{
                budget.charge(weight).map_err(serde::de::Error::custom)?;
                let decoded = value.deserialized::<{ty}>();
                budget.check().map_err(serde::de::Error::custom)?;
                if let Ok(v) = decoded {{"
  )?;
  if checks_native_choice(variant) {
    writeln!(
      output,
      "                let candidate = Self::{}({payload});",
      variant.name
    )?;
    writeln!(
      output,
      "                budget.charge(weight).map_err(serde::de::Error::custom)?;
                if {tag_mod}::same_choice_wire(&value, &candidate) {{ return Ok(candidate); }}"
    )?;
    writeln!(
      output,
      "                if fallback.is_none() {{ fallback = Some(candidate); }}"
    )?;
  } else {
    writeln!(
      output,
      "                return Ok(Self::{}({payload}));",
      variant.name
    )?;
  }
  writeln!(output, "            }} }}")?;
  Ok(())
}

fn cbor_choice_guard(
  variant: &RustEnumVariant,
  group_choice: bool,
  has_tagged_branch: bool,
  allow_bare_tagged: bool,
) -> String {
  if group_choice || (variant.inline_payload && choice_wire_tag(variant).is_none()) {
    return "matches!(value, ciborium::Value::Map(_))".into();
  }
  if !has_tagged_branch {
    return "true".into();
  }
  let wire = &variant.wire_tags;
  let allow_bare = allow_bare_tagged || wire.bare || wire.is_plain();
  let guard = if let Some(tag) = choice_wire_tag(variant) {
    if allow_bare_tagged || wire.bare {
      format!("wire_tag.is_none() || wire_tag == Some({tag})")
    } else {
      format!("wire_tag == Some({tag})")
    }
  } else {
    wire.guard("wire_tag", allow_bare)
  };
  if !allow_bare && wire.null {
    format!("({guard}) || matches!(value, ciborium::Value::Null)")
  } else {
    guard
  }
}

fn choice_wire_tag(variant: &RustEnumVariant) -> Option<u64> {
  variant.encoding.as_ref().and_then(Encoding::wire_tag)
}

fn render_untagged_variants(
  output: &mut String,
  variants: &[RustEnumVariant],
) -> Result<(), CodegenError> {
  for variant in variants {
    render_doc(output, &variant.doc, "    ")?;
    if let Some(rename) = &variant.rename {
      writeln!(output, "    #[serde(rename = \"{}\")]", rename)?;
    }
    if let Some(inner) = variant.payload_type() {
      writeln!(output, "    {}({}),", variant.name, inner)?;
    } else {
      writeln!(output, "    {},", variant.name)?;
    }
  }
  Ok(())
}

fn is_string_literal_variant(variant: &RustEnumVariant) -> bool {
  variant.inner_type.is_none() && variant.rename.is_some()
}

fn plain_unit_payload(variant: &RustEnumVariant, aliases: &BTreeMap<String, String>) -> bool {
  if variant.encoding.is_some() || variant.is_boxed {
    return false;
  }
  let mut ty = variant.inner_type.as_deref();
  for _ in 0..=aliases.len() {
    if ty == Some("()") {
      return true;
    }
    ty = ty.and_then(|name| aliases.get(name)).map(String::as_str);
    if ty.is_none() {
      break;
    }
  }
  false
}

fn enum_key_derives(
  variants: &[RustEnumVariant],
  aliases: &BTreeMap<String, String>,
) -> &'static str {
  // Only derive for payloads known to implement all three traits. Floats,
  // generated structs and user-supplied types need not implement Eq or Hash.
  if variants.iter().all(|variant| {
    variant
      .inner_type
      .as_deref()
      .is_none_or(|inner| hashable_payload(inner, aliases))
  }) {
    ", PartialEq, Eq, Hash"
  } else {
    ""
  }
}

fn hashable_payload(inner: &str, aliases: &BTreeMap<String, String>) -> bool {
  let mut inner = inner;
  let mut seen = BTreeSet::new();
  while let Some(target) = aliases.get(inner) {
    if !seen.insert(inner) {
      return false;
    }
    inner = target;
  }
  matches!(inner, "i64" | "u64" | "bool" | "String" | "Vec<u8>" | "()")
    || inner.rsplit_once("::Epoch").is_some_and(|(path, rest)| {
      let module = path.rsplit("::").next().unwrap_or(path);
      rest.is_empty()
        && (module == TAG_HELPER_MOD
          || module
            .strip_prefix(TAG_HELPER_MOD)
            .is_some_and(|suffix| suffix.starts_with('_')))
    })
}

/// Keep literal unit variants on the public enum, but decode them through a
/// string enum before trying the typed alternatives of the untagged choice.
fn render_mixed_enum(
  output: &mut String,
  name: &str,
  variants: &[RustEnumVariant],
  doc: &[String],
  opts: &CodegenOptions,
  aliases: &BTreeMap<String, String>,
  wire: Option<(&str, bool)>,
) -> Result<(), CodegenError> {
  let mut variants = variants.to_vec();
  let synthesized_other = opts.other_variant && !variants.iter().any(|v| v.name == "Other");
  if synthesized_other {
    variants.push(RustEnumVariant {
      name: "Other".into(),
      inner_type: Some("String".into()),
      doc: Vec::new(),
      ..Default::default()
    });
  }
  render_doc(output, doc, "")?;
  writeln!(
    output,
    "#[derive(Clone, Debug{})]",
    enum_key_derives(&variants, aliases)
  )?;
  if opts.non_exhaustive {
    writeln!(output, "#[non_exhaustive]")?;
  }
  writeln!(output, "pub enum {} {{", name)?;
  for variant in &variants {
    render_doc(output, &variant.doc, "    ")?;
    match variant.payload_type() {
      Some(inner) => writeln!(output, "    {}({}),", variant.name, inner)?,
      None => writeln!(output, "    {},", variant.name)?,
    }
  }
  writeln!(output, "}}")?;
  render_mixed_enum_serialize(output, name, &variants, wire.map(|(tag_mod, _)| tag_mod))?;
  render_mixed_enum_deserialize(output, name, &variants, aliases, wire, synthesized_other)
}

fn render_mixed_enum_serialize(
  output: &mut String,
  name: &str,
  variants: &[RustEnumVariant],
  tag_mod: Option<&str>,
) -> Result<(), CodegenError> {
  writeln!(output, "impl serde::Serialize for {} {{", name)?;
  writeln!(
    output,
    "    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {{"
  )?;
  writeln!(output, "        match self {{")?;
  for variant in variants {
    if variant.inner_type.is_some() {
      let serialize = match (tag_mod, &variant.encoding) {
        (Some(tag_mod), Some(Encoding::Tag(tag))) => {
          format!("{tag_mod}::{}::serialize", tag.ident.replace('-', "_"))
        }
        (Some(tag_mod), Some(encoding)) => {
          format!(
            "serde_with::As::<{}>::serialize",
            encoding.spec_with_default(tag_mod, "serde_with::Same")
          )
        }
        _ => "serde::Serialize::serialize".into(),
      };
      let value = if variant.is_boxed && variant.encoding.is_some() {
        "v.as_ref()"
      } else {
        "v"
      };
      writeln!(
        output,
        "            Self::{}(v) => {serialize}({value}, s),",
        variant.name
      )?;
    } else if let Some(text) = &variant.rename {
      writeln!(
        output,
        "            Self::{} => s.serialize_str({:?}),",
        variant.name, text
      )?;
    } else {
      writeln!(
        output,
        "            Self::{} => s.serialize_unit(),",
        variant.name
      )?;
    }
  }
  writeln!(output, "        }}\n    }}\n}}")?;
  Ok(())
}

/// The string-only literal proxy for a mixed choice. A derived enum would
/// also accept Serde's externally tagged `{"literal": null}` form and capture
/// maps that belong to a typed alternative.
fn render_mixed_literal_helper(
  output: &mut String,
  variants: &[RustEnumVariant],
) -> Result<(), CodegenError> {
  writeln!(output, "        enum __CddlLiterals {{")?;
  for variant in variants.iter().filter(|v| is_string_literal_variant(v)) {
    writeln!(output, "            {},", variant.name)?;
  }
  writeln!(output, "        }}")?;
  writeln!(
    output,
    "        impl<'de> serde::Deserialize<'de> for __CddlLiterals {{"
  )?;
  writeln!(
    output,
    "            fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {{"
  )?;
  writeln!(
    output,
    "                Ok(match <String as serde::Deserialize>::deserialize(d)?.as_str() {{"
  )?;
  for variant in variants.iter().filter(|v| is_string_literal_variant(v)) {
    writeln!(
      output,
      "                    {:?} => Self::{},",
      variant.rename.as_deref().unwrap_or(&variant.name),
      variant.name
    )?;
  }
  let expected = variants
    .iter()
    .filter(|v| is_string_literal_variant(v))
    .filter_map(|v| v.rename.as_ref().map(|r| format!("{:?}", r)))
    .collect::<Vec<_>>()
    .join(", ");
  writeln!(
    output,
    "                    other => return Err(serde::de::Error::unknown_variant(other, &[{}])),",
    expected
  )?;
  writeln!(output, "                }})")?;
  writeln!(output, "            }}\n        }}")?;
  Ok(())
}
fn render_mixed_enum_deserialize(
  output: &mut String,
  name: &str,
  variants: &[RustEnumVariant],
  aliases: &BTreeMap<String, String>,
  wire: Option<(&str, bool)>,
  synthesized_other: bool,
) -> Result<(), CodegenError> {
  writeln!(output, "impl<'de> serde::Deserialize<'de> for {} {{", name)?;
  writeln!(
    output,
    "    fn deserialize<__CddlD: serde::Deserializer<'de>>(d: __CddlD) -> Result<Self, __CddlD::Error> {{"
  )?;
  if let Some((tag_mod, group_choice)) = wire {
    render_choice_encoding_wrappers(output, variants, tag_mod)?;
    render_cbor_choice_body(output, variants, group_choice, tag_mod, synthesized_other)?;
  }
  render_mixed_choice_proxy(output, variants, aliases)?;
  render_mixed_enum_decode_arms(output, variants)?;
  writeln!(output, "        }})\n    }}\n}}")?;
  Ok(())
}

fn render_mixed_choice_proxy(
  output: &mut String,
  variants: &[RustEnumVariant],
  aliases: &BTreeMap<String, String>,
) -> Result<(), CodegenError> {
  let has_literals = variants.iter().any(is_string_literal_variant);
  if has_literals {
    render_mixed_literal_helper(output, variants)?;
  }
  if variants
    .iter()
    .any(|variant| plain_unit_payload(variant, aliases))
  {
    output.push_str(
      r#"
        fn __cddl_unit<'de, D: serde::Deserializer<'de>>(d: D) -> Result<(), D::Error> {
            // Buffered CBOR null can be represented as an absent option rather than unit.
            match <Option<serde::de::IgnoredAny> as serde::Deserialize>::deserialize(d)? {
                None => Ok(()),
                Some(_) => Err(serde::de::Error::custom("expected CDDL null")),
            }
        }
"#,
    );
  }
  writeln!(output, "        #[derive(serde::Deserialize)]\n        #[serde(untagged)]\n        enum __CddlChoice {{")?;
  if has_literals {
    writeln!(output, "            Literals(__CddlLiterals),")?;
  }
  for (i, variant) in variants
    .iter()
    .enumerate()
    .filter(|(_, v)| v.rename.is_none())
  {
    match variant.payload_type() {
      Some(_) if variant.encoding.is_some() => {
        writeln!(output, "            V{i}(__CddlEncoded{i}),")?
      }
      Some(_) if plain_unit_payload(variant, aliases) => writeln!(
        output,
        "            V{i}(#[serde(deserialize_with = \"__cddl_unit\")] ()),"
      )?,
      Some(inner) => writeln!(output, "            V{}({}),", i, inner)?,
      None => writeln!(output, "            V{},", i)?,
    }
  }
  writeln!(
    output,
    "        }}\n        Ok(match <__CddlChoice as serde::Deserialize>::deserialize(d)? {{"
  )?;
  Ok(())
}

fn render_choice_encoding_wrappers(
  output: &mut String,
  variants: &[RustEnumVariant],
  tag_mod: &str,
) -> Result<(), CodegenError> {
  for (i, variant) in variants.iter().enumerate() {
    let (Some(inner), Some(encoding)) = (&variant.inner_type, &variant.encoding) else {
      continue;
    };
    if !matches!(encoding, Encoding::Tag(_)) {
      writeln!(output, "        #[serde_with::serde_as]")?;
    }
    writeln!(
      output,
      "        #[derive(serde::Deserialize)]\n        #[serde(transparent)]\n        struct __CddlEncoded{i}("
    )?;
    match encoding {
      Encoding::Tag(tag) => writeln!(
        output,
        "            #[serde(with = \"{tag_mod}::{}\")]",
        tag.ident.replace('-', "_")
      )?,
      other => writeln!(
        output,
        "            #[serde_as(deserialize_as = {:?}, no_default)]",
        other.spec_with_bytes(tag_mod, "_", &format!("{tag_mod}::ChoiceBytes"))
      )?,
    }
    writeln!(output, "            {inner},\n        );")?;
  }
  Ok(())
}

fn render_mixed_enum_decode_arms(
  output: &mut String,
  variants: &[RustEnumVariant],
) -> Result<(), CodegenError> {
  for (i, variant) in variants.iter().enumerate() {
    if variant.inner_type.is_some() {
      let value = variant.decoded_payload();
      writeln!(
        output,
        "            __CddlChoice::V{}(v) => Self::{}({value}),",
        i, variant.name
      )?;
    } else if variant.rename.is_some() {
      writeln!(
        output,
        "            __CddlChoice::Literals(__CddlLiterals::{}) => Self::{},",
        variant.name, variant.name
      )?;
    } else {
      writeln!(
        output,
        "            __CddlChoice::V{} => Self::{},",
        i, variant.name
      )?;
    }
  }
  Ok(())
}

/// Render an enum whose variants are all string literals.
///
/// serde is implemented by hand rather than derived, because neither the
/// default nor the untagged representation round-trips a bare string through a
/// unit variant, and because `other_variant` needs a catch-all that serde has
/// no attribute for outside internally-tagged enums.
fn render_string_enum(
  output: &mut String,
  name: &str,
  variants: &[RustEnumVariant],
  doc: &[String],
  opts: &CodegenOptions,
) -> Result<(), CodegenError> {
  render_doc(output, doc, "")?;
  writeln!(output, "#[derive(Clone, Debug, PartialEq, Eq, Hash)]")?;
  if opts.non_exhaustive {
    writeln!(output, "#[non_exhaustive]")?;
  }
  writeln!(output, "pub enum {} {{", name)?;
  for variant in variants {
    render_doc(output, &variant.doc, "    ")?;
    writeln!(output, "    {},", variant.name)?;
  }
  if opts.other_variant {
    render_other_variant_doc(output)?;
    writeln!(output, "    Other(String),")?;
  }
  writeln!(output, "}}")?;
  writeln!(output)?;

  writeln!(output, "impl {} {{", name)?;
  writeln!(output, "    /// The string this value is represented by.")?;
  writeln!(output, "    pub fn as_str(&self) -> &str {{")?;
  writeln!(output, "        match self {{")?;
  for variant in variants {
    let text = variant.rename.as_deref().unwrap_or(&variant.name);
    writeln!(output, "            Self::{} => {:?},", variant.name, text)?;
  }
  if opts.other_variant {
    writeln!(output, "            Self::Other(v) => v.as_str(),")?;
  }
  writeln!(output, "        }}")?;
  writeln!(output, "    }}")?;
  writeln!(output, "}}")?;
  writeln!(output)?;

  writeln!(output, "impl serde::Serialize for {} {{", name)?;
  writeln!(
    output,
    "    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {{"
  )?;
  writeln!(output, "        s.serialize_str(self.as_str())")?;
  writeln!(output, "    }}")?;
  writeln!(output, "}}")?;
  writeln!(output)?;

  writeln!(output, "impl<'de> serde::Deserialize<'de> for {} {{", name)?;
  writeln!(
    output,
    "    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {{"
  )?;
  writeln!(
    output,
    "        let s = <String as serde::Deserialize>::deserialize(d)?;"
  )?;
  writeln!(output, "        Ok(match s.as_str() {{")?;
  for variant in variants {
    let text = variant.rename.as_deref().unwrap_or(&variant.name);
    writeln!(output, "            {:?} => Self::{},", text, variant.name)?;
  }
  if opts.other_variant {
    writeln!(output, "            _ => Self::Other(s),")?;
  } else {
    let expected = variants
      .iter()
      .map(|v| v.rename.as_deref().unwrap_or(&v.name))
      .collect::<Vec<_>>()
      .join(", ");
    writeln!(output, "            other => {{")?;
    writeln!(
      output,
      "                return Err(serde::de::Error::custom(format!("
    )?;
    writeln!(
      output,
      "                    \"unknown {} {{:?}}, expected one of: {}\", other",
      name, expected
    )?;
    writeln!(output, "                )));")?;
    writeln!(output, "            }}")?;
  }
  writeln!(output, "        }})")?;
  writeln!(output, "    }}")?;
  writeln!(output, "}}")?;
  Ok(())
}

/// Documentation for the generated `Other` catch-all variant.
fn render_other_variant_doc(output: &mut String) -> Result<(), CodegenError> {
  writeln!(
    output,
    "    /// A value not present in the CDDL definition."
  )?;
  writeln!(output, "    ///")?;
  writeln!(
    output,
    "    /// Lets a value added to the schema later deserialize instead of"
  )?;
  writeln!(output, "    /// failing.")?;
  Ok(())
}

pub(crate) fn to_pascal_case(s: &str) -> String {
  let mut result = String::with_capacity(s.len());
  for segment in s
    .split(|c: char| !c.is_alphanumeric())
    .filter(|segment| !segment.is_empty())
  {
    let chars: Vec<_> = segment.chars().collect();
    for (i, &c) in chars.iter().enumerate() {
      let word_start = i == 0
        || (c.is_uppercase()
          && (chars[i - 1].is_lowercase()
            || chars[i - 1].is_numeric()
            || (chars[i - 1].is_uppercase()
              && chars.get(i + 1).is_some_and(|next| next.is_lowercase()))));
      if word_start {
        result.extend(c.to_uppercase());
      } else {
        result.extend(c.to_lowercase());
      }
    }
  }
  if result.is_empty() {
    return "Unknown".to_string();
  }
  result
}

fn to_snake_case(s: &str) -> String {
  let mut result = String::with_capacity(s.len() + 4);
  let mut prev_was_upper = false;
  let mut prev_was_separator = false;
  for (i, c) in s.chars().enumerate() {
    if c.is_uppercase() {
      if i > 0 && !prev_was_upper && !prev_was_separator {
        result.push('_');
      }
      result.push(c.to_lowercase().next().unwrap());
      prev_was_upper = true;
      prev_was_separator = false;
    } else if c.is_lowercase() || c.is_ascii_digit() {
      result.push(c);
      prev_was_upper = false;
      prev_was_separator = false;
    } else {
      if !result.is_empty() && !result.ends_with('_') {
        result.push('_');
      }
      prev_was_separator = true;
      prev_was_upper = false;
    }
  }
  while result.ends_with('_') {
    result.pop();
  }
  if result.is_empty() {
    return "value".to_string();
  }
  if result.chars().next().unwrap().is_ascii_digit() {
    result.insert(0, '_');
  }
  if is_rust_keyword(&result) {
    result.push('_');
  }
  result
}

fn is_rust_keyword(s: &str) -> bool {
  matches!(
    s,
    "as"
      | "async"
      | "await"
      | "break"
      | "const"
      | "continue"
      | "crate"
      | "dyn"
      | "else"
      | "enum"
      | "extern"
      | "false"
      | "fn"
      | "for"
      | "if"
      | "impl"
      | "in"
      | "let"
      | "loop"
      | "match"
      | "mod"
      | "move"
      | "mut"
      | "pub"
      | "ref"
      | "return"
      | "self"
      | "Self"
      | "static"
      | "struct"
      | "super"
      | "trait"
      | "true"
      | "type"
      | "unsafe"
      | "use"
      | "where"
      | "while"
      | "yield"
      | "box"
  )
}

#[cfg(test)]
mod tests {
  use super::*;
  use cddl::parser::cddl_from_str;

  #[test]
  fn helper_closure_includes_root_group_enum_payloads_but_not_external_types() {
    let cddl = cddl_from_str("item = { a: int // b: int }\nouter = item / tstr", true).unwrap();
    let defs = collect_type_defs(
      &cddl,
      &CommentMap::default(),
      &CodegenOptions::default(),
      None,
    )
    .unwrap();
    let (root, variants) = defs
      .iter()
      .find_map(|def| match def {
        RustTypeDef::Enum {
          name,
          variants,
          group_choice: true,
          ..
        } => Some((name, variants)),
        _ => None,
      })
      .unwrap();
    let helpers = included_group_helpers(&defs, root);
    for payload in variants
      .iter()
      .filter_map(|variant| variant.inner_type.as_ref())
    {
      assert!(helpers
        .iter()
        .any(|def| matches!(def, RustTypeDef::Struct {name, ..} if name == payload)));
    }
    assert!(included_group_helpers(&defs, "Outer").is_empty());
  }

  #[test]
  fn deduplication_merges_docs_and_preserves_distinct_payloads() {
    let first = RustEnumVariant {
      name: "Value".into(),
      inner_type: Some("String".into()),
      doc: vec!["First alternative".into()],
      ..Default::default()
    };
    let mut duplicate = first.clone();
    duplicate.doc = vec!["Second alternative".into()];
    let mut distinct = first.clone();
    distinct.inner_type = Some("u64".into());
    let unique = unique_enum_variants(&[first.clone(), distinct, duplicate]);
    assert_eq!(unique.len(), 2);
    assert_eq!(unique[0].name, first.name);
    assert_eq!(
      unique[0].doc,
      ["First alternative", "", "Second alternative"]
    );
    assert_eq!(unique[1].name, "Value2");
    assert_eq!(unique[1].inner_type.as_deref(), Some("u64"));
  }

  #[test]
  fn fundamental_aliases_are_opt_in_and_preserve_builtin_representations() {
    let defaults = CodegenOptions::default();
    let enabled = CodegenOptions {
      fundamental_aliases: true,
      ..defaults.clone()
    };
    let names: std::collections::BTreeSet<_> = FUNDAMENTAL_TYPES
      .iter()
      .map(|(name, target)| {
        assert_eq!(cddl_ident_to_rust_type(name, &defaults), *target);
        let alias = cddl_ident_to_rust_type(name, &enabled);
        assert_eq!(alias, to_pascal_case(name));
        alias
      })
      .collect();
    assert_eq!(names.len(), FUNDAMENTAL_TYPES.len());
    let input = "created = tdate\nrecord = { when: created, hash: bstr }";
    let cddl = cddl_from_str(input, true).unwrap();
    let original = generate_all_types(&cddl, input, &defaults).unwrap();
    assert_eq!(
      original,
      generate_all_types(
        &cddl,
        input,
        &CodegenOptions {
          fundamental_aliases: false,
          ..defaults
        }
      )
      .unwrap()
    );
    assert!(original.contains("pub type Created = String;"));
    assert!(original.contains("pub hash: Vec<u8>,"));
    assert!(!original.contains("pub type Bstr"));
    let generated = generate_all_types(&cddl, input, &enabled).unwrap();
    assert!(generated.contains("pub type Created = Tdate;"));
    assert!(generated.contains("pub hash: Bstr,"));
    assert!(generated.contains("pub type Bstr = Vec<u8>;"));
    assert!(generated.contains("pub type Tdate = String;"));
    assert!(!generated.contains("pub type Any"));
    assert!(!generated.contains("pub type Tstr"));
    assert!(generated.find("pub type Bstr").unwrap() < generated.find("pub type Tdate").unwrap());
    assert_eq!(
      generated,
      generate_all_types(&cddl, input, &enabled).unwrap()
    );
  }

  #[test]
  fn fundamental_alias_collisions_produce_a_diagnostic() {
    let input = "Bstr = uint\nrecord = { hash: bstr }";
    let cddl = cddl_from_str(input, true).unwrap();
    assert!(generate_all_types(&cddl, input, &CodegenOptions::default()).is_ok());
    let error = generate_all_types(
      &cddl,
      input,
      &CodegenOptions {
        fundamental_aliases: true,
        ..CodegenOptions::default()
      },
    )
    .unwrap_err();
    assert!(error
      .to_string()
      .contains("conflicts with a fundamental alias"));
  }

  #[test]
  fn every_supported_fundamental_name_can_be_generated() {
    let opts = CodegenOptions {
      fundamental_aliases: true,
      ..CodegenOptions::default()
    };
    for (ident, target) in FUNDAMENTAL_TYPES {
      let input = format!("record = {{ field: {} }}", ident);
      let cddl = cddl_from_str(&input, true).unwrap();
      let generated = generate_all_types(&cddl, &input, &opts).unwrap();
      assert!(
        generated.contains(&format!("pub type {} = {};", to_pascal_case(ident), target)),
        "missing alias for {ident}: {generated}"
      );
    }
  }

  #[test]
  fn custom_types_cannot_be_silently_replaced_by_fundamental_aliases() {
    let input = "record = { hash: uint }";
    let cddl = cddl_from_str(input, true).unwrap();
    let mut opts = CodegenOptions {
      fundamental_aliases: true,
      ..CodegenOptions::default()
    };
    opts
      .substitutions
      .insert("record.hash".into(), "Bstr".into());
    let error = generate_all_types(&cddl, input, &opts).unwrap_err();
    assert!(error.to_string().contains("use a qualified path"));
    for target in ["crate::Bstr", "crate::r#Bstr", "other::r#Bstr::Item"] {
      opts
        .substitutions
        .insert("record.hash".into(), target.into());
      let generated = generate_all_types(&cddl, input, &opts).unwrap();
      assert!(generated.contains(&format!("pub hash: {target},")));
      assert!(!generated.contains("pub type Bstr"));
    }
  }

  #[test]
  fn fundamental_substitution_keys_are_rejected_only_when_opted_in() {
    let input = "record = { when: tdate }";
    let cddl = cddl_from_str(input, true).unwrap();
    let mut opts = CodegenOptions::default();
    opts.substitutions.insert("tdate".into(), "u64".into());
    assert_eq!(
      generate_all_types(&cddl, input, &opts).unwrap(),
      generate_all_types(&cddl, input, &CodegenOptions::default()).unwrap()
    );
    opts.fundamental_aliases = true;
    assert!(matches!(
      generate_all_types(&cddl, input, &opts),
      Err(CodegenError::ConfigurationError(_))
    ));
    opts.substitutions.clear();
    opts
      .substitutions
      .insert("record.when".into(), "u64".into());
    let generated = generate_all_types(&cddl, input, &opts).unwrap();
    assert!(generated.contains("pub when: u64,"));
    assert!(!generated.contains("ciborium"));
  }

  #[test]
  fn fundamental_alias_paths_require_qualified_roots() {
    let input = "record = { hash: uint, raw: bstr }";
    let cddl = cddl_from_str(input, true).unwrap();
    let mut opts = CodegenOptions {
      fundamental_aliases: true,
      ..CodegenOptions::default()
    };
    for target in [
      "Bstr::Item",
      "Vec<Bstr::Item>",
      "r#Bstr::Item",
      "self::Bstr::Item",
    ] {
      opts
        .substitutions
        .insert("record.hash".into(), target.into());
      assert!(
        matches!(
          generate_all_types(&cddl, input, &opts),
          Err(CodegenError::ConfigurationError(_))
        ),
        "unqualified reserved root accepted: {target}"
      );
    }
    for target in [
      "crate::Bstr::Item",
      "self::other::Bstr::Item",
      "super::Bstr::Item",
      "::Bstr::Item",
      "other::Bstr::Item",
      "other::r#Bstr::Item",
    ] {
      opts
        .substitutions
        .insert("record.hash".into(), target.into());
      let generated = generate_all_types(&cddl, input, &opts).unwrap();
      assert!(generated.contains(&format!("pub hash: {target},")));
    }
    opts
      .substitutions
      .insert("record.hash".into(), "self::Bstr::Item".into());
    let generated = generate_single_type(&cddl, "Record", None, input, &opts).unwrap();
    assert!(generated.contains("pub hash: self::Bstr::Item,"));
  }

  #[test]
  fn whole_file_aliases_cannot_refer_to_self_qualified_reserved_names() {
    let input = "record = { value: any }";
    let cddl = cddl_from_str(input, true).unwrap();
    for target in [
      "self::Any",
      "self::r#Any",
      "Vec<self::Any>",
      "self::Any::Item",
    ] {
      let opts = CodegenOptions {
        fundamental_aliases: true,
        any_type: Some(target.into()),
        ..CodegenOptions::default()
      };
      assert!(
        matches!(
          generate_all_types(&cddl, input, &opts),
          Err(CodegenError::ConfigurationError(_))
        ),
        "self-qualified reserved target accepted: {target}"
      );
    }
  }

  #[test]
  fn omitted_source_rules_still_reserve_their_names() {
    let input = "Bstr = #\nrecord = { value: Bstr }";
    let cddl = cddl_from_str(input, true).unwrap();
    let opts = CodegenOptions {
      fundamental_aliases: true,
      ..CodegenOptions::default()
    };
    assert!(matches!(
      generate_all_types(&cddl, input, &opts),
      Err(CodegenError::ConfigurationError(_))
    ));
    assert!(matches!(
      generate_single_type(&cddl, "Record", None, input, &opts),
      Err(CodegenError::ConfigurationError(_))
    ));
  }

  fn gen(input: &str) -> String {
    let cddl = cddl_from_str(input, true).unwrap();
    generate_all_types(&cddl, input, &CodegenOptions::default()).unwrap()
  }

  #[test]
  fn alias_cycles_report_an_error() {
    let input = "first = second\nsecond = first";
    let cddl = cddl_from_str(input, true).unwrap();
    let error = generate_all_types(&cddl, input, &CodegenOptions::default()).unwrap_err();
    assert!(error.to_string().contains("cyclic type alias"));
  }

  #[test]
  fn single_type_checks_only_reachable_alias_cycles() {
    let input = "first = [* second]\nsecond = first\nrecord = { n: uint }\nbroken = { n: first }";
    let cddl = cddl_from_str(input, true).unwrap();
    let opts = CodegenOptions::default();
    assert!(generate_single_type(&cddl, "Record", None, input, &opts).is_ok());
    assert!(matches!(
      generate_single_type(&cddl, "Broken", None, input, &opts),
      Err(CodegenError::AliasCycle(_))
    ));
    assert!(matches!(
      generate_all_types(&cddl, input, &opts),
      Err(CodegenError::AliasCycle(_))
    ));
  }

  #[test]
  fn alias_substitutions_do_not_retain_tags() {
    let input = "created = tdate\nrecord = { when: created }";
    let cddl = cddl_from_str(input, true).unwrap();
    for key in ["created", "record.when"] {
      let opts = CodegenOptions {
        substitutions: [(key.into(), "String".into())].into(),
        ..Default::default()
      };
      let output = generate_all_types(&cddl, input, &opts).unwrap();
      assert!(!output.contains("serde(with"));
      assert!(output.contains("pub when: String,"));
    }
  }

  #[test]
  fn test_to_pascal_case() {
    assert_eq!(to_pascal_case("my-type"), "MyType");
    assert_eq!(to_pascal_case("my_type"), "MyType");
    assert_eq!(to_pascal_case("person"), "Person");
    assert_eq!(to_pascal_case("http-request"), "HttpRequest");
    assert_eq!(to_pascal_case("EXCLUSION_RANGE-map"), "ExclusionRangeMap");
    assert_eq!(to_pascal_case("hashedURI-map"), "HashedUriMap");
    assert_eq!(to_pascal_case("x509Certificate"), "X509Certificate");
    assert_eq!(to_pascal_case("SHA256-digest"), "Sha256Digest");
  }

  #[test]
  fn test_to_snake_case() {
    assert_eq!(to_snake_case("myType"), "my_type");
    assert_eq!(to_snake_case("my-type"), "my_type");
    assert_eq!(to_snake_case("type"), "type_");
    assert_eq!(to_snake_case("self"), "self_");
    assert_eq!(to_snake_case("dc:format"), "dc_format");
    assert_eq!(to_snake_case("informational_URI"), "informational_uri");
  }

  #[test]
  fn test_pascal_to_cddl_name() {
    assert_eq!(pascal_to_cddl_name("Person"), "person");
    assert_eq!(pascal_to_cddl_name("MyType"), "my-type");
    assert_eq!(pascal_to_cddl_name("HttpRequest"), "http-request");
  }

  #[test]
  fn test_simple_struct() {
    let result = gen(
      r#"
      person = {
        name: tstr,
        age: uint,
      }
    "#,
    );
    assert!(result.contains("pub struct Person"));
    assert!(result.contains("pub name: String,"));
    assert!(result.contains("pub age: u64,"));
  }

  #[test]
  fn test_optional_fields() {
    let result = gen(
      r#"
      person = {
        name: tstr,
        ? nickname: tstr,
      }
    "#,
    );
    assert!(result.contains("pub nickname: Option<String>,"));
    assert!(result.contains("skip_serializing_if"));
  }

  #[test]
  fn test_integer_literal_map_keys_are_optional_fields() {
    let result = gen("h = { ? 1 => int, ? 4 => bstr, }");
    assert!(result.contains("pub n1: Option<i64>,"));
    assert!(result.contains("pub n4: Option<Vec<u8>>,"));
    assert!(result.contains("__CddlLiteralKey0"));
    assert!(result.contains("__CddlLiteralKey1"));
    assert!(!result.contains("HashMap"));
  }

  #[test]
  fn test_type_choices_enum() {
    let result = gen(r#"value = int / tstr / bool"#);
    assert!(result.contains("pub enum Value"));
    assert!(result.contains("Int(i64)"));
    assert!(result.contains("Tstr(String)"));
  }

  #[test]
  fn test_enum_map_keys_derive_equality_and_hash() {
    let result = gen("label = int / tstr\nm = { * label => any, }");
    assert!(result.contains("serde::Serialize, PartialEq, Eq, Hash)]"));
    assert!(result.contains("std::collections::HashMap<Label, serde_json::Value>"));
    assert!(result.contains("#[serde(untagged)]"));

    let literals = gen(r#"label = "a" / "b""#);
    assert!(literals.contains("#[derive(Clone, Debug, PartialEq, Eq, Hash)]"));
    let mixed = gen(r#"label = "a" / int"#);
    assert!(mixed.contains("#[derive(Clone, Debug, PartialEq, Eq, Hash)]"));
  }

  #[test]
  fn test_enum_key_derives_do_not_require_non_hashable_payloads() {
    for source in [
      "value = float / tstr",
      "value = any / int",
      "value = record / int\nrecord = { name: tstr }",
      r#"value = "a" / float"#,
    ] {
      let result = gen(source);
      assert!(!result.contains("PartialEq, Eq, Hash"));
    }

    let options = CodegenOptions {
      substitutions: [("integer-label".into(), "custom::Integer".into())].into(),
      ..Default::default()
    };
    let result = generate_rust_code_with_options(
      "integer-label = int\nvalue = integer-label / tstr",
      &options,
    )
    .unwrap();
    assert!(result.contains("custom::Integer"));
    assert!(!result.contains("PartialEq, Eq, Hash"));
  }

  /// An enum of string literals is a closed set of strings on the wire.
  ///
  /// serde's untagged representation cannot express that -- it deserializes a
  /// unit variant from `null` only -- so these enums get hand-written impls
  /// that read and write a bare string.
  #[test]
  fn test_string_literal_choices_serialize_as_strings() {
    let result = gen(r#"action = "created" / "updated" / "deleted""#);
    assert!(result.contains("pub enum Action"));
    assert!(result.contains("Created,"));
    assert!(result.contains("Updated,"));
    assert!(result.contains("Deleted,"));

    assert!(!result.contains("#[serde(untagged)]"));
    assert!(result.contains("impl serde::Serialize for Action"));
    assert!(result.contains("impl<'de> serde::Deserialize<'de> for Action"));
    assert!(result.contains("Self::Created => \"created\","));
    assert!(result.contains("\"created\" => Self::Created,"));
  }

  /// A choice that mixes string literals with other types decodes the
  /// literals from strings only, so a map like `{"created": null}` still
  /// reaches a typed alternative instead of the literal variant.
  #[test]
  fn test_mixed_choices_decode_literals_from_strings() {
    let result = gen(r#"action = "created" / int"#);
    assert!(result.contains("\"created\" => Self::Created,"));
    assert!(result.contains("Self::Created => s.serialize_str(\"created\"),"));
    assert!(!result.contains("#[serde(rename = \"created\")]"));
  }

  #[test]
  fn test_non_exhaustive_option() {
    let cddl = cddl_from_str(r#"person = { name: tstr }"#, true).unwrap();
    let opts = CodegenOptions {
      non_exhaustive: true,
      ..Default::default()
    };
    let result = generate_all_types(&cddl, r#"person = { name: tstr }"#, &opts).unwrap();
    assert!(result.contains("#[non_exhaustive]"));
    assert!(result.contains("pub struct Person"));
  }

  #[test]
  fn test_any_type_option() {
    let src = r#"claim = { payload: any }"#;
    let cddl = cddl_from_str(src, true).unwrap();
    let opts = CodegenOptions {
      any_type: Some("ciborium::Value".to_string()),
      ..Default::default()
    };
    let result = generate_all_types(&cddl, src, &opts).unwrap();
    assert!(result.contains("ciborium::Value"));
    assert!(!result.contains("serde_json::Value"));
  }

  /// A rule-level substitution replaces references to the rule and drops its
  /// own definition.
  #[test]
  fn test_rule_substitution() {
    let src = r#"
      label = tstr
      claim = { name: label }
    "#;
    let cddl = cddl_from_str(src, true).unwrap();
    let mut substitutions = BTreeMap::new();
    substitutions.insert("label".to_string(), "crate::Label".to_string());
    let opts = CodegenOptions {
      substitutions,
      ..Default::default()
    };
    let result = generate_all_types(&cddl, src, &opts).unwrap();
    assert!(result.contains("pub name: crate::Label"));
    assert!(!result.contains("pub type Label"));
  }

  /// A field-level substitution names the rule and the field, and leaves other
  /// fields of the same type alone.
  #[test]
  fn test_field_substitution() {
    let src = r#"claim = { a: tstr, b: tstr }"#;
    let cddl = cddl_from_str(src, true).unwrap();
    let mut substitutions = BTreeMap::new();
    substitutions.insert("claim.a".to_string(), "crate::Special".to_string());
    let opts = CodegenOptions {
      substitutions,
      ..Default::default()
    };
    let result = generate_all_types(&cddl, src, &opts).unwrap();
    assert!(result.contains("pub a: crate::Special"));
    assert!(result.contains("pub b: String"));
  }

  /// Substitution matches whole identifiers, so a rule named `Label` does not
  /// also rewrite `LabelSet`.
  #[test]
  fn test_substitution_matches_whole_identifiers() {
    let src = r#"
      label = tstr
      label-set = [* label]
      claim = { a: label, b: label-set }
    "#;
    let cddl = cddl_from_str(src, true).unwrap();
    let mut substitutions = BTreeMap::new();
    substitutions.insert("label".to_string(), "crate::Label".to_string());
    let opts = CodegenOptions {
      substitutions,
      ..Default::default()
    };
    let result = generate_all_types(&cddl, src, &opts).unwrap();
    assert!(result.contains("pub a: crate::Label"));
    assert!(result.contains("pub b: LabelSet"));
    assert!(result.contains("Vec<crate::Label>"));
  }

  #[test]
  fn test_other_variant_option() {
    let src = r#"action = "created" / "updated""#;
    let cddl = cddl_from_str(src, true).unwrap();
    let opts = CodegenOptions {
      other_variant: true,
      ..Default::default()
    };
    let result = generate_all_types(&cddl, src, &opts).unwrap();
    assert!(result.contains("Other(String),"));
    assert!(result.contains("_ => Self::Other(s),"));
  }

  #[test]
  fn test_type_alias() {
    let result = gen(r#"name = tstr"#);
    assert!(result.contains("pub type Name = String;"));
  }

  #[test]
  fn test_socket_plug_alternates_merge_into_enum() {
    let result = gen(
      r#"
      $foo /= int
      $foo /= tstr
    "#,
    );
    // The socket/plug alternates should be merged into a single enum instead
    // of producing duplicate `pub type Foo = ...;` definitions.
    assert_eq!(result.matches("pub enum Foo").count(), 1);
    assert!(!result.contains("pub type Foo"));
    assert!(result.contains("#[serde(untagged)]"));
    assert!(result.contains("Int(i64)"));
    assert!(result.contains("Tstr(String)"));
  }

  #[test]
  fn test_single_type_generation() {
    let cddl = cddl_from_str(
      r#"
      address = { street: tstr, city: tstr }
      person = { name: tstr, home: address }
    "#,
      true,
    )
    .unwrap();
    let result = generate_single_type(
      &cddl,
      "Person",
      None,
      r#"
      address = { street: tstr, city: tstr }
      person = { name: tstr, home: address }
    "#,
      &CodegenOptions::default(),
    )
    .unwrap();
    assert!(result.contains("pub struct Person"));
    assert!(!result.contains("pub struct Address"));
  }

  #[test]
  fn test_single_type_with_output_name_override() {
    let cddl = cddl_from_str(
      r#"
      address = { street: tstr, city: tstr }
    "#,
      true,
    )
    .unwrap();
    let result = generate_single_type(
      &cddl,
      "Address",
      Some("Addr"),
      r#"
      address = { street: tstr, city: tstr }
    "#,
      &CodegenOptions::default(),
    )
    .unwrap();
    assert!(result.contains("pub struct Addr"));
    assert!(!result.contains("pub struct Address"));
  }

  #[test]
  fn test_hyphenated_names_serde_rename() {
    let result = gen(
      r#"
      my-record = {
        first-name: tstr,
      }
    "#,
    );
    assert!(result.contains("#[serde(rename = \"first-name\")]"));
    assert!(result.contains("pub first_name: String,"));
  }

  #[test]
  fn test_nullable_type() {
    let result = gen(
      r#"
      record = {
        value: tstr / null,
      }
    "#,
    );
    assert!(result.contains("pub value: Option<String>,"));
  }

  #[test]
  fn test_keyword_escaping() {
    let result = gen(
      r#"
      my-record = {
        type: tstr,
      }
    "#,
    );
    assert!(result.contains("pub type_: String,"));
    assert!(result.contains("#[serde(rename = \"type\")]"));
  }

  #[test]
  fn test_symbolic_field_name_sanitization() {
    let result = gen(
      r#"
      record = {
        "dc:format": tstr,
      }
    "#,
    );
    assert!(result.contains("pub dc_format: String,"));
    assert!(result.contains("#[serde(rename = \"dc:format\")]"));
  }

  #[test]
  fn test_upper_snake_field_name_sanitization() {
    let result = gen(
      r#"
      record = {
        "informational_URI": tstr,
      }
    "#,
    );
    assert!(result.contains("pub informational_uri: String,"));
    assert!(result.contains("#[serde(rename = \"informational_URI\")]"));
  }

  #[test]
  fn test_upper_snake_rule_name_to_pascal() {
    let result = gen(
      r#"
      EXCLUSION_RANGE-map = {
        start: uint,
        end: uint,
      }
    "#,
    );
    assert!(result.contains("pub struct ExclusionRangeMap"));
  }

  #[test]
  fn test_leading_comment_becomes_struct_doc() {
    let result = gen(
      r#"; A person record.
person = {
  name: tstr,
}
"#,
    );
    assert!(result.contains("/// A person record."));
    // The doc comment precedes the derive attribute and struct.
    let doc_idx = result.find("/// A person record.").unwrap();
    let struct_idx = result.find("pub struct Person").unwrap();
    assert!(doc_idx < struct_idx);
  }

  #[test]
  fn test_multiline_leading_comments_preserved() {
    let result = gen(
      r#"; First line.
; Second line.
person = {
  name: tstr,
}
"#,
    );
    assert!(result.contains("/// First line."));
    assert!(result.contains("/// Second line."));
  }

  #[test]
  fn test_field_leading_and_trailing_comments() {
    let result = gen(
      r#"person = {
  ; The person's name.
  name: tstr,
  age: uint, ; Age in years.
}
"#,
    );
    assert!(result.contains("/// The person's name."));
    assert!(result.contains("/// Age in years."));
  }

  #[test]
  fn test_nested_struct_field_comments_from_ast() {
    // Comments nested inside CDDL structures are preserved via the AST, not by
    // scanning raw source lines.
    let result = gen(
      r#"person = {
  ; Mailing address.
  address: address,
}

address = {
  ; Street line.
  street: tstr,
  city: tstr, ; City name.
}
"#,
    );
    assert!(result.contains("/// Mailing address."));
    assert!(result.contains("/// Street line."));
    assert!(result.contains("/// City name."));
  }

  #[test]
  fn test_type_alias_doc_comment() {
    let result = gen(
      r#"; A numeric score.
score = uint
"#,
    );
    assert!(result.contains("/// A numeric score."));
    let doc_idx = result.find("/// A numeric score.").unwrap();
    let alias_idx = result.find("pub type Score").unwrap();
    assert!(doc_idx < alias_idx);
  }

  #[test]
  fn test_enum_doc_comment() {
    let result = gen(
      r#"; Status of an entity.
status = "active" / "inactive"
"#,
    );
    assert!(result.contains("/// Status of an entity."));
    let doc_idx = result.find("/// Status of an entity.").unwrap();
    let enum_idx = result.find("pub enum Status").unwrap();
    assert!(doc_idx < enum_idx);
  }

  #[test]
  fn test_semicolon_in_string_not_treated_as_comment() {
    let result = gen(
      r#"record = {
  sep: "a;b",
}
"#,
    );
    // No spurious doc comment should be generated from the ';' inside the string.
    assert!(!result.contains("///"));
    assert!(result.contains("pub sep: String,"));
  }

  #[test]
  fn test_trailing_rule_comment_becomes_doc() {
    let result = gen(
      r#"score = uint ; The score value.
"#,
    );
    assert!(result.contains("/// The score value."));
  }

  #[test]
  fn test_mutually_recursive_structs_are_boxed_deterministically() {
    let result = gen(
      r#"
      node = {
        ? "name": tstr,
        ? "child": child,
      }

      child = {
        ? "value": int,
        ? "parent": node,
      }
    "#,
    );
    assert!(result.contains("pub child: Option<Box<Child>>,"));
    assert!(result.contains("pub parent: Option<Node>,"));
  }

  #[test]
  fn test_self_recursive_struct_is_boxed() {
    let result = gen(
      r#"
      node = {
        ? "child": node,
      }
    "#,
    );
    assert!(result.contains("pub child: Option<Box<Node>>,"));
  }
}
