# cddl-codegen-rust

`cddl-codegen-rust` generates Rust source code from CDDL definitions. It is the
regular-library counterpart to the `cddl-derive` procedural macros and uses the
same generation engine and options.

Add `cddl-codegen-rust = "0.1"` to `[dependencies]` for an application, or to
`[build-dependencies]` for a build script.

```rust
use cddl_codegen_rust::{generate_rust_code, CodegenError};

fn generate(schema: &str) -> Result<String, CodegenError> {
  generate_rust_code(schema)
}
```

Customize output with `CodegenOptions`:

```rust
use cddl_codegen_rust::{generate_rust_code_with_options, CodegenOptions};

let mut options = CodegenOptions::default();
options.non_exhaustive = true;
options.other_variant = true;

let generated = generate_rust_code_with_options(
  r#"person = { name: tstr, ? email: tstr }"#,
  &options,
)?;
# Ok::<(), cddl_codegen_rust::CodegenError>(())
```

All five macro options are available on `CodegenOptions`: `any_type`,
`non_exhaustive`, `other_variant`, `fundamental_aliases`, and `substitutions`.
Create it with `Default::default()` and set the fields you need.
`generate_rust_code_for_rule(source, rule_name, output_name, options)` generates
one rule using its CDDL name (for example, `"person-record"`), with an optional
Rust output name. Referenced user-defined types must be generated separately.

## Transforming or combining schemas

Use the re-exported `cddl_codegen_rust::cddl` parser and AST, then pass the AST to
`generate_rust_code_from_ast`. This ensures the AST matches the engine's
dependency version without adding a separate `cddl` dependency. No procedural
macros or `CARGO_MANIFEST_DIR` are needed by the library.

For example, a tool can combine compatible, non-overlapping fields from two
versions of a map rule before generating Rust:

```rust
use cddl_codegen_rust::cddl::ast::{Rule, Type2};
use cddl_codegen_rust::cddl::pest_bridge::cddl_from_pest_str;
use cddl_codegen_rust::{generate_rust_code_from_ast, CodegenOptions};

let mut first = cddl_from_pest_str(
  "person = {\n; Display name\nname: tstr\n}",
)?;
let second = cddl_from_pest_str(
  "person = {\n; Contact address\n? email: tstr\n}",
)?;

if let (Rule::Type { rule: first_rule, .. }, Rule::Type { rule: second_rule, .. }) =
  (&mut first.rules[0], &second.rules[0])
{
  if let (Type2::Map { group: first_map, .. }, Type2::Map { group: second_map, .. }) =
    (&mut first_rule.value.type_choices[0].type1.type2,
     &second_rule.value.type_choices[0].type1.type2)
  {
    first_map.group_choices[0].group_entries.extend(
      second_map.group_choices[0].group_entries.iter().cloned(),
    );
  }
}

// The nodes now come from different sources: use AST comments only.
let rust = generate_rust_code_from_ast(&first, "", &CodegenOptions::default())?;
assert_eq!(rust.matches("pub struct Person").count(), 1);
assert!(rust.contains("pub name: String,"));
assert!(rust.contains("pub email: Option<String>,"));
assert!(rust.contains("/// Display name"));
assert!(rust.contains("/// Contact address"));
# Ok::<(), Box<dyn std::error::Error>>(())
```

This is an AST transformation example, **not an automatic schema-version
merger**. The caller must decide how to resolve duplicate fields, differing
types, optionality, rule references, and conflicting definitions. Retain the
input strings for as long as the borrowed ASTs are used.

For an unchanged single-document AST, supply the original source to preserve
fallback documentation based on line spans. For an AST assembled from multiple
documents, supply `""` to retain AST-attached comments without incorrectly
borrowing documentation from another document's line numbers.

To work on Rust types instead of the CDDL AST, call `lower_rust_types_from_ast`,
inspect or edit the returned `Vec<RustTypeDef>`, then pass it to
`render_rust_types` with the same options. For example, inspect struct fields
and their types to generate builders for `non_exhaustive` structs. If you edit
the Rust definitions, you are responsible for keeping type references and
wire-encoding metadata consistent.

## Build scripts and generated dependencies

A build script can read a schema, call `generate_rust_code`, and write the
result to `OUT_DIR` for `include!`. It is responsible for file I/O and emitting
`cargo:rerun-if-changed` for each input. See the repository's standalone
`cddl-derive/tests/consumer` fixture for a compiled example.

The crate compiling the **generated Rust** needs `serde` with its `derive`
feature in `[dependencies]`. Depending on the schema, it also needs
`serde_with` with `macros` for byte strings and container encoding adapters,
`ciborium` for CBOR tags, wire-preserving choices, and integer-keyed optional
groups or group choices, and `serde_json` for the default `any` representation.
Epoch timestamps and wire-preserving choices also need
`cddl = { version = "0.11.0", default-features = false, features = ["codegen-runtime"] }`
to share `cddl::codegen::Epoch` and the decoding budget across generated types.
When testing against the workspace before release, use a path dependency on
its `cddl` crate instead. Regenerate existing output and keep the runtime
dependency available as `cddl` in `[dependencies]`, even if the application
only uses JSON. Custom type paths must resolve in the generated code's module.

If the same native build uses the generator as a build dependency and the
minimal runtime as a regular dependency, pass the native triple to Cargo:
`cargo build --target "$(rustc -vV | sed -n 's/^host: //p')"`. This puts the
host and runtime `cddl` libraries in different output directories. Cross
builds already separate them by passing their target.

Optional map fields without a field-level CBOR tag distinguish an absent key
from a present `null`. A present value is decoded against the field's CDDL type.

The library preserves the macros' existing mappings and limitations; it does
not enforce all CDDL constraints or validate that custom Rust type strings
compile. Use the `cddl` validators for data validation and compile the generated
code in its consumer.

`undefined` is a lossy compatibility mapping to Rust `()`. Serde has no
undefined value and ciborium's Serde serializer emits `null` (`0xf6`) for
unit, not CBOR undefined (`0xf7`). Ciborium also reads both values as unit,
so decoding and re-encoding CBOR undefined through a generated type cannot
pass validation against `undefined`. JSON has no equivalent. If the schema
requires undefined, use a lower-level CBOR encoder that writes simple value 23
(for example `ciborium-ll`) and validate the resulting bytes directly.

`time` uses a generated epoch-seconds enum (`Int(i128)`, `Uint(u64)`, or
`Float(f64)`) so fractional timestamps and integer wire values both survive a
round trip. Use `.into()` on an existing `i64` or `f64` to initialize a field.
Generated fields write CBOR tag 1. CBOR integers retain their full range.
JSON rejects integers outside `i64::MIN` through `u64::MAX` instead of rounding
them. It also rejects non-finite floats and floats that could be rounded integers.
For map keys, non-negative `Int` and `Uint` values compare equal. Floats
compare by their binary representation and remain distinct from integers.

Equivalent generated choice variants are emitted once, in first-occurrence
order, with documentation from every occurrence. Constraints such as `.regexp`
and `.size` do not create distinct Rust representations; decoding cannot
distinguish such alternatives without also validating their constraints.

Generated CBOR choices that buffer wire values share a decoding budget across
nested attempts in each generated helper module. A limit can reject deeply
nested or ambiguous inputs; successful fallback alternatives can still match.
Distinct payload types and string literals are retained; colliding Rust variant
names receive numeric suffixes.

String literals in mixed choices serialize as strings and take precedence over
typed alternatives on untagged strings. CBOR tags in type or group choices
are retained when testing branches; an explicitly tagged value selects an
alternative by its tag rather than being mistaken for a bare string or
number. When `any_type` is `ciborium::Value`, `any` also preserves tags that
don't match a more specific alternative. Recursive choices must consume a
container before recurring; same-input cycles are rejected during generation.
Anonymous map choices have generated struct payloads, including
their field encodings. Quoted text keys using `=>` become named
fields; typed keys become flattened `entries` maps. Such structs decode through
a generated map visitor that reads each value in place, so tagged values are
kept and entries are routed by key type. CBOR tags are preserved both on keys
themselves and inside composite keys.
Integer literal keys become fixed fields (`? 1 => int` becomes `n1: Option<i64>`);
their CBOR serialization preserves integer keys and the value's encoding.
Rust field-name collisions receive suffixes without renaming named wire keys;
suffixes do not collide with other declared field names.
Generated numeric-map helpers use private generic parameter names so schema
types such as `S`, `D` and `A` retain their meaning.
JSON object keys are strings, so integer-keyed wildcard entries round-trip
through CBOR only. Choice enums with only built-in integer, boolean, string,
byte-string, epoch or null payloads (including literal-only enums) derive `PartialEq`,
`Eq` and `Hash`, so they can be used as wildcard map keys. Generated aliases,
including scoped fundamental aliases, are resolved before selecting these derives.
They are not added for floats, arbitrary values, structs or opaque custom types.
An optional wildcard group (`? (* tstr => int)`) decodes to
`None` when no entry matched and `Some(map)` otherwise. Rule and variant names
normalize embedded acronyms, for example `hashedURI-map` becomes `HashedUriMap`.

Map group inclusions are expanded into the enclosing struct's fields, retaining
entry optionality. Optional multi-field groups with required members use a
flattened optional helper, preserving all-or-none membership rather than making
each member independently optional. A keyed value still stays nested. Group
choices (`//`) become flattened enums with one struct payload per alternative, rather than a
struct containing all alternatives. Payloads reject unknown keys so an
all-optional alternative cannot silently swallow another alternative's entries.
Each choice claims only its own keys before testing alternatives, allowing sibling,
nested and optional choices with disjoint routing keys to coexist. Overlapping
sibling routing keys require backtracking and return a configuration error,
rather than emitting a decoder that rejects valid data. Single-rule generation emits the helper
graph in an output-specific module so repeated invocations do not collide.
Field substitutions retain their containing-rule keys inside included, optional
and choice groups, including renamed single-rule output. Both normalized
`cose-key.1` and original `COSE_Key.1` prefixes are accepted for `COSE_Key`;
the normalized spelling takes precedence if both are supplied.
Rule substitutions use the same normalization during lookup and group expansion,
accepting both `Generic_Headers` and `generic-headers` for that rule.
Map-choice helper enums do not receive the string catch-all from `other_variant`.
Substituting an included group retains a flattened replacement instead of expanding
the original fields; optional inclusions retain their `Option` wrapper.
Recursive group inclusions return an error instead of expanding indefinitely.
Flattened choices and optional multi-field helpers may include integer literal
keys, which stay distinct from same-spelling text keys. Use CBOR for those
keys: JSON cannot encode a numeric object key. Combining flattened groups with
typed map entries returns a configuration error. Substituted groups cannot be
combined with integer literal keys or wire-preserving group choices and cannot
appear inside choice alternatives.

Explicit literal CBOR tags, such as `#6.37(bstr)`, are preserved on struct fields,
including through aliases and containers. The Rust field retains its inner type;
generated `serde_with` adapters apply the tag and inner byte-string encoding.
JSON retains the untagged inner value, and CBOR decoding also accepts untagged
input. A bare Rust type alias cannot apply an encoding when serialized outside a
generated field. Non-literal tag constraints are not enforced by code
generation and are rejected in type choices.
