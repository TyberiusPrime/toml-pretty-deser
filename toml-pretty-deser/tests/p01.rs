// Regression tests: #[tpd(with = "func")] where the adapter returns a validation error
// on Vec, Option<Vec>, IndexMap, and Option<IndexMap> fields.
//
// The bug: get_vec_with_adapter / get_map_with_adapter leave the outer TomlValue in
// state Ok even when inner elements failed.  can_concrete() therefore returns true,
// no errors are registered, and into_concrete() panics on
//   v.value.expect("… inner value missing after with adapter")
//
// Expected (after fix): tpd_from_toml returns Err(…) with a readable error message
// instead of panicking.

use indexmap::IndexMap;
use toml_pretty_deser::prelude::*;

fn reject(mut input: TomlValue<String>) -> TomlValue<String> {
    input.try_map(|s| {
        Err(ValidationFailure::new(
            format!("rejected value '{s}'"),
            Some("all values are rejected by this adapter".to_string()),
        ))
    })
}

// ── with + Vec<String> ────────────────────────────────────────────────────────

#[tpd(root, no_verify)]
#[derive(Debug)]
#[allow(dead_code)]
struct WithVec {
    #[tpd(with = "reject")]
    search: Vec<String>,
}

#[test]
fn with_vec_adapter_error_returns_err() {
    let toml = r#"search = ["hello", "world"]"#;
    let result = WithVec::tpd_from_toml(toml, FieldMatchMode::Exact, VecMode::Strict);
    assert!(
        result.is_err(),
        "expected Err when adapter rejects elements, got Ok"
    );
    let pretty = result.unwrap_err().pretty("test.toml");
    assert!(
        pretty.contains("rejected"),
        "error should mention rejected value, got:\n{pretty}"
    );
}

// ── with + Option<Vec<String>> ────────────────────────────────────────────────

#[tpd(root, no_verify)]
#[derive(Debug)]
#[allow(dead_code)]
struct WithOptionVecErr {
    #[tpd(with = "reject")]
    search: Option<Vec<String>>,
}

#[test]
fn with_option_vec_adapter_error_returns_err() {
    let toml = r#"search = ["hello", "world"]"#;
    let result =
        WithOptionVecErr::tpd_from_toml(toml, FieldMatchMode::Exact, VecMode::Strict);
    assert!(
        result.is_err(),
        "expected Err when adapter rejects elements (Option<Vec>), got Ok"
    );
    let pretty = result.unwrap_err().pretty("test.toml");
    assert!(
        pretty.contains("rejected"),
        "error should mention rejected value, got:\n{pretty}"
    );
}

// ── with + IndexMap<String, String> ──────────────────────────────────────────

#[tpd(root, no_verify)]
#[derive(Debug)]
#[allow(dead_code)]
struct WithMap {
    #[tpd(with = "reject")]
    items: IndexMap<String, String>,
}

#[test]
fn with_map_adapter_error_returns_err() {
    let toml = "[items]\na = \"hello\"\nb = \"world\"";
    let result = WithMap::tpd_from_toml(toml, FieldMatchMode::Exact, VecMode::Strict);
    assert!(
        result.is_err(),
        "expected Err when adapter rejects map values, got Ok"
    );
    let pretty = result.unwrap_err().pretty("test.toml");
    assert!(
        pretty.contains("rejected"),
        "error should mention rejected value, got:\n{pretty}"
    );
}

// ── with + Option<IndexMap<String, String>> ───────────────────────────────────

#[tpd(root, no_verify)]
#[derive(Debug)]
#[allow(dead_code)]
struct WithOptionMap {
    #[tpd(with = "reject")]
    items: Option<IndexMap<String, String>>,
}

#[test]
fn with_option_map_adapter_error_returns_err() {
    let toml = "[items]\na = \"hello\"\nb = \"world\"";
    let result =
        WithOptionMap::tpd_from_toml(toml, FieldMatchMode::Exact, VecMode::Strict);
    assert!(
        result.is_err(),
        "expected Err when adapter rejects map values (Option<Map>), got Ok"
    );
    let pretty = result.unwrap_err().pretty("test.toml");
    assert!(
        pretty.contains("rejected"),
        "error should mention rejected value, got:\n{pretty}"
    );
}
