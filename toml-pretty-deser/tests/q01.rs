// Test case collection for the `Visitor` impls on `std::num::NonZero<T>`.
//
// Mirrors the plain-integer impls in visitors.rs: there is a NonZero impl for
// every signed/unsigned width that has a plain-integer impl
// (i8/i16/i32/i64/isize and u8/u16/u32/u64/usize).
//
// We exercise:
//   * the happy path for every width,
//   * zero being rejected (the defining property of NonZero),
//   * out-of-range values (range exceeded / must be positive),
//   * wrong TOML type,
//   * NonZero behind Option / Vec / IndexMap.

use std::num::{
    NonZeroI8, NonZeroI16, NonZeroI32, NonZeroI64, NonZeroIsize, NonZeroU8, NonZeroU16,
    NonZeroU32, NonZeroU64, NonZeroUsize,
};

use indexmap::IndexMap;
use toml_pretty_deser::prelude::*;

// ── happy path: every width ──────────────────────────────────────────────────

#[tpd(root, no_verify)]
#[derive(Debug)]
#[allow(dead_code)]
pub struct AllNonZero {
    a_i8: NonZeroI8,
    a_i16: NonZeroI16,
    a_i32: NonZeroI32,
    a_i64: NonZeroI64,
    a_isize: NonZeroIsize,
    a_u8: NonZeroU8,
    a_u16: NonZeroU16,
    a_u32: NonZeroU32,
    a_u64: NonZeroU64,
    a_usize: NonZeroUsize,
}

#[test]
fn test_nonzero_all_types_happy() {
    let toml = "
        a_i8 = -12
        a_i16 = -123
        a_i32 = -123456
        a_i64 = -1234567890123
        a_isize = -12345
        a_u8 = 12
        a_u16 = 123
        a_u32 = 123456
        a_u64 = 1234567890123
        a_usize = 12345
    ";
    let parsed = AllNonZero::tpd_from_toml(toml, FieldMatchMode::Exact, VecMode::Strict);
    dbg!(&parsed);
    let parsed = parsed.expect("expected NonZero values to parse");
    assert_eq!(parsed.a_i8.get(), -12);
    assert_eq!(parsed.a_i16.get(), -123);
    assert_eq!(parsed.a_i32.get(), -123_456);
    assert_eq!(parsed.a_i64.get(), -1_234_567_890_123);
    assert_eq!(parsed.a_isize.get(), -12_345);
    assert_eq!(parsed.a_u8.get(), 12);
    assert_eq!(parsed.a_u16.get(), 123);
    assert_eq!(parsed.a_u32.get(), 123_456);
    assert_eq!(parsed.a_u64.get(), 1_234_567_890_123);
    assert_eq!(parsed.a_usize.get(), 12_345);
}

// ── zero is rejected ─────────────────────────────────────────────────────────

#[tpd(root, no_verify)]
#[derive(Debug)]
#[allow(dead_code)]
pub struct SingleNonZeroU32 {
    n: NonZeroU32,
}

#[test]
fn test_nonzero_rejects_zero() {
    let toml = "n = 0";
    let result = SingleNonZeroU32::tpd_from_toml(toml, FieldMatchMode::Exact, VecMode::Strict);
    assert!(result.is_err(), "expected zero to be rejected, got Ok");
    let pretty = result.unwrap_err().pretty("test.toml");
    assert!(
        pretty.contains("must not be zero"),
        "error should explain the zero rejection, got:\n{pretty}"
    );
}

#[tpd(root, no_verify)]
#[derive(Debug)]
#[allow(dead_code)]
pub struct SingleNonZeroI8 {
    n: NonZeroI8,
}

#[test]
fn test_nonzero_signed_rejects_zero() {
    let toml = "n = 0";
    let result = SingleNonZeroI8::tpd_from_toml(toml, FieldMatchMode::Exact, VecMode::Strict);
    assert!(result.is_err(), "expected zero to be rejected, got Ok");
    let pretty = result.unwrap_err().pretty("test.toml");
    assert!(
        pretty.contains("must not be zero"),
        "error should explain the zero rejection, got:\n{pretty}"
    );
}

// ── range errors ─────────────────────────────────────────────────────────────

#[tpd(root, no_verify)]
#[derive(Debug)]
#[allow(dead_code)]
pub struct SingleNonZeroU8 {
    n: NonZeroU8,
}

#[test]
fn test_nonzero_range_exceeded() {
    // 300 does not fit into u8.
    let result = SingleNonZeroU8::tpd_from_toml("n = 300", FieldMatchMode::Exact, VecMode::Strict);
    assert!(result.is_err(), "expected out-of-range value to fail, got Ok");
    let pretty = result.unwrap_err().pretty("test.toml");
    assert!(
        pretty.contains("range exceeded"),
        "error should mention the exceeded range, got:\n{pretty}"
    );
}

#[test]
fn test_nonzero_unsigned_rejects_negative() {
    let result = SingleNonZeroU8::tpd_from_toml("n = -5", FieldMatchMode::Exact, VecMode::Strict);
    assert!(result.is_err(), "expected negative value to fail, got Ok");
    let pretty = result.unwrap_err().pretty("test.toml");
    assert!(
        pretty.contains("must be positive"),
        "error should mention positivity, got:\n{pretty}"
    );
}

// ── wrong type ───────────────────────────────────────────────────────────────

#[test]
fn test_nonzero_wrong_type() {
    let result =
        SingleNonZeroU32::tpd_from_toml("n = 'hello'", FieldMatchMode::Exact, VecMode::Strict);
    assert!(result.is_err(), "expected wrong type to fail, got Ok");
    let pretty = result.unwrap_err().pretty("test.toml");
    assert!(
        pretty.contains("NonZero<u32>"),
        "error should mention the expected NonZero type, got:\n{pretty}"
    );
}

// ── NonZero behind Option / Vec / IndexMap ───────────────────────────────────

#[tpd(root, no_verify)]
#[derive(Debug)]
#[allow(dead_code)]
pub struct ContainersOfNonZero {
    opt: Option<NonZeroU16>,
    list: Vec<NonZeroU16>,
    map: IndexMap<String, NonZeroU16>,
}

#[test]
fn test_nonzero_in_containers_happy() {
    let toml = "
        opt = 7
        list = [1, 2, 3]
        [map]
            a = 10
            b = 20
    ";
    let parsed = ContainersOfNonZero::tpd_from_toml(toml, FieldMatchMode::Exact, VecMode::Strict);
    dbg!(&parsed);
    let parsed = parsed.expect("expected containers of NonZero to parse");
    assert_eq!(parsed.opt.unwrap().get(), 7);
    assert_eq!(
        parsed.list.iter().map(|n| n.get()).collect::<Vec<_>>(),
        vec![1, 2, 3]
    );
    assert_eq!(parsed.map.get("a").unwrap().get(), 10);
    assert_eq!(parsed.map.get("b").unwrap().get(), 20);
}

#[test]
fn test_nonzero_option_left_off() {
    let toml = "
        list = [1]
        [map]
            a = 1
    ";
    let parsed = ContainersOfNonZero::tpd_from_toml(toml, FieldMatchMode::Exact, VecMode::Strict);
    let parsed = parsed.expect("expected optional NonZero to default to None");
    assert!(parsed.opt.is_none());
}

#[test]
fn test_nonzero_in_vec_rejects_zero() {
    let toml = "
        opt = 1
        list = [1, 0, 3]
        [map]
            a = 1
    ";
    let result = ContainersOfNonZero::tpd_from_toml(toml, FieldMatchMode::Exact, VecMode::Strict);
    assert!(result.is_err(), "expected zero inside Vec to fail, got Ok");
    let pretty = result.unwrap_err().pretty("test.toml");
    assert!(
        pretty.contains("must not be zero"),
        "error should mention the zero rejection, got:\n{pretty}"
    );
}

#[test]
fn test_nonzero_in_map_rejects_zero() {
    let toml = "
        opt = 1
        list = [1]
        [map]
            a = 1
            b = 0
    ";
    let result = ContainersOfNonZero::tpd_from_toml(toml, FieldMatchMode::Exact, VecMode::Strict);
    assert!(result.is_err(), "expected zero inside map to fail, got Ok");
    let pretty = result.unwrap_err().pretty("test.toml");
    assert!(
        pretty.contains("must not be zero"),
        "error should mention the zero rejection, got:\n{pretty}"
    );
}
