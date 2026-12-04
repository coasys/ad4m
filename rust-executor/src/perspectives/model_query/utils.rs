//! Low-level utilities shared across the model query module.
//!
//! This module provides SPARQL injection prevention helpers
//! ([`escape_sparql_string`], [`validate_iri`]), typed parsing of AD4M's
//! `literal:` URI scheme ([`parse_literal_value`]), and numeric/timestamp
//! coercion helpers used by the filtering engine.

use ad4m_client::literal::Literal;
use anyhow::{anyhow, Error};
#[cfg(test)]
use percent_encoding::utf8_percent_encode;
use serde_json::Value;

// ---------------------------------------------------------------------------
// SPARQL injection prevention helpers
// ---------------------------------------------------------------------------

/// Percent-encoding set matching JS `encodeRFC3986URIComponent`.
/// Leaves `A-Z a-z 0-9 - _ . ~` un-encoded — same characters the SDK
/// preserves, so `literal:*:` URLs round-trip without re-encoding drift.
#[cfg(test)]
const RFC3986_COMPONENT_ENCODE: percent_encoding::AsciiSet = percent_encoding::NON_ALPHANUMERIC
    .remove(b'-')
    .remove(b'_')
    .remove(b'.')
    .remove(b'~');

/// Encode a string for use in a `literal:string:…` IRI, matching
/// the JS SDK's `encodeRFC3986URIComponent` encoding. Test-only —
/// production paths construct typed RDF literals instead of synthesising
/// the URI form by hand.
#[cfg(test)]
pub(super) fn literal_percent_encode(s: &str) -> String {
    utf8_percent_encode(s, &RFC3986_COMPONENT_ENCODE).to_string()
}

/// Format a finite f64 for the `literal:number:` IRI tail, mirroring
/// `literal_encode` in `languages/literal.rs`: integers render without a
/// fractional part (e.g. `42`), floats use `{}` formatting (e.g. `3.14`).
///
/// Returns `None` if the value is non-finite (NaN or +/- infinity) — these
/// are rejected so we never emit a malformed IRI into the SPARQL.
pub(super) fn format_literal_number(n: f64) -> Option<String> {
    if !n.is_finite() {
        return None;
    }
    if n.fract() == 0.0 && n.abs() < (i64::MAX as f64) {
        Some(format!("{}", n as i64))
    } else {
        Some(format!("{n}"))
    }
}

/// Escape a string value for use inside a SPARQL string literal (double-quoted).
pub(super) fn escape_sparql_string(s: &str) -> String {
    s.replace('\\', "\\\\")
        .replace('"', "\\\"")
        .replace('\n', "\\n")
        .replace('\r', "\\r")
        .replace('\t', "\\t")
}

/// Cheap heuristic for "this string is plausibly an absolute IRI" — passes
/// `validate_iri`, has a `:`, and starts with an ASCII letter. Used to decide
/// whether a where-value is safe to emit as a `<…>` IRIREF; rejects bare
/// strings like `"active"` that would produce un-parseable SPARQL.
pub(crate) fn looks_like_absolute_iri(s: &str) -> bool {
    if validate_iri(s).is_err() {
        return false;
    }
    let Some(colon_idx) = s.find(':') else {
        return false;
    };
    if colon_idx == 0 {
        return false;
    }
    let first = s.as_bytes()[0];
    first.is_ascii_alphabetic()
}

/// Predicate used by write paths to decide whether a string can be stored as
/// a raw `NamedNode` target instead of being wrapped in a `literal:*` URI.
///
/// Kept in sync with the query-side [`looks_like_absolute_iri`] so a value
/// that would round-trip through a raw-IRI store is also matched by SPARQL
/// `UNION` IRI probes.  If write and query disagree on what a "safe IRI" is,
/// values like `"Note: buy milk"` slip through the write regex (matches the
/// scheme shape) but fail the query-side [`validate_iri`] gate — the
/// resulting `NamedNode` is invalid, the query only probes the
/// `xsd:string` arm, and the write becomes a silent no-match.
pub fn is_safe_iri_target(s: &str) -> bool {
    looks_like_absolute_iri(s)
}

/// Validate a value for use inside an IRI `<…>`.  Rejects characters that
/// would break or inject into a SPARQL IRI token, including all control and
/// whitespace characters (e.g. `\n`, `\r`, `\t`, U+00A0) which `validate_iri`
/// previously let through and which would emit malformed `<…>` IRIREFs.
pub(super) fn validate_iri(s: &str) -> Result<&str, Error> {
    if s.chars().any(|c| c.is_control() || c.is_whitespace())
        || s.contains('>')
        || s.contains('<')
        || s.contains('{')
        || s.contains('}')
        || s.contains('"')
    {
        return Err(anyhow!("Invalid IRI component: '{}'", s));
    }
    Ok(s)
}

/// True when `s` may be emitted as a `<…>` IRIREF in SPARQL text: it passes
/// the injection guard AND parses as a real RFC-3987 IRI.  The store writes
/// subjects with `NamedNode::new_unchecked`, so ids like Flux's
/// `literal://string:xyz` (non-numeric port ⇒ invalid IRI) exist as terms and
/// `STR()`-match fine — but emitting them inside `<…>` makes the whole query
/// fail to parse.  Callers must fall back to a `FILTER(STR(…))` form for
/// values that fail this check.
///
/// Note this gate is NOT the XSD literal round-trip: `target_to_storage_term`
/// only folds the single-colon `literal:<kind>:…` spelling (and only on
/// object position) into typed literals; the `//` form always stays a
/// NamedNode, as do all subjects.  Do not "fix" such ids by routing them
/// through the XSD translator — an XSD literal cannot be a subject, and the
/// `STR()` fallback below would stop matching the wire id.
pub(crate) fn emittable_iri(s: &str) -> bool {
    validate_iri(s).is_ok() && oxigraph::model::NamedNode::new(s).is_ok()
}

/// One SPARQL line constraining `?{var}` to exactly `ids`.  When every id is a
/// parseable IRI this is a seekable `VALUES` binding; otherwise it is a
/// `FILTER(STR(…) IN (…))` test (a scan, but the only correct form for
/// `new_unchecked` store terms).  In the filter case `?{var}` must already be
/// bound by a triple pattern in the surrounding group.
pub(crate) fn values_or_str_filter(var: &str, ids: &[String]) -> String {
    if ids.iter().all(|id| emittable_iri(id)) {
        let iris = ids
            .iter()
            .map(|id| format!("<{id}>"))
            .collect::<Vec<_>>()
            .join(" ");
        format!("VALUES ?{var} {{ {iris} }}")
    } else {
        // Escape every id rather than dropping the odd ones — matches the
        // where-clause fallback in `sparql_builder`, and a dropped id would
        // silently exclude that instance from the result.
        let strs = ids
            .iter()
            .map(|id| format!("\"{}\"", escape_sparql_string(id)))
            .collect::<Vec<_>>()
            .join(", ");
        format!("FILTER(STR(?{var}) IN ({strs}))")
    }
}

/// [`values_or_str_filter`] for a variable no other pattern of the group binds: when it falls
/// back to the `STR` filter, a sub-select binds `?{var}` first, to each subject of the store
/// whose text is in `ids` (a scan, once per node, as the fallback already is). Without it
/// the filter tests an unbound variable and the group has no rows. It binds subjects only: an
/// id the store holds only as a link's target stays out (the legacy ids it is for are records,
/// with links of their own).
pub(super) fn binding_values_or_str_filter(var: &str, ids: &[String]) -> String {
    let filter = values_or_str_filter(var, ids);
    if ids.iter().all(|id| emittable_iri(id)) {
        return filter;
    }
    format!("{{ SELECT DISTINCT ?{var} WHERE {{ ?{var} ?_{var}Bind ?_{var}Any . {filter} }} }}")
}

/// One SPARQL line (with its newline) keeping `?predicate` to `predicates`,
/// for a read that binds `?source ?predicate ?target`. Empty for no predicates.
///
/// A `FILTER`, never `VALUES ?predicate`. Oxigraph orders joins greedily from
/// the pattern it estimates smallest, and it estimates a `VALUES` by its row
/// count. With `VALUES ?source` holding more ids than the predicate list holds
/// predicates, it started from the predicates instead. Nothing joins them to
/// `?source`, so it read every link of those predicates in the store and only
/// then joined the ids: a 20-id read of an 18-predicate class took 430 ms at
/// 5,000 instances against 0.7 ms for 10 ids, and grew with the store. A
/// filter takes no part in the join order, so the ids stay the start and each
/// is a seek.
pub(crate) fn predicate_in_filter<S: AsRef<str>>(predicates: &[S]) -> String {
    if predicates.is_empty() {
        return String::new();
    }
    let iris = predicates
        .iter()
        .map(|p| format!("<{}>", p.as_ref()))
        .collect::<Vec<_>>()
        .join(", ");
    format!("    FILTER(?predicate IN ({iris}))\n")
}

/// The complement of [`values_or_str_filter`]: one SPARQL line excluding `ids`
/// from `?{var}`.
///
/// Always a `FILTER`, since `VALUES` has no negative form. Returns `None` for an
/// empty list — there is nothing to exclude, and `NOT IN ()` is not a term
/// SPARQL will parse.
pub(super) fn not_in_filter(var: &str, ids: &[String]) -> Option<String> {
    if ids.is_empty() {
        return None;
    }
    Some(if ids.iter().all(|id| emittable_iri(id)) {
        let iris = ids
            .iter()
            .map(|id| format!("<{id}>"))
            .collect::<Vec<_>>()
            .join(", ");
        format!("FILTER(?{var} NOT IN ({iris}))")
    } else {
        // `STR()` of a NamedNode is its IRI, so the string form covers a mixed
        // list as well as an unparseable one — the same fallback the positive
        // filter takes, for the same reason.
        let strs = ids
            .iter()
            .map(|id| format!("\"{}\"", escape_sparql_string(id)))
            .collect::<Vec<_>>()
            .join(", ");
        format!("FILTER(STR(?{var}) NOT IN ({strs}))")
    })
}

/// Maximum recursion depth for include resolution to prevent stack overflow.
pub(super) const MAX_INCLUDE_DEPTH: u8 = 8;

// ---------------------------------------------------------------------------
// literal: URI parsing (typed)
// ---------------------------------------------------------------------------

/// Parse a `literal:` URI into a typed JSON value, or return the input as a
/// string when it is not a literal URI.
pub(crate) fn parse_literal_value(uri: &str) -> Value {
    let body = if let Some(rest) = uri.strip_prefix("literal:") {
        rest
    } else {
        return Value::String(uri.to_string());
    };

    if let Some(rest) = body.strip_prefix("string:") {
        let decoded = urlencoding::decode(rest).unwrap_or_else(|_| rest.into());
        Value::String(decoded.into_owned())
    } else if let Some(rest) = body.strip_prefix("number:") {
        if let Ok(n) = rest.parse::<i64>() {
            Value::Number(n.into())
        } else if let Ok(f) = rest.parse::<f64>() {
            serde_json::Number::from_f64(f)
                .map(Value::Number)
                .unwrap_or(Value::String(rest.to_string()))
        } else {
            Value::String(rest.to_string())
        }
    } else if let Some(rest) = body.strip_prefix("boolean:") {
        match rest {
            "true" => Value::Bool(true),
            "false" => Value::Bool(false),
            _ => Value::String(rest.to_string()),
        }
    } else if let Some(rest) = body.strip_prefix("json:") {
        let decoded = urlencoding::decode(rest).unwrap_or_else(|_| rest.into());
        if let Ok(json_val) = serde_json::from_str::<Value>(&decoded) {
            // Unwrap signed-expression envelopes (`{author, timestamp, data, proof}`)
            // to the inner `.data` so consumers always see the underlying value
            // rather than the wrapper, regardless of whether the target was
            // written as a plain literal or as a signed expression.
            if let Some(data) = json_val.get("data") {
                if json_val.get("author").is_some() && json_val.get("proof").is_some() {
                    return data.clone();
                }
            }
            json_val
        } else {
            Value::String(decoded.into_owned())
        }
    } else {
        Value::String(uri.to_string())
    }
}

/// The deterministic `literal:` IRI one JSON value lands at when no
/// `resolve_language` path resolves it — the encoding
/// `PerspectiveInstance::resolve_property_value` writes for setters and the
/// mount engine writes expanding records:
///
/// - a string that is a well-formed absolute IRI stays a raw NamedNode
///   target (see [`is_safe_iri_target`]; the read side's
///   [`looks_like_absolute_iri`] MUST agree);
/// - other strings become `literal:string:*`;
/// - numbers become `literal:number:*`, booleans `literal:boolean:*`;
/// - arrays/objects become `literal:json:*` (collections expand per
///   element before reaching here);
/// - null stays its plain string form, as the setter path encodes it.
pub(crate) fn literal_target(value: &Value) -> Result<String, Error> {
    Ok(match value {
        Value::String(s) => {
            if is_safe_iri_target(s) {
                s.clone()
            } else {
                Literal::from_string(s.clone())
                    .to_url()
                    .map_err(|e| anyhow!("Failed to encode string as literal URI: {}", e))?
            }
        }
        Value::Number(n) => {
            if let Some(f) = n.as_f64() {
                Literal::from_number(f)
                    .to_url()
                    .map_err(|e| anyhow!("Failed to encode number as literal URI: {}", e))?
            } else {
                Literal::from_string(value.to_string())
                    .to_url()
                    .map_err(|e| anyhow!("Failed to encode number as literal URI: {}", e))?
            }
        }
        // Booleans become deterministic `literal:boolean:` IRIs, matching
        // the TS `valueToLiteralIri` / `Literal` encoding. The storage
        // layer turns these into typed `xsd:boolean` terms for indexed
        // WHERE matching, and the read path decodes them back to a JSON
        // bool. The Rust `Literal` helper has no boolean variant, so we
        // format the wire form directly.
        Value::Bool(b) => format!("literal:boolean:{b}"),
        // Objects / arrays become deterministic `literal:json:` IRIs so
        // they round-trip back to JSON values rather than being stored
        // as raw `value.to_string()` targets (which the storage layer
        // would keep as opaque NamedNode IRIs and read back as strings).
        Value::Array(_) | Value::Object(_) => Literal::from_json(value.clone())
            .to_url()
            .map_err(|e| anyhow!("Failed to encode JSON as literal URI: {}", e))?,
        Value::Null => value.to_string(),
    })
}

/// Extract numeric value from a JSON value for comparison.
pub(super) fn to_f64(val: &Value) -> Option<f64> {
    match val {
        Value::Number(n) => n.as_f64(),
        Value::String(s) => s.parse::<f64>().ok().or_else(|| iso_to_epoch_ms(s)),
        _ => None,
    }
}

/// Convert an ISO 8601 timestamp string to epoch milliseconds.
pub(super) fn iso_to_epoch_ms(s: &str) -> Option<f64> {
    chrono::DateTime::parse_from_rfc3339(s)
        .ok()
        .map(|dt| dt.timestamp_millis() as f64)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::{json, Value};

    #[test]
    fn test_parse_literal_value_string() {
        assert_eq!(
            parse_literal_value("literal:string:hello%20world"),
            Value::String("hello world".to_string())
        );
    }

    #[test]
    fn test_parse_literal_value_number() {
        assert_eq!(
            parse_literal_value("literal:number:42"),
            Value::Number(42.into())
        );
        assert_eq!(
            parse_literal_value("literal:number:3.14"),
            serde_json::Number::from_f64(3.14)
                .map(Value::Number)
                .unwrap()
        );
    }

    #[test]
    fn test_parse_literal_value_boolean() {
        assert_eq!(
            parse_literal_value("literal:boolean:true"),
            Value::Bool(true)
        );
        assert_eq!(
            parse_literal_value("literal:boolean:false"),
            Value::Bool(false)
        );
    }

    #[test]
    fn test_parse_literal_value_non_literal() {
        assert_eq!(
            parse_literal_value("recipe://Recipe"),
            Value::String("recipe://Recipe".to_string())
        );
    }

    #[test]
    fn test_parse_literal_value_plain_string() {
        let iri = format!("literal:string:{}", literal_percent_encode("active"));
        let parsed = parse_literal_value(&iri);
        assert_eq!(parsed, Value::String("active".to_string()));
    }

    #[test]
    fn test_parse_literal_value_plain_number() {
        let parsed = parse_literal_value("literal:number:42");
        assert_eq!(parsed, json!(42));
    }

    #[test]
    fn test_parse_literal_value_plain_json_object() {
        let obj = json!({"name": "Test", "count": 5});
        let obj_str = serde_json::to_string(&obj).unwrap();
        let encoded = literal_percent_encode(&obj_str);
        let iri = format!("literal:json:{encoded}");
        let parsed = parse_literal_value(&iri);
        assert_eq!(parsed, json!({"name": "Test", "count": 5}));
    }

    #[test]
    fn test_parse_literal_value_json_no_data_field() {
        let obj = json!({"name": "Test", "value": 123});
        let obj_str = serde_json::to_string(&obj).unwrap();
        let encoded = literal_percent_encode(&obj_str);
        let iri = format!("literal:json:{encoded}");
        let parsed = parse_literal_value(&iri);
        assert_eq!(parsed, obj, "Should return full JSON when no data field");
    }

    #[test]
    fn test_parse_literal_value_json_invalid_json() {
        let iri = "literal:json:not%20valid%20json";
        let parsed = parse_literal_value(iri);
        assert_eq!(parsed, Value::String("not valid json".to_string()));
    }

    #[test]
    fn test_parse_literal_value_string_with_spaces() {
        let iri = format!("literal:string:{}", literal_percent_encode("hello world"));
        let parsed = parse_literal_value(&iri);
        assert_eq!(
            parsed,
            Value::String("hello world".to_string()),
            "literal:string should decode percent-encoded content"
        );
    }

    #[test]
    fn test_parse_literal_value_number_unparseable() {
        assert_eq!(
            parse_literal_value("literal:number:not_a_number"),
            Value::String("not_a_number".to_string())
        );
    }

    #[test]
    fn test_parse_literal_value_boolean_invalid() {
        assert_eq!(
            parse_literal_value("literal:boolean:yes"),
            Value::String("yes".to_string())
        );
    }

    #[test]
    fn test_parse_literal_value_unknown_subtype() {
        assert_eq!(
            parse_literal_value("literal:unknown:foo"),
            Value::String("literal:unknown:foo".to_string())
        );
    }

    #[test]
    fn test_validate_iri_valid() {
        assert!(validate_iri("task://status").is_ok());
        assert!(validate_iri("literal:string:hello").is_ok());
        assert!(validate_iri("did:key:z6MkfR").is_ok());
    }

    #[test]
    fn test_emittable_iri_accepts_real_iris() {
        assert!(emittable_iri("task://status"));
        assert!(emittable_iri("literal:string:hello"));
        assert!(emittable_iri("did:key:z6MkfR"));
        assert!(emittable_iri("ad4m://has_child"));
    }

    #[test]
    fn test_emittable_iri_rejects_flux_double_slash_literals() {
        // Stored via `NamedNode::new_unchecked`, but not parseable IRIs:
        // `string:xyz` reads as host:port with a non-numeric port.
        assert!(!emittable_iri("literal://string:abc123"));
        assert!(!emittable_iri("<injected>"));
        assert!(!emittable_iri("has spaces"));
    }

    #[test]
    fn test_values_or_str_filter_forms() {
        let clean = vec!["test://a".to_string(), "test://b".to_string()];
        assert_eq!(
            values_or_str_filter("source", &clean),
            "VALUES ?source { <test://a> <test://b> }"
        );
        let mixed = vec!["test://a".to_string(), "literal://string:x".to_string()];
        assert_eq!(
            values_or_str_filter("source", &mixed),
            "FILTER(STR(?source) IN (\"test://a\", \"literal://string:x\"))"
        );
    }

    #[test]
    fn test_not_in_filter_forms() {
        let clean = vec!["test://a".to_string(), "test://b".to_string()];
        assert_eq!(
            not_in_filter("source", &clean).as_deref(),
            Some("FILTER(?source NOT IN (<test://a>, <test://b>))")
        );
        // A `new_unchecked` store id cannot be written as an IRIREF, so the
        // whole list falls back to the string form — as with the positive
        // filter, since dropping the odd one would fail to exclude it.
        let mixed = vec!["test://a".to_string(), "literal://string:x".to_string()];
        assert_eq!(
            not_in_filter("source", &mixed).as_deref(),
            Some("FILTER(STR(?source) NOT IN (\"test://a\", \"literal://string:x\"))")
        );
        // Nothing to exclude, and `NOT IN ()` is not a term SPARQL will parse.
        assert_eq!(not_in_filter("source", &[]), None);
    }

    #[test]
    fn test_validate_iri_rejects_injection() {
        assert!(validate_iri("task://status> . <injected://triple").is_err());
        assert!(validate_iri("<injected>").is_err());
        assert!(validate_iri("has spaces").is_err());
        assert!(validate_iri("has\"quotes").is_err());
        assert!(validate_iri("has{braces}").is_err());
    }

    // ---------------------------------------------------------------------
    // is_safe_iri_target — shared write-side predicate that MUST agree with
    // the query-side `looks_like_absolute_iri` gate.  A value that returns
    // true here is stored as a raw `NamedNode` on the write path and probed
    // via the SPARQL `UNION` IRI arm on the query path; a value that returns
    // false falls through to `Literal::from_string` and is stored as a
    // `literal:string:*` typed literal.  Any drift between the two produces
    // silent no-match reads (see issue reported on PR #874).
    // ---------------------------------------------------------------------

    #[test]
    fn is_safe_iri_target_accepts_well_formed_iris() {
        assert!(is_safe_iri_target("did:key:z6Mk123"));
        assert!(is_safe_iri_target("literal:string:hello"));
        assert!(is_safe_iri_target("http://example.com/foo"));
    }

    #[test]
    fn is_safe_iri_target_rejects_scheme_lookalike_prose() {
        // These all match the scheme-shape regex the write path used to rely
        // on (`^[a-zA-Z][a-zA-Z0-9+\-._]*:`) but contain characters that
        // `validate_iri` — and therefore the query-side gate — rejects.
        assert!(!is_safe_iri_target("Note: buy milk"));
        assert!(!is_safe_iri_target("Re: standup"));
        assert!(!is_safe_iri_target("TODO: fix this"));
    }

    #[test]
    fn is_safe_iri_target_rejects_control_chars_and_whitespace() {
        assert!(!is_safe_iri_target("tag:2025:new\nline"));
        assert!(!is_safe_iri_target("tag:2025:tab\there"));
        assert!(!is_safe_iri_target("http://example.com/foo bar"));
    }

    #[test]
    fn is_safe_iri_target_rejects_non_iri_shapes() {
        // No colon at all — fails the scheme check.
        assert!(!is_safe_iri_target("just plain text"));
        assert!(!is_safe_iri_target("42"));
        // Leading colon — no scheme prefix.
        assert!(!is_safe_iri_target(":no-scheme"));
        // Starts with a digit — not a valid scheme first char.
        assert!(!is_safe_iri_target("1abc:foo"));
    }
}
