//! SPARQL getters.
//!
//! Some model properties and relations are not stored as plain triples but are defined by a SPARQL
//! getter on the shape (`@Property({ getter })`, `@HasMany({ getter })`). The model query compiles
//! a getter into a `LATERAL` subquery that runs once for each instance with the instance bound
//! ([`getter_pattern`]), so the store answers the instances and the getter values together. A
//! getter names its instance `<Base>` or `?source`.

use anyhow::Error;
use std::sync::LazyLock;

/// `getter` with `s` where it names its instance. IRIs and strings are matched too, and kept, so
/// that the text `?source` inside one stays.
fn with_instance(getter: &str, s: &str) -> String {
    static NAMES: LazyLock<regex::Regex> = LazyLock::new(|| {
        regex::Regex::new(
            r#"<Base>|(?P<kept><[^<>\s]*>|"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\\n])*')|[?$]source\b"#,
        )
        .expect("static pattern")
    });
    NAMES
        .replace_all(getter.trim(), |c: &regex::Captures| {
            c.name("kept").map_or(s, |kept| kept.as_str()).to_string()
        })
        .into_owned()
}

/// The getter's `SELECT` with `source` (a variable, `?x`) in its projection, and the variable it
/// returns: its first projected variable other than `source`, or the alias of an expression. `None`
/// for a projection that names no variable (`SELECT *`).
///
/// `source` is projected because a sub-select inside a `LATERAL` sees the bindings of the left
/// side only for the variables it projects.
pub(super) fn select_with_source(select: &str, source: &str) -> Option<(String, String)> {
    let name = source.trim_start_matches('?');
    let upper = select.to_uppercase();
    let mut start = upper.find("SELECT")? + "SELECT".len();
    let rest = &select[start..];
    let trimmed = rest.trim_start();
    for modifier in ["DISTINCT", "REDUCED"] {
        if trimmed.to_uppercase().starts_with(modifier) {
            start += (rest.len() - trimmed.len()) + modifier.len();
            break;
        }
    }
    let after = upper[start..]
        .find("WHERE")
        .or_else(|| select[start..].find('{'))?
        + start;
    let projection = &select[start..after];
    let column = if projection.contains('(') {
        let alias = projection.to_uppercase().rfind(" AS ")? + 4;
        variables(&projection[alias..]).into_iter().next()?
    } else {
        variables(projection).into_iter().find(|v| v != name)?
    };
    let mut out = select.to_string();
    if !variables(projection).iter().any(|v| v == name) {
        out.insert_str(start, &format!(" ?{name}"));
    }
    Some((out, column))
}

/// Whether a getter's value keeps the wire form of the store (`literal:number:5`): the getter
/// that names its column `target` has always been read so. Any other column is read as its text.
pub(super) fn keeps_wire_form(getter: &str) -> bool {
    let text = with_instance(getter, "?x");
    !text.to_uppercase().starts_with("ASK")
        && select_with_source(&text, "?x").is_some_and(|(_, column)| column == "target")
}

/// Whether `getter` has a form that the store can be asked: an `ASK`, or a `SELECT` with a
/// column. A property with any other getter has no value.
pub(super) fn is_readable_getter(getter: &str) -> bool {
    getter_pattern(getter, "?s", "?o").is_ok()
}

/// The pattern that binds `o` to each value that `getter` gives for the instance `s`. An `ASK`
/// getter binds `o` to the boolean; the pattern relies on `s` being bound by the left side of a
/// `LATERAL`, by the instance an `EXISTS` is asked about, or by the group around it.
pub(super) fn getter_pattern(getter: &str, s: &str, o: &str) -> Result<String, Error> {
    let getter = with_instance(getter, s);
    let upper = getter.to_uppercase();
    if upper.starts_with("ASK") {
        let (Some(open), Some(close)) = (getter.find('{'), getter.rfind('}')) else {
            return super::compile::refuse("a getter that is an ASK without a body");
        };
        let body = &getter[open + 1..close];
        return Ok(format!("BIND(EXISTS {{ {body} }} AS {o})"));
    }
    let Some((select, column)) = upper
        .starts_with("SELECT")
        .then(|| select_with_source(&getter, s))
        .flatten()
    else {
        return super::compile::refuse(
            "a getter that is neither an ASK nor a SELECT with a column",
        );
    };
    Ok(format!(
        "{{ SELECT {s} (?{column} AS {o}) WHERE {{ {{ {select} }} }} }}"
    ))
}

/// The variable names in `text`, in order, without the `?`.
fn variables(text: &str) -> Vec<String> {
    text.split('?')
        .skip(1)
        .map(|rest| {
            rest.chars()
                .take_while(|c| c.is_alphanumeric() || *c == '_')
                .collect::<String>()
        })
        .filter(|v| !v.is_empty())
        .collect()
}

/// One conformance triple of a generated relation getter: `?target <p> <v> .`
/// for a flag, `?target <p> ?_vN .` for a required property.
const CONFORMANCE_CONDITION: &str = r"\?target\s+<([^<>\s]+)>\s+(<[^<>\s]+>|\?_v\d+)\s*\.";

/// Where `getter`'s opening `SELECT ?target WHERE { <Base> <predicate>
/// ?target` ends, if it opens with the relation's own triple.
fn own_triple_end(getter: &str, predicate: &str) -> Option<usize> {
    regex::Regex::new(&format!(
        r"(?is)^\s*SELECT\s+\?target\s+WHERE\s*\{{\s*<Base>\s+<{}>\s+\?target\b",
        regex::escape(predicate)
    ))
    .expect("escaped predicate")
    .find(getter)
    .map(|m| m.end())
}

/// Whether `getter` is the conformance getter the SDK generates for a typed
/// relation over `predicate`: the relation's own triple, then only the target
/// class's conformance triples. Such a getter lists exactly the relation's
/// links whose targets conform, which is also what a query of the target class
/// scoped by those links returns.
pub(super) fn is_generated_relation_getter(getter: &str, predicate: &str) -> bool {
    own_triple_end(getter, predicate).is_some_and(|end| is_generated_conformance(&getter[end..]))
}

/// Whether `rest`, a getter after its own triple, is only conformance
/// triples and the closing brace.
fn is_generated_conformance(rest: &str) -> bool {
    regex::Regex::new(&format!(
        r"(?s)^\s*\.(?:\s*{CONFORMANCE_CONDITION})*\s*\}}\s*$"
    ))
    .expect("static pattern")
    .is_match(rest)
}

/// The predicates a relation getter reads on its targets, when the getter is
/// exactly the conformance form `buildConformanceFilter` generates: every triple after the
/// relation's own has the target as its subject. `None` for any other getter, whose reads cannot
/// be placed on the target alone.
pub(crate) fn conformance_predicates(getter: &str, predicate: &str) -> Option<Vec<String>> {
    let rest = &getter[own_triple_end(getter, predicate)?..];
    if !is_generated_conformance(rest) {
        return None;
    }
    Some(
        regex::Regex::new(CONFORMANCE_CONDITION)
            .expect("static pattern")
            .captures_iter(rest)
            .map(|c| c[1].to_string())
            .collect(),
    )
}

#[cfg(test)]
mod conformance_tests {
    use super::*;

    /// The SDK's `relation-filtering.test.ts` pins the same string.
    #[test]
    fn the_sdk_conformance_getter_is_recognised() {
        let getter = "SELECT ?target WHERE { <Base> <test://has_flagged> ?target . ?target <test://type> <test://flagged_type> . ?target <test://name> ?_v0 . }";
        assert!(is_generated_relation_getter(getter, "test://has_flagged"));
        assert_eq!(
            conformance_predicates(getter, "test://has_flagged"),
            Some(vec!["test://type".to_string(), "test://name".to_string()])
        );
        assert!(!is_generated_relation_getter(getter, "test://other"));
    }
}
