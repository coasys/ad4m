//! Membership of a class as patterns over the links: the class's flags and required properties
//! ([`membership_triples`]) as triple patterns of the dataset the read runs on. The compiler
//! ([`super::compile`]) and the containment reads ([`super::containment`]) write a class test
//! with these functions, so both test a class by one rule.

use super::types::ModelShape;
use super::utils::{emittable_iri, escape_sparql_string, validate_iri};
use crate::perspectives::sparql_store::{target_to_storage_term, VIEW_LINKS_GRAPH};
use crate::perspectives::subject_classes_of::{membership_triples, required_triples};

/// The pattern that says "`subject` is an instance of this class": the class's flags and
/// required predicates as triple patterns over the links of the dataset the read runs on. A
/// `linkStatus: shared` read runs on the shared store alone, so its classes rest on `Shared`
/// evidence; a default read runs on the caller's view, with the `Local` links of the caller too.
/// A link that is not admitted is never evidence.
///
/// A class with no flag and no required property keeps a test of [`ruleless_member`]; a class
/// that also declares no initial value restricts nothing. `Container` is classless: no pattern.
pub(crate) fn class_member(shape: &ModelShape, subject: &str, local_read: bool) -> String {
    // Container reads any node that holds children: it has no class, so no triple.
    if shape.target_class == super::builtin_classes::CONTAINER_URI {
        return String::new();
    }
    if membership_triples(shape).is_empty() {
        return ruleless_member(shape, subject).unwrap_or_default();
    }
    match required_triples(shape) {
        Some(triples) => triples_member(&shape.target_class, &triples, subject, local_read),
        None => " FILTER(false)".into(),
    }
}

/// `triples` (each a predicate and the value a flag fixes) as the patterns that make `subject`
/// an instance of `class`. A predicate that cannot be written as an IRI matches nothing.
///
/// A `linkStatus: local` read (`local_read`) runs on the caller's private store alone, so its
/// values are `Local` ones, but its membership counts the `Shared` links too: the triples read
/// [`VIEW_LINKS_GRAPH`], and the caller must hold a `Local` link that matches one of the
/// patterns (a fixed flag with its value), read from the private store the read runs on.
pub(crate) fn triples_member(
    class: &str,
    triples: &[(String, Option<String>)],
    subject: &str,
    local_read: bool,
) -> String {
    if triples.iter().any(|(p, _)| !emittable_iri(p)) {
        return " FILTER(false)".into();
    }
    // One subject can be tested against two classes in one query (a holder and the class
    // read), and their flags must not share a variable.
    let var = member_var(class, subject);
    // One flag or required property as a pattern: the link `subject <p> obj`, with the
    // flag's value when the class fixes one.
    let triple = |p: &str, v: &Option<String>, obj: &str| {
        let mut pattern = format!(" {subject} <{p}> {obj} .");
        if let Some(value) = v {
            let term = target_to_storage_term(value);
            match &term {
                // A node whose text is no IRI cannot be written as `<...>`: compare its text.
                oxigraph::model::Term::NamedNode(n) if !emittable_iri(n.as_str()) => {
                    pattern.push_str(&format!(
                        " FILTER(isIRI({obj}) && STR({obj}) = \"{}\") ",
                        escape_sparql_string(n.as_str())
                    ));
                }
                _ => pattern.push_str(&format!(" FILTER(sameTerm({obj}, {term})) ")),
            }
        }
        pattern
    };
    let body: String = triples
        .iter()
        .enumerate()
        .map(|(i, (p, v))| triple(p, v, &format!("?_member_{var}_{i}")))
        .collect();
    if !local_read {
        return body;
    }
    // The `Local` witness: one link of the private store that matches one of the class's
    // patterns, its fixed value included.
    let witness = triples
        .iter()
        .map(|(p, v)| format!("{{{}}}", triple(p, v, &format!("?_gated_{var}"))))
        .collect::<Vec<_>>()
        .join(" UNION ");
    format!(" GRAPH <{VIEW_LINKS_GRAPH}> {{{body}}} FILTER EXISTS {{ {witness} }}")
}

/// [`class_member`] as an existence test of `holder`, so a holder with two values of a required
/// property still holds each child once. Empty for a class that restricts nothing.
pub(crate) fn holder_test(shape: &ModelShape, holder: &str, local_read: bool) -> String {
    match class_member(shape, holder, local_read).trim() {
        "" => String::new(),
        member => format!(" FILTER EXISTS {{ {member} }}"),
    }
}

/// Whether something marks the instances of `shape`: a required property or an initial value.
pub(crate) fn has_marker(shape: &ModelShape) -> bool {
    shape
        .properties
        .iter()
        .filter(|p| validate_iri(&p.predicate).is_ok())
        .any(|p| p.is_required || p.initial_value.is_some())
}

/// The stem of the helper variables of `class`'s membership test on `subject`: a different stem
/// for every pair. An ASCII letter or digit stands for itself, `_` is `__`, any other character
/// is `_{hex}_`, and `_s` parts the class from the subject.
fn member_var(class: &str, subject: &str) -> String {
    fn encode(text: &str, out: &mut String) {
        for c in text.chars() {
            match c {
                c if c.is_ascii_alphanumeric() => out.push(c),
                '_' => out.push_str("__"),
                c => out.push_str(&format!("_{:x}_", c as u32)),
            }
        }
    }
    let mut out = String::new();
    encode(class, &mut out);
    out.push_str("_s");
    encode(subject, &mut out);
    out
}

/// The membership test of a class with no flag and no required property: a link of the read's
/// dataset gives `subject` the first initial value the class declares. `None` when it declares
/// none, so the read is not restricted.
fn ruleless_member(shape: &ModelShape, subject: &str) -> Option<String> {
    let var = member_var(&shape.target_class, subject);
    // A flag with an initial value is a membership rule, so this one is no flag.
    let prop = shape
        .properties
        .iter()
        .filter(|p| validate_iri(&p.predicate).is_ok())
        .find(|p| p.initial_value.is_some())?;
    Some(format!(
        "    {subject} <{}> ?_cls_init_{var} .",
        prop.predicate
    ))
}

#[cfg(test)]
mod tests {
    use super::member_var;

    #[test]
    fn member_vars_of_different_pairs_differ() {
        assert_ne!(member_var("a_b", "?s"), member_var("a", "b?s"));
        assert_ne!(member_var("ns://A", "?s"), member_var("ns://A", "?h"));
        assert!(member_var("ns://A-b", "?s")
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || c == '_'));
    }
}
