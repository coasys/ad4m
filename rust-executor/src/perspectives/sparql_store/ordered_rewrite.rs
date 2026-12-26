//! The answers of the ordered index written into the algebra of a query: the candidates of a page
//! as a `VALUES`, a count as its value. [`super::ordered`] finds what to rewrite.

use super::XSD_INTEGER;
use oxigraph::model::{Literal, NamedNode};
use spargebra::algebra::GraphPattern;
use spargebra::term::{GroundTerm, TermPattern, TriplePattern, Variable};

#[cfg(test)]
#[path = "ordered_rewrite_tests.rs"]
mod tests;

/// `VALUES ?variable { names }`.
pub(super) fn values(variable: &Variable, names: &[String]) -> GraphPattern {
    GraphPattern::Values {
        variables: vec![variable.clone()],
        bindings: names
            .iter()
            .map(|name| {
                vec![Some(GroundTerm::NamedNode(NamedNode::new_unchecked(
                    name.clone(),
                )))]
            })
            .collect(),
    }
}

/// `pattern` with `values` joined to the patterns that bind its variable: into the group of a
/// page of members, else to the patterns under the order, where they lead ([`lead`]).
pub(super) fn inject(pattern: &GraphPattern, values: &GraphPattern) -> GraphPattern {
    let again = |inner: &GraphPattern| Box::new(inject(inner, values));
    match pattern {
        GraphPattern::Slice {
            inner,
            start,
            length,
        } => GraphPattern::Slice {
            inner: again(inner),
            start: *start,
            length: *length,
        },
        GraphPattern::Distinct { inner } => GraphPattern::Distinct {
            inner: again(inner),
        },
        GraphPattern::Reduced { inner } => GraphPattern::Reduced {
            inner: again(inner),
        },
        GraphPattern::Project { inner, variables } => GraphPattern::Project {
            inner: again(inner),
            variables: variables.clone(),
        },
        GraphPattern::OrderBy { inner, expression } => GraphPattern::OrderBy {
            inner: again(inner),
            expression: expression.clone(),
        },
        GraphPattern::Extend {
            inner,
            variable,
            expression,
        } => GraphPattern::Extend {
            inner: again(inner),
            variable: variable.clone(),
            expression: expression.clone(),
        },
        GraphPattern::Filter { expr, inner } => GraphPattern::Filter {
            expr: expr.clone(),
            inner: again(inner),
        },
        GraphPattern::Group {
            inner,
            variables,
            aggregates,
        } => GraphPattern::Group {
            inner: Box::new(GraphPattern::Join {
                left: Box::new(values.clone()),
                right: inner.clone(),
            }),
            variables: variables.clone(),
            aggregates: aggregates.clone(),
        },
        GraphPattern::Graph { name, inner } => GraphPattern::Graph {
            name: name.clone(),
            inner: again(inner),
        },
        GraphPattern::LeftJoin {
            left,
            right,
            expression,
        } => GraphPattern::LeftJoin {
            left: again(left),
            right: right.clone(),
            expression: expression.clone(),
        },
        other => lead(other, values),
    }
}

/// The join `group` with the candidates of `values` as its start: the triple patterns they are
/// the subject of follow them under a `LATERAL`, the other triple patterns under a second one,
/// and the other operands join last. The rows are those of `values` joined to `group`.
///
/// Written as one join, Oxigraph's planner starts with its smallest estimate, which a one-row
/// `VALUES` of the source or the link pattern `<source> <predicate> ?target` is: it then reads the
/// whole list and joins the candidates to it last. It does not reorder across a `LATERAL`.
fn lead(group: &GraphPattern, values: &GraphPattern) -> GraphPattern {
    let joined = |left, right| GraphPattern::Join {
        left: Box::new(left),
        right: Box::new(right),
    };
    let GraphPattern::Values { variables, .. } = values else {
        return joined(values.clone(), group.clone());
    };
    let mut triples = Vec::new();
    let mut others = Vec::new();
    let mut todo = vec![group];
    while let Some(operand) = todo.pop() {
        match operand {
            GraphPattern::Join { left, right } => todo.extend([&**right, &**left]),
            GraphPattern::Bgp { patterns } => triples.extend(patterns.iter().cloned()),
            other => others.push(other.clone()),
        }
    }
    // A blank node joins only the patterns of its own basic graph pattern: do not split one.
    if triples.iter().any(has_blank_node) {
        return joined(values.clone(), group.clone());
    }
    let (own, rest): (Vec<_>, Vec<_>) = triples.into_iter().partition(
        |triple| matches!(&triple.subject, TermPattern::Variable(v) if variables.contains(v)),
    );
    let led = [own, rest]
        .into_iter()
        .filter(|patterns| !patterns.is_empty())
        .fold(values.clone(), |left, patterns| GraphPattern::Lateral {
            left: Box::new(left),
            right: Box::new(GraphPattern::Bgp { patterns }),
        });
    others.into_iter().fold(led, joined)
}

fn has_blank_node(triple: &TriplePattern) -> bool {
    let term = |term: &TermPattern| match term {
        TermPattern::BlankNode(_) => true,
        TermPattern::Triple(inner) => has_blank_node(inner),
        _ => false,
    };
    term(&triple.subject) || term(&triple.object)
}

/// `pattern` with the group of its count replaced by the one row of the count.
pub(super) fn with_count(
    pattern: &GraphPattern,
    aggregate: &Variable,
    count: usize,
) -> GraphPattern {
    match pattern {
        GraphPattern::Project { inner, variables } => GraphPattern::Project {
            inner: Box::new(with_count(inner, aggregate, count)),
            variables: variables.clone(),
        },
        GraphPattern::Extend {
            inner,
            variable,
            expression,
        } => GraphPattern::Extend {
            inner: Box::new(with_count(inner, aggregate, count)),
            variable: variable.clone(),
            expression: expression.clone(),
        },
        _ => GraphPattern::Values {
            variables: vec![aggregate.clone()],
            bindings: vec![vec![Some(GroundTerm::Literal(Literal::new_typed_literal(
                count.to_string(),
                NamedNode::new_unchecked(XSD_INTEGER),
            )))]],
        },
    }
}
