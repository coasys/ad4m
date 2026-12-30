//! The answers of the ordered index written into the algebra of a query: the candidates of a page
//! as a `VALUES`, a count as its value. [`super::ordered`] finds what to rewrite.

use super::XSD_INTEGER;
use oxigraph::model::{Literal, NamedNode};
use spargebra::algebra::GraphPattern;
use spargebra::term::{GroundTerm, Variable};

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
/// page of members, else to the patterns under the order.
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
        other => GraphPattern::Join {
            left: Box::new(values.clone()),
            right: Box::new(other.clone()),
        },
    }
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
