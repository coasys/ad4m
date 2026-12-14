//! The terms of a `SELECT` row and of a result graph, as a caller of SPARQL reads them.
//!
//! A binding keeps what kind of term it is, and a literal keeps its datatype and language,
//! in the encoding of the SPARQL 1.1 Query Results JSON Format.

use super::facts;
use oxigraph::model::vocab::{rdf, xsd};
use oxigraph::model::{NamedOrBlankNode, Term, Triple};
use serde::{Deserialize, Serialize};
use ts_rs::TS;

/// One binding of a `SELECT` row.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[serde(tag = "type", rename_all = "lowercase")]
#[ts(export)]
pub enum SparqlTerm {
    Uri {
        value: String,
    },
    Bnode {
        value: String,
    },
    Literal {
        value: String,
        /// Absent for an `xsd:string` and for a literal with a language.
        #[serde(skip_serializing_if = "Option::is_none")]
        #[ts(optional)]
        datatype: Option<String>,
        #[serde(rename = "xml:lang", skip_serializing_if = "Option::is_none")]
        #[ts(optional, rename = "xml:lang")]
        language: Option<String>,
    },
    Triple {
        value: Box<SparqlTriple>,
    },
}

/// The value of a triple term, and one triple of a result graph.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[ts(export)]
pub struct SparqlTriple {
    pub subject: SparqlTerm,
    pub predicate: SparqlTerm,
    pub object: SparqlTerm,
}

impl From<&Term> for SparqlTerm {
    fn from(term: &Term) -> Self {
        match term {
            Term::NamedNode(n) => SparqlTerm::Uri {
                value: n.as_str().to_string(),
            },
            Term::BlankNode(b) => SparqlTerm::Bnode {
                value: b.as_str().to_string(),
            },
            Term::Literal(l) => {
                let datatype = l.datatype();
                SparqlTerm::Literal {
                    // A time reads as links write it ([`facts`]).
                    value: facts::timestamp_text(l),
                    datatype: (datatype != xsd::STRING && datatype != rdf::LANG_STRING)
                        .then(|| datatype.as_str().to_string()),
                    language: l.language().map(str::to_string),
                }
            }
            Term::Triple(t) => SparqlTerm::Triple {
                value: Box::new(SparqlTriple::from(&**t)),
            },
        }
    }
}

impl From<&Triple> for SparqlTriple {
    fn from(triple: &Triple) -> Self {
        let subject = match &triple.subject {
            NamedOrBlankNode::NamedNode(n) => Term::NamedNode(n.clone()),
            NamedOrBlankNode::BlankNode(b) => Term::BlankNode(b.clone()),
        };
        SparqlTriple {
            subject: SparqlTerm::from(&subject),
            predicate: SparqlTerm::from(&Term::NamedNode(triple.predicate.clone())),
            object: SparqlTerm::from(&triple.object),
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
    use serde_json::{json, Value};

    #[test]
    fn a_row_for_a_caller_keeps_the_kind_datatype_and_language_of_each_term() {
        let store = SparqlStore::new(None).unwrap();
        let rows: Value = serde_json::from_str(
            &store
                .query_terms(
                    &EvalStop::none(),
                    r#"SELECT ?iri ?plain ?number ?greeting ?triple ?unbound WHERE {
                        BIND(<app://a> AS ?iri)
                        BIND("5" AS ?plain)
                        BIND(5 AS ?number)
                        BIND("hallo"@de AS ?greeting)
                        BIND(<<( <app://a> <app://p> 1 )>> AS ?triple)
                    }"#,
                )
                .unwrap(),
        )
        .unwrap();
        let integer = "http://www.w3.org/2001/XMLSchema#integer";
        assert_eq!(
            rows,
            json!([{
                "iri": {"type": "uri", "value": "app://a"},
                "plain": {"type": "literal", "value": "5"},
                "number": {"type": "literal", "value": "5", "datatype": integer},
                "greeting": {"type": "literal", "value": "hallo", "xml:lang": "de"},
                "triple": {"type": "triple", "value": {
                    "subject": {"type": "uri", "value": "app://a"},
                    "predicate": {"type": "uri", "value": "app://p"},
                    "object": {"type": "literal", "value": "1", "datatype": integer},
                }},
            }])
        );
    }
}
