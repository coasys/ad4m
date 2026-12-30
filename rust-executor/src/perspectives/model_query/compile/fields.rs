//! The field rows: the branches that read the links of a node.

use super::*;

impl Compiler<'_> {
    /// The links of `node`: its fields and the classes of its members.
    pub(super) fn fields(
        &mut self,
        node: &str,
        classes: Option<&[Arc<ReadShape>]>,
        select: Option<&[String]>,
        include: &IncludeMap,
    ) -> Result<String, Error> {
        // A relation is a read of its own: one that the query neither names in its properties nor
        // includes is not made. The filter and the order read it in the page query, not here.
        let wanted = |f: &ReadField| {
            !(f.relation || f.getter.is_some() || f.reverse)
                || select.is_none_or(|names| names.contains(&f.name))
                || include
                    .iter()
                    .any(|(key, spec)| *key == f.name || spec.over.as_deref() == Some(&f.name))
        };
        let mut forward: Vec<String> = Vec::new();
        let mut reverse: Vec<String> = Vec::new();
        let mut local: Vec<String> = Vec::new();
        // `(predicate, class)` of the relations whose members must be of a class.
        let mut targeted_f: Vec<(String, String)> = Vec::new();
        let mut targeted_r: Vec<(String, String)> = Vec::new();
        let mut ordered = false;
        let known = classes.is_some_and(|c| !c.is_empty());
        let push = |list: &mut Vec<String>, p: &str| {
            if !p.is_empty() && !list.iter().any(|x| x == p) {
                list.push(p.to_string());
            }
        };
        for shape in classes.unwrap_or(&[]) {
            for f in shape.fields.iter().filter(|f| wanted(f)) {
                ordered |= f.ordering.is_some() && f.getter.is_some();
                if f.getter.is_some() || f.predicate.is_empty() {
                    continue;
                }
                if f.reverse {
                    push(&mut reverse, &f.predicate);
                } else {
                    push(&mut forward, &f.predicate);
                }
                if f.local && !self.dataset.shared_only {
                    push(&mut local, &f.predicate);
                }
                if let Some(class) = self.shapes.member_class(f).filter(|_| f.relation) {
                    let list = if f.reverse {
                        &mut targeted_r
                    } else {
                        &mut targeted_f
                    };
                    let pair = (f.predicate.clone(), class.to_string());
                    if !list.contains(&pair) {
                        list.push(pair);
                    }
                }
                ordered |= f.ordering.is_some();
            }
        }
        if ordered {
            push(&mut forward, COLLECTION_ORDER);
        }
        let n = node;
        let facts = |s: &str, p: &str, o: &str, author: bool| {
            format!(
                "{s} {p} {o} . ?_r rdf:reifies <<( {s} {p} {o} )>> ; ad4m:timestamp ?t{} .",
                if author { " ; ad4m:author ?a" } else { "" }
            )
        };
        let decode = "BIND(DATATYPE(?o) AS ?dt) BIND(isIRI(?o) AS ?iri)";
        let mut out: Vec<String> = Vec::new();
        let preds = |list: &[String]| -> Result<String, Error> {
            Ok(format!(
                "VALUES ?p {{ {} }}",
                list.iter()
                    .map(|p| iri(p))
                    .collect::<Result<Vec<_>, _>>()?
                    .join(" ")
            ))
        };
        if !known {
            out.push(format!(
                "{{ {} BIND(\"f\" AS ?_side) {decode} }}",
                facts(n, "?p", "?o", true)
            ));
            // The classes of the node, each tested on its links. The test is a pattern of the
            // branch, not an `EXISTS`: a branch of a `UNION` is evaluated apart from the patterns
            // that bind the node, so an `EXISTS` there would see the node unbound.
            let mut classes: Vec<Arc<ReadShape>> = self
                .shapes
                .all()
                .filter(|s| s.member.tests_class())
                .cloned()
                .collect();
            classes.sort_by(|a, b| a.class_iri.cmp(&b.class_iri));
            for shape in &classes {
                let test = self.member(shape, n)?;
                out.push(format!(
                    "{{ {test} BIND({} AS ?_c) BIND(\"k\" AS ?_side) }}",
                    class_term(&shape.class_iri)
                ));
            }
            for shape in self.shapes.all() {
                for f in shape
                    .fields
                    .iter()
                    .filter(|f| f.relation && f.getter.is_none())
                {
                    if let Some(class) = self.shapes.member_class(f) {
                        let list = if f.reverse {
                            &mut targeted_r
                        } else {
                            &mut targeted_f
                        };
                        let pair = (f.predicate.clone(), class.to_string());
                        if !list.contains(&pair) {
                            list.push(pair);
                        }
                    }
                }
            }
        } else {
            if !forward.is_empty() {
                out.push(format!(
                    "{{ {} {} BIND(\"f\" AS ?_side) {decode} }}",
                    preds(&forward)?,
                    facts(n, "?p", "?o", true)
                ));
            }
            if !reverse.is_empty() {
                out.push(format!(
                    "{{ {} {} BIND(\"r\" AS ?_side) {decode} }}",
                    preds(&reverse)?,
                    facts("?o", "?p", n, false)
                ));
            }
            if !local.is_empty() {
                out.push(format!(
                    "{{ {} GRAPH <{LOCAL_LINKS}> {{ {} }} BIND(\"l\" AS ?_side) {decode} }}",
                    preds(&local)?,
                    facts(n, "?p", "?o", true)
                ));
            }
        }
        // The members of a relation that names a class, each tested on its own links.
        for (side, list) in [("t", &targeted_f), ("u", &targeted_r)] {
            for (predicate, class) in list {
                let link = if side == "t" {
                    format!("{n} ?p ?o .")
                } else {
                    format!("?o ?p {n} .")
                };
                let test = self.class_test("?o", class);
                out.push(format!(
                    "{{ {} {link} FILTER EXISTS {{ {test} }} BIND({} AS ?_c) BIND(\"{side}\" AS ?_side) }}",
                    preds(std::slice::from_ref(predicate))?,
                    class_term(class)
                ));
            }
        }
        // A member of unknown class reads the getters and the targeted links of every class, each
        // under the membership of its class.
        let getters: Vec<Arc<ReadShape>> = if known {
            classes.unwrap_or(&[]).to_vec()
        } else {
            self.shapes
                .all()
                .filter(|s| !s.is_abstract && s.fields.iter().any(|f| f.getter.is_some()))
                .cloned()
                .collect()
        };
        for shape in &getters {
            let guard = if known {
                if shape.member.tests_class() && classes.is_some_and(|c| c.len() > 1) {
                    format!("{} ", self.class_test(n, &shape.class_iri))
                } else {
                    String::new()
                }
            } else {
                format!("{} ", self.member(shape, n)?)
            };
            for f in shape
                .fields
                .iter()
                .filter(|f| f.getter.as_deref().is_some_and(is_readable_getter) && wanted(f))
            {
                let Some(getter) = &f.getter else { continue };
                let pattern = self.getter_read(f, getter, n, "?o")?;
                let decoded = if keeps_wire_form(getter) {
                    decode.to_string()
                } else {
                    "BIND(true AS ?iri)".to_string()
                };
                out.push(format!(
                    "{{ {guard}{pattern} BIND({} AS ?p) BIND(\"g\" AS ?_side) {decoded} }}",
                    text(&f.name)
                ));
            }
        }
        if out.is_empty() {
            out.push("{ BIND(\"f\" AS ?_side) FILTER(false) }".to_string());
        }
        Ok(out.join("\nUNION\n"))
    }
}

/// A class IRI as a term that binds `?_c`: the IRI, or its text when it cannot be written as one.
fn class_term(class: &str) -> String {
    if is_iri_text(class) {
        format!("<{class}>")
    } else {
        text(class)
    }
}
