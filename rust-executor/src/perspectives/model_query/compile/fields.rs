//! The field rows: the branches that read the links of a node.

use super::*;

impl Compiler<'_> {
    /// The links of `node`: its fields, the winners, the types of its members.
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
                || select.is_none_or(|names| names.iter().any(|n| *n == f.name))
                || include
                    .iter()
                    .any(|(key, spec)| *key == f.name || spec.over.as_deref() == Some(&f.name))
        };
        let mut forward: Vec<String> = Vec::new();
        let mut reverse: Vec<String> = Vec::new();
        let mut current: Vec<String> = Vec::new();
        let mut local: Vec<String> = Vec::new();
        let mut targeted_f: Vec<String> = Vec::new();
        let mut targeted_r: Vec<String> = Vec::new();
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
                if f.current && !self.dataset.local_only && !self.dataset.unadmitted {
                    push(&mut current, &f.predicate);
                }
                if f.local && !self.dataset.shared_only {
                    push(&mut local, &f.predicate);
                }
                if f.relation && self.shapes.member_class(f).is_some() {
                    push(
                        if f.reverse {
                            &mut targeted_r
                        } else {
                            &mut targeted_f
                        },
                        &f.predicate,
                    );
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
            out.push(format!(
                "{{ GRAPH derived:all {{ {n} a ?_c }} BIND(\"k\" AS ?_side) }}"
            ));
            out.push(format!(
                "{{ GRAPH derived:current {{ {n} ?p ?o }} BIND(\"c\" AS ?_side) {decode} }}"
            ));
            let mut seen_f: Vec<String> = Vec::new();
            let mut seen_r: Vec<String> = Vec::new();
            for shape in self.shapes.all() {
                for f in shape
                    .fields
                    .iter()
                    .filter(|f| f.relation && f.getter.is_none())
                {
                    if self.shapes.member_class(f).is_some() {
                        push(
                            if f.reverse { &mut seen_r } else { &mut seen_f },
                            &f.predicate,
                        );
                    }
                }
            }
            if !seen_f.is_empty() {
                out.push(format!(
                    "{{ {} {n} ?p ?o . GRAPH derived:all {{ ?o a ?_c }} BIND(\"t\" AS ?_side) }}",
                    preds(&seen_f)?
                ));
            }
            if !seen_r.is_empty() {
                out.push(format!(
                    "{{ {} ?o ?p {n} . GRAPH derived:all {{ ?o a ?_c }} BIND(\"u\" AS ?_side) }}",
                    preds(&seen_r)?
                ));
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
            if !current.is_empty() {
                out.push(format!(
                    "{{ {} GRAPH derived:current {{ {n} ?p ?o }} BIND(\"c\" AS ?_side) {decode} }}",
                    preds(&current)?
                ));
            }
            if !targeted_f.is_empty() {
                out.push(format!(
                    "{{ {} {n} ?p ?o . GRAPH derived:all {{ ?o a ?_c }} BIND(\"t\" AS ?_side) }}",
                    preds(&targeted_f)?
                ));
            }
            if !targeted_r.is_empty() {
                out.push(format!(
                    "{{ {} ?o ?p {n} . GRAPH derived:all {{ ?o a ?_c }} BIND(\"u\" AS ?_side) }}",
                    preds(&targeted_r)?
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
