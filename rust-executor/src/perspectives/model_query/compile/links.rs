//! The patterns over links: who wrote a link and when, the current value of a field, membership
//! of a class, and the instance's own author and times.

use super::*;

impl Compiler<'_> {
    pub(super) fn target_of(&self, field: &ReadField) -> Result<Arc<ReadShape>, Error> {
        field
            .target
            .as_deref()
            .and_then(|t| self.shapes.get(t))
            .cloned()
            .map_or_else(
                || {
                    refuse(format!(
                        "a filtered count over {}, which names no target class",
                        field.name
                    ))
                },
                Ok,
            )
    }

    pub(super) fn author_test(&self, a: &str, author: &AuthorTest) -> String {
        let list = |dids: &[String]| dids.iter().map(|d| text(d)).collect::<Vec<_>>().join(", ");
        let mut tests = Vec::new();
        if let Some(any_of) = &author.any_of {
            tests.push(format!("STR({a}) IN ({})", list(any_of)));
        }
        if let Some(not_in) = &author.not_in {
            tests.push(format!("STR({a}) NOT IN ({})", list(not_in)));
        }
        if let Some(contains) = &author.contains {
            tests.push(format!(
                "CONTAINS(LCASE(STR({a})), {})",
                text(&contains.to_lowercase())
            ));
        }
        if tests.is_empty() {
            "true".to_string()
        } else {
            tests.join(" && ")
        }
    }

    /// The pattern that binds `o` to each value that a link of `field` gives `s`. A `where` reads
    /// this: a single-valued property matches on any of its links, the superseded ones too.
    pub(super) fn link(
        &mut self,
        field: &ReadField,
        s: &str,
        o: &str,
        path: &str,
        author: Option<&AuthorTest>,
    ) -> Result<String, Error> {
        // The getter the SDK generates for a typed relation is the relation's own link and the
        // target class's test, so a walk of that link with the same test on the node reached
        // reads what the getter reads.
        let walk = !path.is_empty()
            && field.getter.as_deref().is_some_and(|g| {
                conformance_predicates(g, &field.predicate).is_some_and(|tests| {
                    tests.is_empty() || self.shapes.member_class(field).is_some()
                })
            });
        if let Some(getter) = field.getter.as_ref().filter(|_| !walk) {
            if !path.is_empty() {
                return refuse(format!(
                    "a path over {}, which a getter computes",
                    field.name
                ));
            }
            // An `author` beside the condition says nothing about a value that no link holds.
            if author.is_some_and(|a| !a.beside) {
                return refuse(format!(
                    "an `author` condition on {}, which is not a property stored as a link",
                    field.name
                ));
            }
            let mut pattern = self.getter_read(field, getter, s, o)?;
            if let Some(target) = self.shapes.member_class(field) {
                let test = self.class_test(o, target);
                pattern.push_str(&format!(" {test}"));
            }
            return Ok(pattern);
        }
        let predicate = format!("{}{path}", iri(&field.predicate)?);
        let (from, to) = if field.reverse { (o, s) } else { (s, o) };
        if field.local && self.dataset.shared_only {
            return Ok("FILTER(false)".to_string());
        }
        let wrap = |inner: String| {
            if field.local {
                format!("GRAPH <{LOCAL_LINKS}> {{ {inner} }}")
            } else {
                inner
            }
        };
        let mut pattern;
        if let Some(author) = author {
            if !path.is_empty() {
                return refuse(format!("an author test on a walk over {}", field.name));
            }
            let reifier = self.fresh("r");
            let a = self.fresh("a");
            pattern = wrap(format!(
                "{from} {predicate} {to} . {reifier} rdf:reifies <<( {from} {predicate} {to} )>> ; ad4m:author {a} ."
            ));
            pattern.push_str(&format!(" FILTER({})", self.author_test(&a, author)));
        } else {
            pattern = wrap(format!("{from} {predicate} {to} ."));
        }
        if let Some(target) = self.shapes.member_class(field) {
            let test = self.class_test(o, target);
            pattern.push_str(&format!(" {test}"));
        }
        if walk {
            pattern.push_str(&self.target_test(field, o)?);
        }
        Ok(pattern)
    }

    /// [`Self::link`] for a sort key or a count: the current value when the store holds one for
    /// `field`, so an instance sorts and counts by what it shows.
    pub(super) fn current_link(
        &mut self,
        field: &ReadField,
        s: &str,
        o: &str,
        path: &str,
    ) -> Result<String, Error> {
        let current = field.getter.is_none()
            && field.current
            && !field.reverse
            && path.is_empty()
            && !self.dataset.local_only
            && !self.dataset.unadmitted;
        if !current {
            return self.link(field, s, o, path, None);
        }
        if field.local && self.dataset.shared_only {
            return Ok("FILTER(false)".to_string());
        }
        let mut pattern = format!(
            "GRAPH derived:current {{ {s} {} {o} }}",
            iri(&field.predicate)?
        );
        if let Some(target) = self.shapes.member_class(field) {
            let test = self.class_test(o, target);
            pattern.push_str(&format!(" {test}"));
        }
        Ok(pattern)
    }

    /// One step of a sort key that goes through a relation: the value `from` holds, whether or not
    /// the node reached is an instance of the class that the relation declares. So a generated
    /// getter, which only adds that class's test, is read as its link. The current value is read
    /// when the store holds one, else the links themselves.
    pub(super) fn hop_link(
        &mut self,
        field: &ReadField,
        from: &str,
        to: &str,
    ) -> Result<String, Error> {
        let mut field = field.clone();
        if field
            .getter
            .as_deref()
            .is_some_and(|g| is_generated_relation_getter(g, &field.predicate))
        {
            field.getter = None;
        }
        let current = field.getter.is_none()
            && field.current
            && !field.reverse
            && !field.local
            && !self.dataset.local_only
            && !self.dataset.unadmitted;
        if !current {
            return self.link_plain(&field, from, to);
        }
        let predicate = iri(&field.predicate)?;
        let other = self.fresh("cur");
        Ok(format!(
            "{{ GRAPH derived:current {{ {from} {predicate} {to} }} }} UNION {{ FILTER NOT EXISTS {{ GRAPH derived:current {{ {from} {predicate} {other} }} }} {from} {predicate} {to} . }}"
        ))
    }

    /// The members that the getter of `field` yields as `o` for `s`: those that meet the `where`
    /// that the relation declares.
    pub(super) fn getter_read(
        &mut self,
        field: &ReadField,
        getter: &str,
        s: &str,
        o: &str,
    ) -> Result<String, Error> {
        let mut pattern = getter_pattern(getter, s, o)?;
        pattern.push_str(&self.target_test(field, o)?);
        Ok(pattern)
    }

    /// The test of the `where` that the relation `field` declares on its member `o`.
    fn target_test(&mut self, field: &ReadField, o: &str) -> Result<String, Error> {
        let Some(w) = &field.target_where else {
            return Ok(String::new());
        };
        Ok(match &w.filter {
            Some(filter) => format!(" FILTER({})", self.filter(&w.shape, o, filter)?),
            None => " FILTER(false)".to_string(),
        })
    }

    /// The pattern that keeps `node` to the instances of the class `class`: the type index, or
    /// the class's required links while the index does not hold the class.
    pub(super) fn class_test(&mut self, node: &str, class: &str) -> String {
        match self.shapes.get(class).map(|s| s.member.clone()) {
            Some(Membership::Structural(triples)) => self
                .structural(node, &triples)
                .unwrap_or_else(|_| "FILTER(false)".to_string()),
            Some(Membership::Never) => "FILTER(false)".to_string(),
            _ => typed(node, class),
        }
    }

    /// The links that make `s` an instance of a class whose type index is out of date: each
    /// required link, with its value when the class fixes one. The dataset holds the admitted
    /// links the index rests on, so a link here counts as it does there.
    fn structural(
        &mut self,
        s: &str,
        triples: &[(String, Option<String>)],
    ) -> Result<String, Error> {
        let mut body = String::new();
        for (predicate, value) in triples {
            let o = self.fresh("o");
            body.push_str(&format!("{s} {} {o} . ", iri(predicate)?));
            if let Some(value) = value {
                let term = crate::perspectives::sparql_store::target_to_storage_term(value);
                body.push_str(&format!("FILTER(sameTerm({o}, {term})) "));
            }
        }
        Ok(body)
    }

    /// The pattern that binds `s` to each instance of the class.
    pub(super) fn member(&mut self, shape: &ReadShape, s: &str) -> Result<String, Error> {
        match &shape.member {
            Membership::Type if self.dataset.local_only => {
                // The type index of the private store also rests on the shared links, so the
                // class marker must be a link of the private store itself.
                let marker = match (&shape.flag, &shape.probe) {
                    (Some((p, Some(v))), _) => format!("{s} {} {} .", iri(p)?, iri(v)?),
                    (Some((p, None)), _) | (None, Some(p)) => {
                        let o = self.fresh("o");
                        format!("{s} {} {o} .", iri(p)?)
                    }
                    (None, None) => String::new(),
                };
                Ok(format!("{} {marker}", typed(s, &shape.class_iri)))
            }
            Membership::Type => Ok(typed(s, &shape.class_iri)),
            Membership::Structural(triples) => self.structural(s, triples),
            Membership::Never => Ok("FILTER(false)".to_string()),
            Membership::Link(predicate) => {
                let o = self.fresh("o");
                Ok(format!("{s} {} {o} .", iri(predicate)?))
            }
            Membership::Any(predicates) => {
                let (p, o) = (self.fresh("p"), self.fresh("o"));
                // A class that declares no predicate restricts nothing: any node with a link.
                if predicates.is_empty() {
                    let r = self.fresh("r");
                    return Ok(format!(
                        "{r} rdf:reifies <<( {s} {p} {o} )>> . FILTER(isIRI({s}))"
                    ));
                }
                Ok(format!("{} {s} {p} {o} .", values(&p, predicates)))
            }
        }
    }

    /// The links that give an instance its times, with `t` bound to the time of each.
    pub(super) fn timed(
        &mut self,
        shape: &ReadShape,
        s: &str,
        t: &str,
        creation: bool,
        author: Option<&str>,
    ) -> Result<String, Error> {
        if let (true, Some(since)) = (creation, since_pattern(shape, s, t)) {
            return Ok(since);
        }
        let reifier = self.fresh("r");
        let mut object = self.fresh("o");
        let predicate;
        let mut choose = String::new();
        // A class the type index serves is dated by its `since`, as the scope index orders it;
        // any other by its marker link.
        if let (true, Some((p, v))) = (creation, shape.flag.as_ref()) {
            predicate = iri(p)?;
            if let Some(v) = v {
                object = iri(v)?;
            }
        } else if let (true, Some(p)) = (creation, shape.probe.as_ref()) {
            predicate = iri(p)?;
        } else {
            predicate = self.fresh("p");
            choose = format!(
                "{} ",
                values(&predicate, &shape.timed_predicates(self.shapes))
            );
        }
        let by = author.map_or(String::new(), |a| format!(" ; ad4m:author {a}"));
        Ok(format!(
            "{choose}{s} {predicate} {object} . {reifier} rdf:reifies <<( {s} {predicate} {object} )>> ; ad4m:timestamp {t}{by} ."
        ))
    }

    /// Binds `v` to the creation time, the last change time or the creator of `s`, over every link
    /// that the instance shows.
    pub(super) fn provenance(
        &mut self,
        shape: &ReadShape,
        s: &str,
        v: &str,
        name: &str,
    ) -> Result<String, Error> {
        let time = if name == "author" {
            self.fresh("t")
        } else {
            v.to_string()
        };
        let other = self.fresh("t");
        let past = if name == "updatedAt" { ">" } else { "<" };
        let author = (name == "author").then_some(v);
        let found = self.timed(shape, s, &time, false, author)?;
        let rival = self.timed(shape, s, &other, false, None)?;
        Ok(format!(
            "{found} FILTER NOT EXISTS {{ {rival} FILTER({other} {past} {time}) }}"
        ))
    }

    /// The time of each link of `field` between `holder` and `member`, bound to `time`.
    pub(super) fn link_time(
        &mut self,
        field: &ReadField,
        holder: &str,
        member: &str,
        time: &str,
    ) -> Result<String, Error> {
        if field.predicate.is_empty() {
            return Ok(format!("BIND(0 AS {time})"));
        }
        let predicate = iri(&field.predicate)?;
        let (from, to) = if field.reverse {
            (member, holder)
        } else {
            (holder, member)
        };
        let reifier =
            format!("?_rl rdf:reifies <<( {from} {predicate} {to} )>> ; ad4m:timestamp {time} .");
        Ok(if field.local {
            format!("GRAPH <{LOCAL_LINKS}> {{ {reifier} }}")
        } else {
            reifier
        })
    }

    /// The plain link of `field` between a holder and its member, with no winner and no class.
    pub(super) fn link_plain(
        &mut self,
        field: &ReadField,
        holder: &str,
        member: &str,
    ) -> Result<String, Error> {
        if let Some(getter) = &field.getter {
            return getter_pattern(getter, holder, member);
        }
        let predicate = iri(&field.predicate)?;
        let (from, to) = if field.reverse {
            (member, holder)
        } else {
            (holder, member)
        };
        if field.local && self.dataset.shared_only {
            return Ok("FILTER(false)".to_string());
        }
        Ok(if field.local {
            format!("GRAPH <{LOCAL_LINKS}> {{ {from} {predicate} {to} . }}")
        } else {
            format!("{from} {predicate} {to} .")
        })
    }

    /// The pattern that one link of `field` from `holder` to `member` passes `test`.
    pub(super) fn link_test(
        &mut self,
        field: &ReadField,
        holder: &str,
        member: &str,
        test: &LinkTest,
    ) -> Result<String, Error> {
        // A generated getter lists the members of the relation's own link, which is then the
        // link to test.
        if field
            .getter
            .as_deref()
            .is_some_and(|g| !is_generated_relation_getter(g, &field.predicate))
        {
            return refuse(format!(
                "a test of the link of {}, which is not stored as a link",
                field.name
            ));
        }
        let predicate = iri(&field.predicate)?;
        let (from, to) = if field.reverse {
            (member, holder)
        } else {
            (holder, member)
        };
        let reifier = self.fresh("pr");
        let mut pattern = format!("{reifier} rdf:reifies <<( {from} {predicate} {to} )>> .");
        let mut tests = Vec::new();
        if let Some(author) = &test.author {
            let a = self.fresh("pa");
            pattern.push_str(&format!(" {reifier} ad4m:author {a} ."));
            tests.push(self.author_test(&a, author));
        }
        if let Some(at) = &test.at {
            let time = self.fresh("pt");
            pattern.push_str(&format!(" {reifier} ad4m:timestamp {time} ."));
            tests.push(self.time_test(&time, at)?);
        }
        if field.local {
            pattern = format!("GRAPH <{LOCAL_LINKS}> {{ {pattern} }}");
        }
        if !tests.is_empty() {
            pattern.push_str(&format!(" FILTER({})", tests.join(" && ")));
        }
        Ok(pattern)
    }

    /// The expression that the time `v` of a link passes `filter`.
    pub(super) fn time_test(&self, v: &str, filter: &Filter) -> Result<String, Error> {
        match filter {
            Filter::And { and } => {
                let parts = and
                    .iter()
                    .map(|f| self.time_test(v, f))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(if parts.is_empty() {
                    "true".to_string()
                } else {
                    format!("({})", parts.join(" && "))
                })
            }
            Filter::Leaf { op, value, .. } => {
                let items = match value {
                    Value::Array(items) => items.iter().collect(),
                    one => vec![one],
                };
                let tests = items
                    .into_iter()
                    .map(|x| self.test(v, *op, false, x, true, false))
                    .collect::<Result<Vec<_>, _>>()?;
                let test = any(tests);
                Ok(if matches!(op, Op::Ne | Op::Nin) {
                    format!("!({test})")
                } else {
                    test
                })
            }
            _ => refuse("this condition on the timestamp of a link"),
        }
    }
}

/// The pattern that binds `t` to the `since` of the class of `shape` for `s`: the time the type
/// index gives a member, which is also the time the scope index orders by. `None` for a class
/// the type index does not serve, or whose `since` predicate cannot be written as an IRI.
pub(crate) fn since_pattern(shape: &ReadShape, s: &str, t: &str) -> Option<String> {
    if shape.member != Membership::Type {
        return None;
    }
    let predicate =
        crate::perspectives::sparql_store::type_index::since_predicate(&shape.class_iri);
    is_iri_text(&predicate).then(|| format!("GRAPH derived:all {{ {s} <{predicate}> {t} }}"))
}
