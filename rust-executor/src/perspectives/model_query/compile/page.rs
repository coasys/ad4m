//! The page: the sub-select of the instance ids (membership, walk, filter, order, `LIMIT`) and
//! the total, and the query that wraps them.

use super::*;

impl Compiler<'_> {
    /// The patterns, the aggregate and the order term of one sort key.
    pub(super) fn sort_key(
        &mut self,
        shape: &ReadShape,
        sort: &SortKey,
        i: usize,
        aggregates: &[Aggregation],
        prefix: &str,
    ) -> Result<(String, String, String), Error> {
        let dir = if sort.dir == Dir::Desc { "DESC" } else { "ASC" };
        if sort.by == "id" {
            return Ok((String::new(), String::new(), format!("{dir}(?s)")));
        }
        let v = format!("?_{prefix}s{i}");
        let key = format!("?_{prefix}k{i}");
        let best = if sort.dir == Dir::Desc { "MAX" } else { "MIN" };
        let (present, absent) = if sort.nulls == Some(Nulls::First) {
            (1, 0)
        } else {
            (0, 1)
        };
        let order = format!(
            "ASC(IF(BOUND({key}) && STR({key}) != \"\", {present}, {absent})) {dir}({key})"
        );

        if let Some(aggregate) = aggregates.iter().find(|a| a.r#as == sort.by) {
            let field = shape.field(&aggregate.over);
            let mut pattern = String::new();
            if let Some(field) = field {
                let test = match &aggregate.filter {
                    Some(f) => {
                        let target = self.target_of(field)?;
                        format!(" FILTER({})", self.filter(&target, &v, f)?)
                    }
                    None => String::new(),
                };
                let link = self.current_link(
                    field,
                    "?s",
                    &v,
                    if aggregate.transitive { "+" } else { "" },
                )?;
                pattern = format!("OPTIONAL {{ {link}{test} }}");
            }
            return Ok((
                pattern,
                format!("(COUNT(DISTINCT {v}) AS {key})"),
                format!("{dir}({key})"),
            ));
        }

        let mut parts = sort.by.split('.');
        let first = parts.next().unwrap_or("");
        let rest: Vec<&str> = parts.collect();
        let field = shape.field(first);
        if field.is_none() && is_time_field(first) {
            let agg = if first == "updatedAt" { "MAX" } else { "MIN" };
            let found = if first == "author" {
                self.provenance(shape, "?s", &v, first)?
            } else {
                let marked = first != "updatedAt" && !self.union;
                self.timed(shape, "?s", &v, marked, None)?
            };
            return Ok((
                format!("OPTIONAL {{ {found} }}"),
                format!("({agg}({v}) AS {key})"),
                order,
            ));
        }
        let mut pattern = String::new();
        if let Some(field) = field {
            let mut at = field.clone();
            let mut from = "?s".to_string();
            let mut steps: Vec<String> = Vec::new();
            for (depth, name) in rest.iter().enumerate() {
                let Some(target) = at
                    .target
                    .as_deref()
                    .and_then(|t| self.shapes.get(t))
                    .cloned()
                else {
                    return refuse(format!(
                        "a sort by {} through a relation that names no target class",
                        sort.by
                    ));
                };
                let hop = format!("?_{prefix}h{i}_{depth}");
                steps.push(self.hop_link(&at, &from, &hop)?);
                from = hop;
                match target.field(name) {
                    Some(next) => at = next.clone(),
                    None => {
                        return Ok((String::new(), format!("(SAMPLE({v}) AS {key})"), order));
                    }
                }
            }
            let through = !rest.is_empty();
            if !at.resolve_language {
                steps.push(if through {
                    self.hop_link(&at, &from, &v)?
                } else {
                    self.current_link(&at, &from, &v, "")?
                });
            } else {
                let (stored, data) = (self.fresh("stored"), self.fresh("data"));
                steps.push(if through {
                    self.hop_link(&at, &from, &stored)?
                } else {
                    self.current_link(&at, &from, &stored, "")?
                });
                steps.push(format!(
                    "BIND(STR({EXPRESSION_DATA}({stored})) AS {data}) BIND(COALESCE(xsd:double({data}), xsd:dateTime({data}), {data}) AS {v})"
                ));
            }
            pattern = if at.getter.is_some() {
                // A getter reads the instance it is given: the left side hands it `?s`.
                format!("LATERAL {{ OPTIONAL {{ {} }} }}", steps.join(" "))
            } else {
                format!("OPTIONAL {{ {} }}", steps.join(" "))
            };
        }
        Ok((pattern, format!("({best}({v}) AS {key})"), order))
    }

    pub(super) fn step(&self, walk: &Walk, from: &str) -> Result<String, Error> {
        let path = if walk.transitive
            && walk.levels.is_none()
            && walk.max_depth.is_none()
            && is_path(walk)
        {
            "+"
        } else {
            ""
        };
        let mut branches = Vec::new();
        for edge in &walk.edges {
            // An edge that cannot be written names no link of the store.
            if !is_iri_text(&edge.predicate) {
                continue;
            }
            let predicate = format!("{}{path}", iri(&edge.predicate)?);
            let link = if walk.inbound {
                format!("?s {predicate} {from} .")
            } else {
                format!("{from} {predicate} ?s .")
            };
            branches.push(match &edge.holder {
                None => link,
                Some(holder) => {
                    let holder_var = if walk.inbound { "?s" } else { from };
                    let test = super::super::membership::holder_test(
                        holder,
                        holder_var,
                        self.dataset.local_only,
                    );
                    format!("{link}{test}")
                }
            });
        }
        Ok(if branches.is_empty() {
            "FILTER(false)".to_string()
        } else if branches.len() == 1 {
            branches.remove(0)
        } else {
            format!("{{ {} }}", branches.join(" } UNION { "))
        })
    }

    pub(super) fn walk_pattern(
        &self,
        walk: &Walk,
        anchor: Option<&str>,
    ) -> Result<Vec<String>, Error> {
        if let Some(a) = anchor {
            return Ok(vec![self.step(walk, a)?]);
        }
        if let [one] = walk.ids.as_slice() {
            if is_iri_text(one) {
                return Ok(vec![self.step(walk, &iri(one)?)?]);
            }
        }
        Ok(vec![
            crate::perspectives::model_query::utils::binding_values_or_str_filter("_a", &walk.ids),
            self.step(walk, "?_a")?,
        ])
    }

    /// The parts of the id query. `anchor` names the bound anchor of a step; `parent` the bound
    /// holder of a relation (`?s` is then the member); `exclude` names instances not to answer.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn parts(
        &mut self,
        shapes: &[Arc<ReadShape>],
        ids: Option<&[String]>,
        walk: Option<&Walk>,
        filter: Option<&Filter>,
        sort: &[SortKey],
        aggregates: &[Aggregation],
        anchor: Option<&str>,
        prefix: &str,
    ) -> Result<Parts, Error> {
        let only = if sort.len() == 1 { sort.first() } else { None };
        // A union orders by the first link of each instance, not by the link that marks it.
        let by_time = !self.union
            && only.is_some_and(|o| {
                o.by == "createdAt"
                    && o.nulls.is_none()
                    && shapes.iter().all(|s| {
                        (s.flag.is_some() || s.probe.is_some()) && s.field("createdAt").is_none()
                    })
            });
        let mut selects: Vec<String> = Vec::new();
        let mut orders: Vec<String> = Vec::new();
        let mut branches: Vec<String> = Vec::new();
        for (rank, shape) in shapes.iter().enumerate() {
            let mut lines: Vec<String> = Vec::new();
            let pinned = ids.filter(|ids| ids.iter().all(|id| is_iri_text(id)));
            if let Some(ids) = pinned {
                lines.push(crate::perspectives::model_query::utils::values_or_str_filter("s", ids));
            }
            lines.push(self.member(shape, "?s")?);
            if let (None, Some(ids)) = (pinned, ids) {
                lines.push(crate::perspectives::model_query::utils::values_or_str_filter("s", ids));
            }
            if let Some(walk) = walk {
                lines.extend(self.walk_pattern(walk, anchor)?);
                if walk.transitive {
                    lines.extend(crate::perspectives::model_query::utils::not_in_filter(
                        "s", &walk.ids,
                    ));
                }
            }
            if by_time {
                let o = only.expect("by_time has a key");
                lines.push(self.timed(shape, "?s", "?t", true, None)?);
                let select = "(MIN(?t) AS ?c)".to_string();
                if !selects.contains(&select) {
                    selects.push(select);
                }
                if rank == 0 {
                    orders.push(
                        if o.dir == Dir::Desc {
                            "DESC(?c)"
                        } else {
                            "ASC(?c)"
                        }
                        .to_string(),
                    );
                }
            } else {
                for (i, key) in sort.iter().enumerate() {
                    let (pattern, select, order) =
                        self.sort_key(shape, key, i, aggregates, prefix)?;
                    if !pattern.is_empty() {
                        lines.push(pattern);
                    }
                    if !select.is_empty() && !selects.contains(&select) {
                        selects.push(select);
                    }
                    if rank == 0 {
                        orders.push(order);
                    }
                }
            }
            if let Some(f) = filter {
                lines.push(format!("FILTER({})", self.filter(shape, "?s", f)?));
            }
            if shapes.len() > 1 {
                lines.push(format!("BIND({rank} AS ?_rank)"));
            }
            branches.push(lines.join("\n  "));
        }
        if shapes.len() > 1 {
            selects.push("(MIN(?_rank) AS ?_class)".to_string());
        }
        orders.push("ASC(?s)".to_string());
        Ok(Parts {
            select: selects.join(" "),
            where_: if branches.len() == 1 {
                branches.remove(0)
            } else {
                branches
                    .iter()
                    .map(|b| format!("{{ {b} }}"))
                    .collect::<Vec<_>>()
                    .join("\n  UNION\n  ")
            },
            having: String::new(),
            order: orders.join(" "),
        })
    }

    pub(super) fn page_clause(limit: Option<usize>, offset: Option<usize>) -> String {
        let mut out = String::new();
        if let Some(l) = limit {
            out.push_str(&format!(" LIMIT {l}"));
        }
        if let Some(o) = offset.filter(|o| *o > 0) {
            out.push_str(&format!(" OFFSET {o}"));
        }
        out
    }

    pub(super) fn read(
        &mut self,
        classes: &[Arc<ReadShape>],
        query: &ReadQuery,
    ) -> Result<Compiled, Error> {
        let sort: Vec<SortKey> = if query.sort.is_empty() {
            vec![SortKey {
                by: "createdAt".into(),
                dir: Dir::Asc,
                nulls: None,
            }]
        } else {
            query.sort.clone()
        };
        let parts = self.parts(
            classes,
            query.ids.as_deref(),
            query.walk.as_ref(),
            query.filter.as_ref(),
            &sort,
            &query.aggregate,
            None,
            "",
        )?;
        let ranked = classes.len() > 1;
        let page = Self::page_clause(query.limit, query.offset);
        let mut plan = RowPlan {
            classes: classes.to_vec(),
            query: query.clone(),
            includes: Vec::new(),
            counts: Vec::new(),
            ranked,
        };

        let mut branches: Vec<String> = Vec::new();
        // The fields of the page itself.
        let root = Chain {
            lines: String::new(),
            node: "?s".to_string(),
        };
        branches.push(format!(
            "{{ BIND(\"\" AS ?_path) BIND(?s AS ?_n) {}\nUNION\n{{ BIND(\"m\" AS ?_side) }} }}",
            self.fields(
                &root.node,
                Some(classes),
                query.select.as_deref(),
                &query.include,
            )?
        ));
        let mut orders: Vec<String> = Vec::new();
        self.includes(
            &root,
            classes.len() == 1,
            classes,
            "",
            &query.include,
            &mut plan,
            &mut branches,
            &mut orders,
        )?;
        self.counts(
            &root,
            "",
            &query.aggregate,
            classes,
            &mut plan,
            &mut branches,
        )?;

        let outer_order = if orders.is_empty() {
            String::new()
        } else {
            format!(" {}", orders.join(" "))
        };
        let sparql = if query.count {
            self.with_total(classes, query, &parts, &branches, &page, &outer_order)?
        } else {
            format!(
                "{PREFIX_LINES}SELECT * WHERE {{\n{{ SELECT ?s {} WHERE {{\n  {}\n}}\nGROUP BY ?s\n{}ORDER BY {}{page} }}\nLATERAL {{ {} }}\n}}\nORDER BY {} ?_path ?_u{outer_order} ?_n",
                parts.select,
                parts.where_,
                parts.having,
                parts.order,
                branches.join("\nUNION\n"),
                parts.order,
            )
        };
        Ok(Compiled { sparql, plan })
    }

    /// The page query and the total together: rows are one `UNION` branch, the total another.
    pub(super) fn with_total(
        &mut self,
        classes: &[Arc<ReadShape>],
        query: &ReadQuery,
        parts: &Parts,
        branches: &[String],
        page: &str,
        outer_order: &str,
    ) -> Result<String, Error> {
        let counted = self.parts(
            classes,
            query.ids.as_deref(),
            query.walk.as_ref(),
            query.filter.as_ref(),
            &[],
            &query.aggregate,
            None,
            "",
        )?;
        Ok(format!(
            "{PREFIX_LINES}SELECT * WHERE {{\n{{ {{ SELECT ?s {} WHERE {{\n  {}\n}}\nGROUP BY ?s\n{}ORDER BY {}{page} }}\nLATERAL {{ {} }} }}\nUNION\n{{ SELECT (COUNT(DISTINCT ?s) AS ?_total) WHERE {{\n  {}\n}} }}\n}}\nORDER BY {} ?_path ?_u{outer_order} ?_n",
            parts.select,
            parts.where_,
            parts.having,
            parts.order,
            branches.join("\nUNION\n"),
            counted.where_,
            parts.order,
        ))
    }
}
