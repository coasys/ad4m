//! The includes and the counts: one `LATERAL` branch for the members of each parent, and one for
//! each count over a relation.

use super::*;

impl Compiler<'_> {
    /// The branches of the includes of `holder`'s members.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn includes(
        &mut self,
        chain: &Chain,
        single_holder: bool,
        holders: &[Arc<ReadShape>],
        parent: &str,
        include: &IncludeMap,
        plan: &mut RowPlan,
        branches: &mut Vec<String>,
        orders: &mut Vec<String>,
    ) -> Result<(), Error> {
        let _ = single_holder;
        for (key, spec) in include {
            let relation = spec.over.clone().unwrap_or_else(|| key.clone());
            // A holder with the relation: one branch for each class that declares it.
            let declaring: Vec<Arc<ReadShape>> = holders
                .iter()
                .filter(|h| {
                    h.field(&relation)
                        .is_some_and(|f| f.relation || (spec.over.is_some() && f.projectable()))
                })
                .cloned()
                .collect();
            let candidates: Vec<Arc<ReadShape>> = if holders.is_empty() {
                self.shapes
                    .all()
                    .filter(|h| {
                        h.field(&relation)
                            .is_some_and(|f| f.relation || (spec.over.is_some() && f.projectable()))
                    })
                    .cloned()
                    .collect()
            } else {
                declaring
            };
            let path = if parent.is_empty() {
                key.clone()
            } else {
                format!("{parent}/{key}")
            };
            let mut seen_fields: Vec<String> = Vec::new();
            for holder in candidates {
                let field = holder.field(&relation).expect("a declaring class").clone();
                let target = field
                    .target
                    .as_deref()
                    .or(spec.target.as_deref())
                    .and_then(|t| self.shapes.get(t))
                    .cloned();
                let polymorphic = target.is_none()
                    || target.as_ref().is_some_and(|t| t.is_abstract)
                    || spec
                        .polymorphic
                        .unwrap_or(spec.target.is_none() && (field.polymorphic || field.untyped));
                let guard = if holders.is_empty() {
                    format!("{} ", self.class_test(&chain.node, &holder.class_iri))
                } else {
                    String::new()
                };
                let idx = self.counter;
                self.counter += 1;
                let member = format!("?_m{idx}");
                let prefix = format!("i{idx}");
                // The members of each parent, with the keys of the sort.
                let members: Vec<Arc<ReadShape>> = match (&target, polymorphic) {
                    (Some(t), false) => vec![t.clone()],
                    _ => Vec::new(),
                };
                let link = if spec.transitive {
                    self.link(&field, &chain.node, &member, "+", None)?
                } else {
                    self.link_plain(&field, &chain.node, &member)?
                };
                let mut inner_lines = vec![link];
                if let Some(test) = &spec.linked {
                    inner_lines.push(self.link_test(&field, &chain.node, &member, test)?);
                }
                let mut selects: Vec<String> = Vec::new();
                let mut order_terms: Vec<String> = Vec::new();
                let sort_shapes: Vec<Arc<ReadShape>> =
                    if let Some(t) = target.as_ref().filter(|_| !polymorphic) {
                        vec![t.clone()]
                    } else {
                        // The classes that declare what the filter and the sort name.
                        let named = spec.filter.as_ref().map(filter_fields).unwrap_or_default();
                        self.shapes
                            .all()
                            .filter(|s| {
                                named
                                    .iter()
                                    .all(|n| is_universal(n) || s.field(n).is_some())
                            })
                            .cloned()
                            .collect()
                    };
                // Members ordered by their ids need no class.
                let by_id = spec.filter.is_none()
                    && spec.aggregate.is_empty()
                    && !spec.sort.is_empty()
                    && spec.sort.iter().all(|k| k.by == "id");
                if by_id {
                    for key in &spec.sort {
                        let dir = if key.dir == Dir::Desc { "DESC" } else { "ASC" };
                        order_terms.push(format!("{dir}({member})"));
                    }
                }
                // Nor do members filtered by their ids, where no class is asked of them.
                let id_test = spec
                    .filter
                    .as_ref()
                    .filter(|f| polymorphic && spec.aggregate.is_empty() && only_ids(f))
                    .filter(|_| spec.sort.iter().all(|k| k.by == "id"));
                if let Some(f) = id_test {
                    inner_lines.push(format!("FILTER({})", self.filter(&holder, &member, f)?));
                    for key in &spec.sort {
                        let dir = if key.dir == Dir::Desc { "DESC" } else { "ASC" };
                        order_terms.push(format!("{dir}({member})"));
                    }
                }
                let needs_shape =
                    !by_id && id_test.is_none() && (spec.filter.is_some() || !spec.sort.is_empty());
                if needs_shape {
                    if sort_shapes.is_empty() {
                        inner_lines.push("FILTER(false)".to_string());
                    } else {
                        let cond = self.member_condition(
                            &sort_shapes,
                            &member,
                            spec.filter.as_ref(),
                            &spec.sort,
                            &spec.aggregate,
                            &prefix,
                            &mut selects,
                            &mut order_terms,
                        )?;
                        inner_lines.push(cond);
                    }
                } else if let Some(t) = &target {
                    if !polymorphic && t.member.tests_class() {
                        inner_lines.push(self.class_test(&member, &t.class_iri));
                    }
                }
                let _ = members;
                let parent_var = chain.node.clone();
                let (page_limit, page_offset) = spec
                    .page
                    .as_ref()
                    .map(|p| (p.limit, p.offset))
                    .unwrap_or((None, None));
                let (limit, offset) = if spec.first {
                    (Some(1), page_offset)
                } else {
                    (page_limit, page_offset)
                };
                // A to-one relation holds its latest link; a list keeps its oldest first.
                let (best, direction) = if field.collection {
                    ("MIN", "ASC")
                } else {
                    ("MAX", "DESC")
                };
                let order = if order_terms.is_empty() && spec.transitive {
                    format!("ASC({member})")
                } else if order_terms.is_empty() {
                    // The members in the order of their links.
                    let lt = format!("?{prefix}_lt");
                    selects.push(format!("({best}(?_lt{idx}) AS {lt})"));
                    inner_lines.push(self.link_time(
                        &field,
                        &chain.node,
                        &member,
                        &format!("?_lt{idx}"),
                    )?);
                    format!("{direction}({lt}) ASC({member})")
                } else {
                    format!("{} ASC({member})", order_terms.join(" "))
                };
                // `?_u`, the parent, is projected so the sub-select sees its binding.
                let select = format!("SELECT {parent_var} {member} {}", selects.join(" "));
                let sub = format!(
                    "LATERAL {{ {select} WHERE {{ {} }} GROUP BY {parent_var} {member} ORDER BY {order}{} }}",
                    inner_lines.join(" "),
                    Self::page_clause(limit, offset)
                );
                let node_chain = Chain {
                    lines: format!("{} {guard}{sub}", chain.lines),
                    node: member.clone(),
                };
                let target_classes: Vec<Arc<ReadShape>> = if polymorphic {
                    Vec::new()
                } else {
                    target.iter().cloned().collect()
                };
                let fields = if spec.ids {
                    String::new()
                } else {
                    self.fields(
                        &member,
                        Some(&target_classes)
                            .filter(|c| !c.is_empty())
                            .map(|v| v.as_slice()),
                        spec.select.as_deref(),
                        &spec.include,
                    )?
                };
                // The rows come in the order of the members under each parent.
                if order_terms.is_empty() && spec.transitive {
                    orders.push(format!("ASC({member})"));
                } else if order_terms.is_empty() {
                    orders.push(format!("{direction}(?{prefix}_lt)"));
                } else {
                    orders.extend(order_terms.iter().cloned());
                }
                let body = if fields.is_empty() {
                    "{ BIND(\"f\" AS ?_side) FILTER(false) }".to_string()
                } else {
                    fields
                };
                // The rows of the member: its place under the parent, and its links.
                let row = format!(
                    "{{ {} BIND(\"{path}\" AS ?_path) BIND({parent_var} AS ?_u) BIND({member} AS ?_n) BIND(\"m\" AS ?_side) }}\nUNION\n{{ {} BIND(\"{path}\" AS ?_path) BIND({parent_var} AS ?_u) BIND({member} AS ?_n) {body} }}",
                    node_chain.lines, node_chain.lines
                );
                branches.push(row);
                if !seen_fields.contains(&holder.class_iri) {
                    seen_fields.push(holder.class_iri.clone());
                }
                plan.includes.push(IncludePlan {
                    parent: parent.to_string(),
                    key: key.clone(),
                    spec: spec.clone(),
                    field: field.clone(),
                    target: target.clone(),
                    polymorphic,
                    holder: Some(holder.clone()),
                });
                let nested_holders: Vec<Arc<ReadShape>> = target_classes.clone();
                if !spec.include.is_empty() {
                    self.includes(
                        &node_chain,
                        false,
                        &nested_holders,
                        &path,
                        &spec.include,
                        plan,
                        branches,
                        orders,
                    )?;
                }
                self.counts(
                    &node_chain,
                    &path,
                    &spec.aggregate,
                    &nested_holders,
                    plan,
                    branches,
                )?;
            }
        }
        Ok(())
    }

    /// The condition that `member` is an instance of one of `shapes`, matches `filter`, and the
    /// keys of `sort`.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn member_condition(
        &mut self,
        shapes: &[Arc<ReadShape>],
        member: &str,
        filter: Option<&Filter>,
        sort: &[SortKey],
        aggregates: &[Aggregation],
        prefix: &str,
        selects: &mut Vec<String>,
        orders: &mut Vec<String>,
    ) -> Result<String, Error> {
        let mut branches: Vec<String> = Vec::new();
        for (rank, shape) in shapes.iter().enumerate() {
            let mut lines = vec![self.member(shape, member)?];
            for (i, key) in sort.iter().enumerate() {
                let (pattern, select, order) = self.sort_key(shape, key, i, aggregates, prefix)?;
                if !pattern.is_empty() {
                    lines.push(pattern.replace("?s", member));
                }
                if !select.is_empty() && !selects.contains(&select) {
                    selects.push(select.replace("?s", member));
                }
                if rank == 0 {
                    orders.push(order.replace("(?s)", &format!("({member})")));
                }
            }
            if let Some(f) = filter {
                lines.push(format!("FILTER({})", self.filter(shape, member, f)?));
            }
            branches.push(lines.join(" "));
        }
        Ok(if branches.len() == 1 {
            branches.remove(0)
        } else {
            branches
                .iter()
                .map(|b| format!("{{ {b} }}"))
                .collect::<Vec<_>>()
                .join(" UNION ")
        })
    }

    /// The branches that count the members of a relation for each node.
    pub(super) fn counts(
        &mut self,
        chain: &Chain,
        path: &str,
        aggregates: &[Aggregation],
        holders: &[Arc<ReadShape>],
        plan: &mut RowPlan,
        branches: &mut Vec<String>,
    ) -> Result<(), Error> {
        for aggregate in aggregates {
            let candidates: Vec<Arc<ReadShape>> = if holders.is_empty() {
                self.shapes
                    .all()
                    .filter(|h| h.field(&aggregate.over).is_some_and(|f| f.projectable()))
                    .cloned()
                    .collect()
            } else {
                holders
                    .iter()
                    .filter(|h| h.field(&aggregate.over).is_some_and(|f| f.projectable()))
                    .cloned()
                    .collect()
            };
            plan.counts.push(CountPlan {
                path: path.to_string(),
                alias: aggregate.r#as.clone(),
                over: aggregate.over.clone(),
            });
            for holder in candidates {
                let field = holder
                    .field(&aggregate.over)
                    .expect("a declaring class")
                    .clone();
                let m = self.fresh("cm");
                let link = self.current_link(
                    &field,
                    &chain.node,
                    &m,
                    if aggregate.transitive { "+" } else { "" },
                )?;
                let linked = match &aggregate.linked {
                    Some(test) => format!(" {}", self.link_test(&field, &chain.node, &m, test)?),
                    None => String::new(),
                };
                let test = match &aggregate.filter {
                    // The ids of the members need no class.
                    Some(f) if only_ids(f) => format!(" FILTER({})", self.filter(&holder, &m, f)?),
                    Some(f) => {
                        let target = match aggregate.target.as_deref() {
                            Some(t) if field.target.is_none() => {
                                self.shapes.get(t).cloned().map_or_else(
                                    || {
                                        refuse(format!(
                                            "a filtered count over {} of {t}, which is no class of the perspective",
                                            field.name
                                        ))
                                    },
                                    Ok,
                                )?
                            }
                            _ => self.target_of(&field)?,
                        };
                        format!(" FILTER({})", self.filter(&target, &m, f)?)
                    }
                    None => String::new(),
                };
                let guard = if holders.is_empty() {
                    format!("{} ", self.class_test(&chain.node, &holder.class_iri))
                } else {
                    String::new()
                };
                let node = &chain.node;
                branches.push(format!(
                    "{{ {} {guard}LATERAL {{ SELECT {node} (COUNT(DISTINCT {m}) AS ?_cnt) WHERE {{ {link}{linked}{test} }} GROUP BY {node} }} BIND(\"{path}\" AS ?_path) BIND({node} AS ?_n) BIND({} AS ?_alias) BIND(\"n\" AS ?_side) }}",
                    chain.lines,
                    text(&aggregate.r#as)
                ));
            }
        }
        Ok(())
    }
}
