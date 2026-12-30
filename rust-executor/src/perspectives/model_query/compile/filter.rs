//! A `where`: a [`Filter`] over the instances of a class becomes a SPARQL expression.

use super::*;

impl Compiler<'_> {
    pub(super) fn equals(
        &self,
        v: &str,
        value: &Value,
        time: bool,
        as_text: bool,
    ) -> Result<String, Error> {
        let plain = |x: &Value| match x {
            Value::String(s) => s.clone(),
            other => other.to_string(),
        };
        if as_text {
            return Ok(format!("STR({v}) = {}", text(&plain(value))));
        }
        if time {
            if let Some(at) = instant(value) {
                return Ok(format!("{v} = {}", date_time(&at)));
            }
        }
        Ok(match value {
            Value::String(s) => format!(
                "((isIRI({v}) || DATATYPE({v}) = xsd:string) && STR({v}) = {})",
                text(s)
            ),
            Value::Number(n) => format!(
                "(isNumeric({v}) && {v} = {})",
                number(n.as_f64().unwrap_or(f64::NAN))?
            ),
            other => format!(
                "(DATATYPE({v}) = xsd:boolean && STR({v}) = \"{}\")",
                plain(other)
            ),
        })
    }

    pub(super) fn test(
        &self,
        v: &str,
        op: Op,
        case_sensitive: bool,
        value: &Value,
        time: bool,
        as_text: bool,
    ) -> Result<String, Error> {
        match op {
            Op::Eq | Op::Ne | Op::In | Op::Nin => self.equals(v, value, time, as_text),
            Op::Lt | Op::Lte | Op::Gt | Op::Gte => {
                let s = sign(op);
                if time {
                    if let Some(at) = instant(value) {
                        return Ok(format!("{v} {s} {}", date_time(&at)));
                    }
                    let shown = match value {
                        Value::String(x) => x.clone(),
                        other => other.to_string(),
                    };
                    return Ok(format!("STR({v}) {s} {}", text(&shown)));
                }
                match value {
                    Value::String(x) => Ok(format!(
                        "(DATATYPE({v}) = xsd:string && STR({v}) {s} {})",
                        text(x)
                    )),
                    Value::Number(n) => {
                        let n = number(n.as_f64().unwrap_or(f64::NAN))?;
                        Ok(if as_text {
                            format!("xsd:double(STR({v})) {s} {n}")
                        } else {
                            format!("(isNumeric({v}) && {v} {s} {n})")
                        })
                    }
                    _ => Ok("false".to_string()),
                }
            }
            Op::Contains | Op::StartsWith | Op::EndsWith => {
                let needle = match value {
                    Value::String(x) => x.clone(),
                    other => other.to_string(),
                };
                let (a, b) = if case_sensitive {
                    (format!("STR({v})"), text(&needle))
                } else {
                    (format!("LCASE(STR({v}))"), text(&needle.to_lowercase()))
                };
                let function = match op {
                    Op::Contains => "CONTAINS",
                    Op::StartsWith => "STRSTARTS",
                    _ => "STRENDS",
                };
                let object = format!(
                    "isLiteral({v}) && DATATYPE({v}) = rdf:JSON && STRSTARTS(STR({v}), \"{{\")"
                );
                Ok(format!("(!({object}) && {function}({a}, {b}))"))
            }
            Op::Exists => refuse("the operator exists here"),
        }
    }

    pub(super) fn id_leaf(
        &self,
        s: &str,
        op: Op,
        value: &Value,
        case_sensitive: bool,
    ) -> Result<String, Error> {
        let list: Vec<Value> = match value {
            Value::Array(a) => a.clone(),
            other => vec![other.clone()],
        };
        let equal = any(list
            .iter()
            .filter_map(|x| x.as_str())
            .map(|x| {
                if is_iri_text(x) {
                    format!("{s} = <{x}>")
                } else {
                    format!("STR({s}) = {}", text(x))
                }
            })
            .collect());
        Ok(match op {
            Op::Eq | Op::In => equal,
            Op::Ne | Op::Nin => format!("(!{equal})"),
            Op::Exists => (if *value == Value::Bool(false) {
                "false"
            } else {
                "true"
            })
            .to_string(),
            Op::Contains | Op::StartsWith | Op::EndsWith => self.test(
                s,
                op,
                case_sensitive,
                list.first().unwrap_or(&Value::Null),
                false,
                false,
            )?,
            _ => format!(
                "STR({s}) {} {}",
                sign(op),
                text(list.first().and_then(|x| x.as_str()).unwrap_or(""))
            ),
        })
    }

    /// The pattern that binds a value of the field `name` of `s`: a link of a property, or the
    /// provenance of `createdAt`, `updatedAt` or `author`. `None` for the id, which needs none.
    fn value_of<'s>(
        &mut self,
        shape: &'s ReadShape,
        s: &str,
        name: &str,
        author: Option<&AuthorTest>,
    ) -> Result<Option<ValueOf<'s>>, Error> {
        let field = shape.field(name);
        if author.is_some_and(|a| !a.beside)
            && match field {
                Some(f) => f.getter.is_some(),
                None => name == "id" || is_time_field(name),
            }
        {
            return refuse(format!(
                "an `author` condition on {}.{name}, which is not a property stored as a link",
                shape.name
            ));
        }
        if name == "id" && field.is_none() {
            return Ok(None);
        }
        let time = field.is_none() && is_time_field(name) && name != "author";
        let v = self.fresh("v");
        let as_text = field.is_some_and(|f| f.resolve_language);
        let pattern = if let Some(f) = field {
            if as_text {
                let stored = self.fresh("stored");
                format!(
                    "{} BIND({EXPRESSION_DATA}({stored}) AS {v})",
                    self.link(f, s, &stored, "", author)?
                )
            } else {
                self.link(f, s, &v, "", author)?
            }
        } else if is_time_field(name) {
            self.provenance(shape, s, &v, name)?
        } else {
            "FILTER(false)".to_string()
        };
        Ok(Some(ValueOf {
            field,
            v,
            pattern,
            time,
            as_text,
        }))
    }

    /// The expression that one value of a field passes every leaf of `leaves` (a
    /// [`Filter::OneLink`]): bounds or a `contains` on that field, with one author condition.
    fn one_link(&mut self, shape: &ReadShape, s: &str, leaves: &[Filter]) -> Result<String, Error> {
        let mut parts: Vec<(&str, Op, &Value, bool, Option<&AuthorTest>)> = Vec::new();
        for f in leaves {
            let Filter::Leaf {
                field,
                op,
                value,
                case_sensitive,
                author,
            } = f
            else {
                return refuse("a oneLink that holds something other than leaves");
            };
            if matches!(op, Op::Eq | Op::Ne | Op::In | Op::Nin | Op::Exists) {
                return refuse(format!("the operator {op:?} in a oneLink"));
            }
            if parts
                .first()
                .is_some_and(|p| p.0 != field.as_str() || p.4 != author.as_ref())
            {
                return refuse("a oneLink over two fields or two author conditions");
            }
            parts.push((
                field,
                *op,
                value,
                *case_sensitive == Some(true),
                author.as_ref(),
            ));
        }
        let Some(&(name, _, _, _, author)) = parts.first() else {
            return Ok("true".to_string());
        };
        if parts.iter().any(|p| p.2.is_null()) {
            return Ok("false".to_string());
        }
        let Some(read) = self.value_of(shape, s, name, author)? else {
            let tests = parts
                .iter()
                .map(|p| self.id_leaf(s, p.1, p.2, p.3))
                .collect::<Result<Vec<_>, _>>()?;
            return Ok(format!("({})", tests.join(" && ")));
        };
        let mut tests = vec![format!("STR({}) != \"\"", read.v)];
        for &(_, op, value, case_sensitive, _) in &parts {
            tests.push(self.test(&read.v, op, case_sensitive, value, read.time, read.as_text)?);
        }
        Ok(format!(
            "EXISTS {{ {} FILTER({}) }}",
            read.pattern,
            tests.join(" && ")
        ))
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn leaf(
        &mut self,
        shape: &ReadShape,
        s: &str,
        name: &str,
        op: Op,
        value: &Value,
        case_sensitive: bool,
        author: Option<&AuthorTest>,
    ) -> Result<String, Error> {
        let ValueOf {
            field,
            v,
            pattern,
            time,
            as_text,
        } = match self.value_of(shape, s, name, author)? {
            Some(read) => read,
            None => return self.id_leaf(s, op, value, case_sensitive),
        };
        let present = format!("EXISTS {{ {pattern} FILTER(STR({v}) != \"\") }}");
        let absent = format!("(!{present})");
        // Several links can share the first instant of an instance, so it can have several
        // authors. A condition on `author` holds when each of them meets it, and a negated one
        // when none of them is excluded, so a tie never admits an instance.
        let tied = field.is_none() && name == "author";
        let matching = |this: &Self, list: &[&Value], each: bool| -> Result<String, Error> {
            if list.is_empty() {
                return Ok("false".to_string());
            }
            let tests = any(list
                .iter()
                .map(|x| this.test(&v, op, case_sensitive, x, time, as_text))
                .collect::<Result<Vec<_>, _>>()?);
            let some = format!("EXISTS {{ {pattern} FILTER(STR({v}) != \"\" && {tests}) }}");
            Ok(if each && tied {
                format!("({some} && !EXISTS {{ {pattern} FILTER(!({tests})) }})")
            } else {
                some
            })
        };
        Ok(match op {
            Op::Exists => {
                if *value == Value::Bool(false) {
                    absent
                } else {
                    present
                }
            }
            Op::Eq => {
                if value.is_null() {
                    absent
                } else {
                    matching(self, &[value], true)?
                }
            }
            Op::Ne => {
                if value.is_null() {
                    present
                } else {
                    format!("({present} && !{})", matching(self, &[value], false)?)
                }
            }
            Op::In | Op::Nin => {
                let Value::Array(list) = value else {
                    return refuse(format!("the operator {op:?} needs a list"));
                };
                let known: Vec<&Value> = list.iter().filter(|x| !x.is_null()).collect();
                if op == Op::In {
                    let mut tests = vec![matching(self, &known, true)?];
                    if known.len() < list.len() {
                        tests.push(absent);
                    }
                    any(tests)
                } else {
                    format!("({present} && !{})", matching(self, &known, false)?)
                }
            }
            _ => {
                if value.is_null() {
                    "false".to_string()
                } else {
                    matching(self, &[value], true)?
                }
            }
        })
    }

    /// The SPARQL boolean expression that says whether `s` matches `filter`.
    pub(super) fn filter(
        &mut self,
        shape: &ReadShape,
        s: &str,
        filter: &Filter,
    ) -> Result<String, Error> {
        match filter {
            Filter::And { and } => {
                if and.is_empty() {
                    return Ok("true".to_string());
                }
                let parts = and
                    .iter()
                    .map(|f| self.filter(shape, s, f))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(format!("({})", parts.join(" && ")))
            }
            Filter::Or { or } => {
                let parts = or
                    .iter()
                    .map(|f| self.filter(shape, s, f))
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(any(parts))
            }
            Filter::Not { not } => Ok(format!("(!{})", self.filter(shape, s, not)?)),
            Filter::OneLink { one_link } => self.one_link(shape, s, one_link),
            Filter::Rel {
                rel,
                op,
                where_filter,
                author,
            } => {
                let Some(field) = shape.field(rel) else {
                    return Ok(if *op == Quantifier::None {
                        "true"
                    } else {
                        "false"
                    }
                    .to_string());
                };
                if !field.relation {
                    return refuse(format!("{}.{rel} is not a relation", shape.name));
                }
                let member = self.fresh("m");
                let mut inner = String::new();
                if let Some(w) = where_filter {
                    let target = field
                        .target
                        .as_deref()
                        .and_then(|t| self.shapes.get(t))
                        .cloned();
                    let Some(target) = target else {
                        return refuse(format!(
                            "a nested where over {}.{rel}, which names no target class",
                            shape.name
                        ));
                    };
                    inner = format!(" FILTER({})", self.filter(&target, &member, w)?);
                }
                let exists = format!(
                    "EXISTS {{ {}{inner} }}",
                    self.link(field, s, &member, "", author.as_ref())?
                );
                Ok(if *op == Quantifier::None {
                    format!("(!{exists})")
                } else {
                    exists
                })
            }
            Filter::Leaf {
                field,
                op,
                value,
                case_sensitive,
                author,
            } => self.leaf(
                shape,
                s,
                field,
                *op,
                value,
                *case_sensitive == Some(true),
                author.as_ref(),
            ),
        }
    }
}

/// Whether every class answers `name`.
pub(super) fn is_universal(name: &str) -> bool {
    matches!(
        name,
        "id" | "author" | "createdAt" | "updatedAt" | "timestamp"
    )
}

/// Whether `filter` tests the ids of the instances and nothing else.
pub(super) fn only_ids(filter: &Filter) -> bool {
    filter_fields(filter).iter().all(|n| n == "id")
}

/// The fields that a filter names.
pub(super) fn filter_fields(filter: &Filter) -> Vec<String> {
    match filter {
        Filter::And { and } => and.iter().flat_map(filter_fields).collect(),
        Filter::Or { or } => or.iter().flat_map(filter_fields).collect(),
        Filter::Not { not } => filter_fields(not),
        Filter::OneLink { one_link } => one_link.iter().flat_map(filter_fields).collect(),
        Filter::Rel { rel, .. } => vec![rel.clone()],
        Filter::Leaf { field, .. } => vec![field.clone()],
    }
}

/// A value of a field, the pattern that binds it, and how to compare it.
struct ValueOf<'s> {
    field: Option<&'s ReadField>,
    /// The variable that holds the value.
    v: String,
    pattern: String,
    /// Whether the value is an instant (`createdAt`, `updatedAt`).
    time: bool,
    /// Whether the value is compared as the text of its expression.
    as_text: bool,
}
