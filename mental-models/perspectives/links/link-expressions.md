# Links

A **link** (`Link`) is a triple of strings, usually URIs: `source`, optional `predicate`, `target`. A **link expression** (`LinkExpression`) is a link signed as an expression: it adds the author's DID, an RFC 3339 timestamp, a signature proof and a link status. A **literal target** (`literal:string:…`, `literal:number:…`, `literal:boolean:…`, `literal:json:…`) carries a value instead of an address.

**Why:** A link is the smallest signed statement an agent can make. One signature per link, not per perspective, lets links sync one by one through any link language, and every reader can still check each link. Values are encoded into the target string, so a link stays a plain triple on the wire. The store turns them back into typed RDF literals.

**Parent:** [Links and store](README.md)

<details><summary>How it works</summary>

1. A caller sends a `Link` (`perspective.addLink`). The executor expands the terms that the **prefix table** names (below). `Link::validate` refuses an empty source or target; it does not require URIs, so bare strings such as `"root"` are valid. `Link::normalize` turns an empty predicate into `None`.
2. `create_signed_link(link, context)` signs the normalized link as the agent in the caller's `AgentContext` (main agent or a managed agent; see [Signing and verification](../../agents/identity/signing-and-verification.md)). The result is a `LinkExpression`, with a `proof.anchor` when the agent's key is a device key ([Link verdicts](verdicts.md)).
3. On read the executor returns a `DecoratedLinkExpression`: the same fields plus `proof.valid` / `proof.invalid`, `verdict`, `person` and `status`.
4. The store computes the [link verdict](verdicts.md) on every insert (`LinkExpression::check_entered`) and stores it next to the link. It never trusts a verdict from the caller. A local write that is not `valid` is stored, not refused. SPARQL queries do not see it, model queries leave it out by default, and link queries return it unless it is `invalid`. A link that arrives from a neighbourhood with an `invalid` verdict is dropped before the store (`retain_ingestible`, [Link write path](write-path.md)).
5. `Literal` ([Literal expressions](../../languages/expressions/literals.md)) encodes a value as `literal:<type>:<percent-encoded value>`.

**The prefix table.** The executor expands these short forms to full IRIs:

| Prefix | IRI |
|---|---|
| `rdf:` | `http://www.w3.org/1999/02/22-rdf-syntax-ns#` |
| `rdfs:` | `http://www.w3.org/2000/01/rdf-schema#` |
| `sh:` | `http://www.w3.org/ns/shacl#` |
| `xsd:` | `http://www.w3.org/2001/XMLSchema#` |
| `prov:` | `http://www.w3.org/ns/prov#` |
| `ldp:` | `http://www.w3.org/ns/ldp#` |
| `ad4m:` | `ad4m://ontology/` |

- A term is expanded when it is exactly `<prefix>:<local>`, and the local name has only letters, digits, `_`, `-` and `.`. All other text stays, such as `literal:...`, `did:...`, `ad4m://...` and `http://...`.
- Writes: the source, predicate and target of a link that a client adds or updates, and of the links of a shape or flow. The expansion comes before the signature, so peers get full IRIs.
- Reads: the terms of a link query and the predicates of a model query. Each SPARQL query has these prefixes declared; its own `PREFIX` line replaces one.
- A link that arrives signed (from a peer, or `addLinkExpression`) is not changed. A removal names the stored link.

</details>

<details><summary>Where in the code</summary>

- [types/core.rs](../../../rust-executor/src/types/core.rs): `Link` (`validate`, `normalize`), `LinkExpression` (`check_entered`), `DecoratedLinkExpression`, `DecoratedExpressionProof`, `PerspectiveDiff`.
- [types/domain.rs](../../../rust-executor/src/types/domain.rs): `LinkInput`, `LinkExpressionInput`, `LinkQuery`, `LinkMutations`, `LinkStatus`, `DecoratedPerspectiveDiff`.
- [types/prefixes.rs](../../../rust-executor/src/types/prefixes.rs): `PREFIXES`, `expand`, `expand_link`, `sparql_parser`, `with_prefixes`.
- [agent/mod.rs](../../../rust-executor/src/agent/mod.rs): `create_signed_link`.
- [languages/literal.rs](../../../rust-executor/src/languages/literal.rs) and [core/src/Literal.ts](../../../core/src/Literal.ts): literal encoding.
- [perspectives/model_query/utils.rs](../../../rust-executor/src/perspectives/model_query/utils.rs): `parse_literal_value`, the literal decoder of model queries.
- SDK: [core/src/links/](../../../core/src/links).

</details>
