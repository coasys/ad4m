# Current values

The **current value** of a single-valued property is the one value a model query returns when the links hold more than one for it.

**Why:** Two replicas can each write a value, so the link set can hold two values for a property that a class declares single-valued. The rule that selects one is in the executor, not in each query.

**Parent:** [Querying](README.md)

<details><summary>How it works</summary>

Nothing stores the current value. Hydration reads the link rows of an instance and selects the value from them.

1. The link with the latest timestamp is current. Timestamps compare as instants, not as text: `.123Z` is before `.123001Z`, and two spellings of one instant are equal. With equal instants, the greater target is current. A timestamp that is no RFC 3339 time comes before every instant.
2. A property declared `local: true` takes its `local` links only, so the shared store holds no value for it.
3. A collection, a flag, a getter property and a reverse relation have no current value.
4. A read for an agent sees the links of the shared store and the agent's private store, so a `local` value of the agent competes with the shared ones by the same rule.

A SPARQL query sees every link, so it picks the value itself, by timestamp from the link's reifier.

</details>

<details><summary>Where in the code</summary>

- [model_query/hydration.rs](../../../rust-executor/src/perspectives/model_query/hydration.rs): `supersedes`, the rule over link rows.

</details>
