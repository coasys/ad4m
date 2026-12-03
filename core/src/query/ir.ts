/**
 * The query object that the compiler reads. `Ad4mModel.findAll` lowers its `Query` to it, and an app
 * with its own query language lowers that language to it.
 *
 * A comparison asks about the values that a field has. An absent value (no link, or an empty
 * string) matches no comparison. `exists` is the one operator that asks about absence.
 */

export type Op =
  'eq' | 'ne' | 'lt' | 'lte' | 'gt' | 'gte' | 'in' | 'nin' | 'contains' | 'startsWith' | 'endsWith' | 'exists';

export type Scalar = string | number | boolean | null;

/** Who wrote a link: the author is one of `in`, is not one of `notIn`, and contains `contains`. */
export interface AuthorTest {
  in?: string[];
  notIn?: string[];
  contains?: string;
}

/**
 * A boolean expression. A leaf compares a field. `author` restricts the links that the leaf reads to
 * those of these authors. `rel` asks about the members of a relation; its `author` restricts the links
 * of the relation, and not the links that `where` reads.
 */
export type Filter =
  | { field: string; op: Op; value: Scalar | Scalar[]; caseSensitive?: boolean; author?: AuthorTest }
  | { and: Filter[] }
  | { or: Filter[] }
  | { not: Filter }
  | { rel: string; op: 'exists' | 'some' | 'none'; where?: Filter; author?: AuthorTest };

export interface SortKey {
  /** A field, `id`, an aggregate alias, or a dotted path through to-one relations. */
  by: string;
  dir: 'asc' | 'desc';
  nulls?: 'first' | 'last';
}

export interface IncludeSpec {
  /** The relation, when the key of the include is an alias and not the relation. */
  over?: string;
  filter?: Filter;
  sort?: SortKey[];
  page?: { limit?: number; offset?: number };
  select?: string[];
  include?: ReadIncludeMap;
  aggregate?: Aggregation[];
  /** Give one record or `null`, not a list. */
  first?: boolean;
  /** Give each member as its id, not as a record. */
  ids?: boolean;
  /** Read each member as the class that the type index gives it. The relation says the default. */
  polymorphic?: boolean;
  /** Class IRIs that come first when a member is of more than one class. */
  preferClasses?: string[];
  links?: string[];
}

export type ReadIncludeMap = Record<string, IncludeSpec | true>;

export interface Aggregation {
  /** The field of each row that holds the result. A sort key can name it. */
  as: string;
  /** The relation to aggregate. */
  over: string;
  /** The compiler answers `count` only. */
  fn: 'count' | 'sum' | 'min' | 'max' | 'avg';
  field?: string;
  filter?: Filter;
  /** Count everything that the relation reaches, at any depth. */
  transitive?: boolean;
}

/** One way a node holds another: a link of `predicate`, from an instance of `holder` if set. */
export interface Edge {
  predicate: string;
  holder?: string;
}

/** A walk from anchors to the instances: `anchor --edge--> instance`, or the other way when `inbound`. */
export interface Walk {
  ids: string[];
  /** Each of these edges is a step of the walk. */
  edges: Edge[];
  inbound?: boolean;
  /** Follow the edges at any depth. */
  transitive?: boolean;
  /** With `transitive`, the largest number of steps. */
  maxDepth?: number;
  /** One step that keeps this number of instances for each anchor. An anchor can be one of them. */
  limitPerAnchor?: number;
  /**
   * One step for each number, which is how many instances each node of that depth keeps. The anchors
   * of the walk are not part of the answer.
   */
  levels?: number[];
}

export interface ReadQuery {
  filter?: Filter;
  /** The first key is the primary one. With none, the oldest instance comes first. */
  sort?: SortKey[];
  limit?: number;
  offset?: number;
  /** The fields of each row. With none, each field of the class. */
  select?: string[];
  include?: ReadIncludeMap;
  aggregate?: Aggregation[];
  walk?: Walk;
  /** Read only these instances. */
  ids?: string[];
  /** Read only the links of one status. */
  linkStatus?: 'shared' | 'local';
  /** Class IRIs that come first when an instance of a read of several classes is of more than one. */
  preferClasses?: string[];
  /** Fields or predicate IRIs whose signed links each row gives as `__links`. */
  links?: string[];
  /** Give the instances after this cursor, in creation order. `""` asks for the first page. */
  after?: string;
  /** Give the number of instances before `limit` and `offset`. */
  count?: boolean;
}
