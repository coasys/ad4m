import { Link } from "../links/Links";
import { Literal } from "../Literal";
import type { NodeExpression } from "./NodeExpression";
import { isNodeExpression } from "./NodeExpression";
import type { ShapeJson } from "../generated/api/ShapeJson";
import type { JsonValue } from "../generated/api/serde_json/JsonValue";

/**
 * Extract namespace from a URI
 * Examples:
 *   - "recipe://name" -> "recipe://"
 *   - "https://example.com/vocab#term" -> "https://example.com/vocab#"
 *   - "https://example.com/vocab/term" -> "https://example.com/vocab/"
 *   - "recipe:Recipe" -> "recipe:"
 */
function extractNamespace(uri: string): string {
  // Handle hash fragments first (highest priority)
  const hashIndex = uri.lastIndexOf('#');
  if (hashIndex !== -1) {
    return uri.substring(0, hashIndex + 1);
  }
  
  // Handle protocol-style URIs with paths
  const protocolMatch = uri.match(/^([a-zA-Z][a-zA-Z0-9+.-]*:\/\/)(.*)$/);
  if (protocolMatch) {
    const afterScheme = protocolMatch[2];
    const lastSlash = afterScheme.lastIndexOf('/');
    if (lastSlash !== -1) {
      // Has path segments - namespace includes up to last slash
      return protocolMatch[1] + afterScheme.substring(0, lastSlash + 1);
    }
    // Simple protocol URI without path (e.g., "recipe://name")
    return protocolMatch[1];
  }
  
  // Handle colon-separated (namespace:localName)
  const colonMatch = uri.match(/^([a-zA-Z][a-zA-Z0-9+.-]*:)/);
  if (colonMatch) {
    return colonMatch[1];
  }
  
  // Fallback: no clear namespace
  return '';
}

/**
 * Escape special characters for Turtle string literals
 * Handles backslashes, quotes, newlines, and other control characters
 */
function escapeTurtleString(value: string): string {
  return value
    .replace(/\\/g, '\\\\')     // Backslash must be first
    .replace(/"/g, '\\"')        // Double quotes
    .replace(/\n/g, '\\n')       // Newlines
    .replace(/\r/g, '\\r')       // Carriage returns
    .replace(/\t/g, '\\t')       // Tabs
    .replace(/\x08/g, '\\b')     // Backspace (not /\b/, which matches word boundaries)
    .replace(/\f/g, '\\f');      // Form feed
}

/** Parse a stored `transform`; throws when it is not a valid NodeExpression. */
function parseTransform(json: string, propShapeId: string): NodeExpression {
  let parsed: unknown;
  try { parsed = JSON.parse(json); } catch { parsed = undefined; }
  if (!isNodeExpression(parsed)) {
    throw new Error(`Failed to deserialize transform for property ${propShapeId}: not a valid NodeExpression. Payload: ${json}`);
  }
  return parsed;
}

/** The `ad4m://alias` payload: URL-encoded JSON `{ abstractClass: name }`.
 *  One that does not decode to a map of strings is dropped. */
function parseAlias(raw: string): Record<string, string> | undefined {
  try {
    const parsed = JSON.parse(decodeURIComponent(raw));
    if (parsed && typeof parsed === 'object' && !Array.isArray(parsed)
        && Object.values(parsed).every(v => typeof v === 'string')) {
      return parsed;
    }
  } catch {}
  return undefined;
}

/**
 * JSON with every object's keys sorted by UTF-16 code units, as the executor
 * (`canonical_json` in `rust-executor/src/perspectives/shacl_parser.rs`)
 * writes the JSON in a shape's literals: one value, one spelling.
 *
 * Written by hand: an object built from sorted keys would still put
 * integer-like keys ("2", "10") first, in numeric order. `Array.prototype.sort`
 * without a comparator compares UTF-16 code units, the executor's order.
 */
function canonicalJson(value: unknown): string {
  if (value !== null && typeof value === 'object' && typeof (value as any).toJSON === 'function') {
    return canonicalJson((value as any).toJSON());
  }
  if (Array.isArray(value)) {
    return `[${value.map(item => {
      const s = canonicalJson(item);
      return s === undefined ? 'null' : s;
    }).join(',')}]`;
  }
  if (value !== null && typeof value === 'object') {
    const entries: string[] = [];
    for (const key of Object.keys(value).sort()) {
      const s = canonicalJson((value as Record<string, unknown>)[key]);
      if (s !== undefined) entries.push(`${JSON.stringify(key)}:${s}`);
    }
    return `{${entries.join(',')}}`;
  }
  return JSON.stringify(value);
}

/** Whether the executor stores a property as a collection (`ad4m://CollectionShape`). */
function isCollection(p: SHACLPropertyShape): boolean {
  return p.collection ?? (p.relationKind === 'hasMany' || p.relationKind === 'belongsToMany');
}

/**
 * Extract local name from a URI
 * Examples:
 *   - "recipe://name" -> "name"
 *   - "https://example.com/vocab#term" -> "term"
 *   - "https://example.com/vocab/term" -> "term"
 *   - "recipe:Recipe" -> "Recipe"
 */
function extractLocalName(uri: string): string {
  // Handle hash fragments
  const hashIndex = uri.lastIndexOf('#');
  if (hashIndex !== -1) {
    return uri.substring(hashIndex + 1);
  }
  
  // Handle slash-based namespaces
  const lastSlash = uri.lastIndexOf('/');
  if (lastSlash !== -1 && lastSlash < uri.length - 1) {
    return uri.substring(lastSlash + 1);
  }
  
  // Handle colon-separated
  const colonMatch = uri.match(/^[a-zA-Z][a-zA-Z0-9+.-]*:(.+)$/);
  if (colonMatch) {
    return colonMatch[1];
  }
  
  // Fallback: entire URI
  return uri;
}

/**
 * AD4M Action - represents a link operation
 */
export interface AD4MAction {
  action: string;
  source: string;
  predicate: string;
  target: string;
  local?: boolean;
}

/**
 * A single structured conformance condition for relation filtering.
 * DB-agnostic representation that can be translated to any query language.
 */
export interface ConformanceCondition {
  /** Type of check: 'flag' (predicate + value) or 'required' (predicate exists) */
  type: 'flag' | 'required';
  /** The predicate URI to check on the target node */
  predicate: string;
  /** For 'flag' conditions: the expected value */
  value?: string;
}

/**
 * SHACL Property Shape
 * Represents constraints on a single property path
 */
export interface SHACLPropertyShape {
  /** Property name (e.g., "name", "ingredients") - used for generating named URIs */
  name?: string;

  /** The property path (predicate URI) */
  path: string;

  /** Expected datatype (e.g., xsd:string, xsd:integer) */
  datatype?: string;

  /**
   * CRDT ordering strategy for this collection ("linkedList"), when it has one.
   *
   * Declared in the shape rather than passed per query so the executor applies
   * it to every writer — the ORM, MCP agents, raw WS-RPC callers, another app
   * on the same neighbourhood.
   */
  ordering?: string;

  /** Node kind constraint (IRI, Literal, BlankNode) */
  nodeKind?: 'IRI' | 'Literal' | 'BlankNode';

  /** Minimum cardinality (required if >= 1) */
  minCount?: number;

  /** Maximum cardinality (single-valued if 1, omit for collections) */
  maxCount?: number;

  /** Regex pattern for string validation */
  pattern?: string;

  /** Minimum value (inclusive) for numeric properties */
  minInclusive?: number;

  /** Maximum value (inclusive) for numeric properties */
  maxInclusive?: number;

  /** Fixed value constraint (for Flag properties) */
  hasValue?: string;

  /** AD4M-specific: Local-only property */
  local?: boolean;

  /** AD4M-specific: Writable property */
  writable?: boolean;

  /** AD4M-specific: sole selector of storage mode:
   *   - unset               → deterministic typed literal (fast POS-index
   *                            path, the default for a plain `@Property()`).
   *   - `"literal"`         → signed envelope on the built-in literal
   *                            language (per-value provenance, e.g. Flux
   *                            message bodies).
   *   - `<custom address>`  → `expression_create` on that custom language. */
  resolveLanguage?: string;

  /** AD4M-specific: Setter action for this property */
  setter?: AD4MAction[];

  /** AD4M-specific: Adder action for collection properties */
  adder?: AD4MAction[];

  /** AD4M-specific: Remover action for collection properties */
  remover?: AD4MAction[];

  /** AD4M-specific: Pre-computed SPARQL getter expression for reading this relation/property.
   *  For relations with a target model, this encodes conformance filtering
   *  so that Rust/MCP can execute the exact same query as the JS runtime. */
  getter?: string;

  /** AD4M-specific: Structured conformance conditions (DB-agnostic).
   *  Each condition describes a check on the target node (flag match or required property). */
  conformanceConditions?: ConformanceCondition[];

  /** sh:class — the target SHACL node shape URI that linked nodes must conform to.
   *  Set automatically when a relation has a `target` model. Enables typed construction
   *  on the Rust/MCP side by referencing the full target shape. */
  class?: string;

  /** sh:in — allowed values for this property (enum constraint).
   *  Each entry has a `value` (the RDF term) and an optional `label` (human-readable name).
   *  Standard SHACL `sh:in` only defines values; labels are an AD4M extension. */
  in?: Array<{ value: string; label?: string }>;

  /** AD4M-specific: multi-valued property (`ad4m://CollectionShape`).
   *  `toJSON()` defaults it to true for `hasMany` and `belongsToMany`. */
  collection?: boolean;

  /** AD4M-specific: kind of relation this property describes.
   *  Drives direction (forward/reverse), scalar-vs-collection rendering,
   *  and default max-count. */
  relationKind?: 'hasMany' | 'hasOne' | 'belongsToOne' | 'belongsToMany';

  /** AD4M-specific: the relation is read `polymorphic: true` unless the query
   *  says otherwise (`ad4m://polymorphic`). Carried in the shape so the executor
   *  applies it at every include depth, below a polymorphic include too. */
  polymorphic?: boolean;

  /** AD4M-specific: target class name (local-name) for a relation property.
   *  Complements `class` (the SHACL node-shape URI) by providing the bare
   *  model class name used by the executor to look up the target shape
   *  through the perspective's shape cache. */
  targetClassName?: string;

  /** AD4M-specific: post-getter where-clause filter for a relation property. */
  whereFilter?: any;

  /** AD4M-specific: predicate-IRI lookup map for `whereFilter` keys
   *  (property name → predicate URI on the target class). */
  wherePredicates?: Record<string, string>;

  /** AD4M-specific: whether conformance/type filtering is enabled for this
   *  relation.  `false` opts out of DB-level type filtering while keeping
   *  hydration via `include`. */
  filter?: boolean;

  /** AD4M-specific: Transform expression (SHACL-AF Node Expression).
   *  Applied to a property's resolved value in the Rust model query engine —
   *  for values resolved through a `resolveLanguage` (`"literal"` for a signed
   *  envelope, or a custom language) and for any property that declares a
   *  transform. */
  transform?: NodeExpression;

  /** AD4M-specific: Natural-language hint that steers the generic LLM
   *  extractor when producing typed instances from a transcript.  Emitted
   *  as an `ad4m://interpretation_hint` link on the property shape node and
   *  surfaced on `ShapeProperty.interpretation_hint` by the Rust model query. */
  interpretationHint?: string;

  /** AD4M-specific: marks this property as the class's identity (dedup key)
   *  for the generic LLM interpreter. Emitted as an `ad4m://identity` link
   *  (`literal:string:true`) and read back on `ShapeProperty.identity`. */
  identity?: boolean;

  /** AD4M-specific: the name this property answers to when its class is read
   *  through an abstract class, keyed by the abstract class's name:
   *  `{ TextContent: "text" }`. Emitted as one `ad4m://alias` link
   *  (`literal:string:` + the URL-encoded JSON map). */
  alias?: Record<string, string>;
}

/**
 * SHACL Node Shape
 * Defines constraints for instances of a class
 */
export class SHACLShape {
  /** URI of this shape (e.g., recipe:RecipeShape) */
  nodeShapeUri: string;

  /** Target class this shape applies to (e.g., recipe:Recipe) */
  targetClass?: string;

  /** Property constraints */
  properties: SHACLPropertyShape[];

  /** AD4M-specific: Constructor actions for creating instances */
  constructor_actions?: AD4MAction[];

  /** AD4M-specific: Destructor actions for removing instances */
  destructor_actions?: AD4MAction[];

  /** Parent shape URIs for model inheritance (sh:node references) */
  parentShapes: string[];

  /** AD4M-specific: Natural-language hint that steers the generic LLM
   *  extractor when producing instances of this class.  Emitted as an
   *  `ad4m://interpretation_hint` link on the shape node itself and surfaced
   *  on `ModelShape.interpretation_hint` by the Rust model query. */
  interpretationHint?: string;

  /** AD4M-specific: whether inferred instances of this class are accepted
   *  automatically after an interpretation pass — `"always"`, `"when_placed"`
   *  (only once a parent relation value exists) or `"never"`. Emitted as one
   *  `ad4m://auto_accept` link on the shape node and surfaced on
   *  `ModelShape.auto_accept` by the Rust model query. Absent behaves as
   *  `"never"`. */
  autoAccept?: 'always' | 'when_placed' | 'never';

  /** AD4M-specific: an abstract class. Querying it reads every concrete class
   *  that has its property names; it is never created. Emitted as one
   *  `ad4m://abstract` link on the shape node. */
  isAbstract?: boolean;

  /**
   * Create a new SHACL Shape
   * @param targetClassOrShapeUri - If one argument: the target class (shape URI auto-derived as {class}Shape)
   *                                If two arguments: first is shape URI, second is target class
   * @param targetClass - Optional target class when first arg is shape URI
   */
  constructor(targetClassOrShapeUri: string, targetClass?: string) {
    if (targetClass !== undefined) {
      // Two arguments: explicit shape URI and target class
      this.nodeShapeUri = targetClassOrShapeUri;
      this.targetClass = targetClass;
    } else {
      // One argument: derive shape URI from target class
      this.targetClass = targetClassOrShapeUri;
      // Derive shape URI by appending "Shape" to the local name
      const namespace = extractNamespace(targetClassOrShapeUri);
      const localName = extractLocalName(targetClassOrShapeUri);
      this.nodeShapeUri = `${namespace}${localName}Shape`;
    }
    this.properties = [];
    this.parentShapes = [];
  }

  /**
   * Add a parent shape reference (sh:node) for model inheritance.
   * When a @Model class extends another @Model, the child shape
   * references the parent shape so SHACL validators can walk the
   * class hierarchy.
   */
  addParentShape(parentShapeUri: string): void {
    if (!this.parentShapes.includes(parentShapeUri)) {
      this.parentShapes.push(parentShapeUri);
    }
  }

  /**
   * Add a property constraint to this shape
   */
  addProperty(prop: SHACLPropertyShape): void {
    this.properties.push(prop);
  }

  /**
   * Set constructor actions for this shape
   */
  setConstructorActions(actions: AD4MAction[]): void {
    this.constructor_actions = actions;
  }

  /**
   * Set destructor actions for this shape
   */
  setDestructorActions(actions: AD4MAction[]): void {
    this.destructor_actions = actions;
  }
  
  /**
   * Serialize shape to Turtle (RDF) format
   */
  toTurtle(): string {
    const links = this.toLinks();
    const str = (v: string) => `"${escapeTurtleString(v)}"`;
    const pred = (p: string) => p === 'http://www.w3.org/1999/02/22-rdf-syntax-ns#type' ? 'a' : p.replace(/^http:\/\/www\.w3\.org\/ns\/shacl#/, 'sh:').replace(/^ad4m:\/\//, 'ad4m:');
    const obj = ({ predicate, target: t }: Link): string => {
      if (predicate === 'ad4m://identity') return 'true';
      if (predicate === 'http://www.w3.org/ns/shacl#pattern') return str(t.slice('literal:'.length));
      if (predicate === 'http://www.w3.org/ns/shacl#hasValue' && t.startsWith('literal:')) {
        // A literal URL: numbers and booleans bare, anything else a string.
        let v: unknown; try { v = Literal.fromUrl(t).get(); } catch { v = t; }
        return typeof v === 'number' || typeof v === 'boolean' ? String(v) : str(typeof v === 'string' ? v : JSON.stringify(v));
      }
      if (t.startsWith('literal:string:')) return str(t.slice(15));
      if (t.startsWith('literal:')) return t.slice(8).replace(/\^\^.*$/, ''); // numbers and booleans
      if (t.startsWith('http://www.w3.org/ns/shacl#')) return pred(t);
      return `<${t}>`;
    };
    // One Turtle statement per link; sh:in becomes a standard RDF list, and
    // ad4m:in keeps the JSON with labels.
    const statements = (source: string) => links
      .filter(l => l.source === source && l.predicate !== 'http://www.w3.org/ns/shacl#property')
      .flatMap(l => l.predicate === 'http://www.w3.org/ns/shacl#in'
        ? [`sh:in ( ${JSON.parse(l.target.slice(15)).map((v: any) => {
          const value = v !== null && typeof v === 'object' && 'value' in v ? v.value : v;
          return typeof value === 'string' ? str(value) : JSON.stringify(value);
        }).join(' ')} )`, `ad4m:in ${obj(l)}`]
        : [`${pred(l.predicate!)} ${obj(l)}`]);

    const properties = links
      .filter(l => l.source === this.nodeShapeUri && l.predicate === 'http://www.w3.org/ns/shacl#property')
      .map((l, i) => {
        const lines = statements(l.target);
        // A blank node cannot carry the name the way the link URI does.
        const name = this.properties[i].name;
        if (name) lines.splice(1, 0, `sh:name ${str(name)}`);
        return `sh:property [\n    ${lines.join(' ;\n    ')}\n  ]`;
      });

    return `@prefix sh: <http://www.w3.org/ns/shacl#> .\n` +
      `@prefix xsd: <http://www.w3.org/2001/XMLSchema#> .\n` +
      `@prefix rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .\n` +
      `@prefix ad4m: <ad4m://> .\n\n` +
      `<${this.nodeShapeUri}>\n  ${[...statements(this.nodeShapeUri), ...properties].join(' ;\n  ')} .\n`;
  }

  
  /**
   * Serialize shape to AD4M Links (RDF triples)
   * Stores the shape as a graph of links in a Perspective
   */
  toLinks(): Link[] {
    const links: Link[] = [];

    // Shape type declaration
    links.push({
      source: this.nodeShapeUri,
      predicate: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
      target: "http://www.w3.org/ns/shacl#NodeShape"
    });

    // Target class
    if (this.targetClass) {
      links.push({
        source: this.nodeShapeUri,
        predicate: "http://www.w3.org/ns/shacl#targetClass",
        target: this.targetClass
      });
    }

    // Parent shapes (model inheritance)
    for (const parentUri of this.parentShapes) {
      links.push({
        source: this.nodeShapeUri,
        predicate: "http://www.w3.org/ns/shacl#node",
        target: parentUri
      });
    }

    // Constructor and destructor actions, always, as the executor writes
    // them: an empty `[]` still tells a `create` op the class exists.
    for (const [predicate, actions] of [
      ["ad4m://constructor", this.constructor_actions],
      ["ad4m://destructor", this.destructor_actions],
    ] as const) {
      links.push({
        source: this.nodeShapeUri,
        predicate,
        target: `literal:string:${canonicalJson(actions ?? [])}`
      });
    }

    // Class-level interpretation hint — read by the Rust model query as
    // `ModelShape.interpretation_hint` and fed to the generic LLM extractor.
    if (this.interpretationHint) {
      links.push({
        source: this.nodeShapeUri,
        predicate: "ad4m://interpretation_hint",
        target: `literal:string:${this.interpretationHint}`
      });
    }

    // Class-level auto-accept rule — read by the Rust model query as
    // `ModelShape.auto_accept`; the interpretation pass auto-accepts
    // inferred instances of classes that declare `always`/`when_placed`.
    if (this.autoAccept) {
      links.push({
        source: this.nodeShapeUri,
        predicate: "ad4m://auto_accept",
        target: `literal:string:${this.autoAccept}`
      });
    }

    if (this.isAbstract) {
      links.push({
        source: this.nodeShapeUri,
        predicate: "ad4m://abstract",
        target: "literal:true"
      });
    }

    // Each property on its own node, `{namespace}{ClassName}.{name}`, as the
    // executor names it: an unnamed property by its path's local name.
    if (!this.targetClass && this.properties.length > 0) {
      throw new Error(`Shape ${this.nodeShapeUri} has properties but no target class to name them by.`);
    }
    const namespace = this.targetClass ? extractNamespace(this.targetClass) : '';
    const className = this.targetClass ? extractLocalName(this.targetClass) : '';
    for (const prop of this.properties) {
      const propShapeId = `${namespace}${className}.${prop.name ?? extractLocalName(prop.path)}`;

      // Link shape to property shape, typed as the executor types it
      links.push({
        source: this.nodeShapeUri,
        predicate: "http://www.w3.org/ns/shacl#property",
        target: propShapeId
      });
      links.push({
        source: propShapeId,
        predicate: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
        target: isCollection(prop) ? "ad4m://CollectionShape" : "http://www.w3.org/ns/shacl#PropertyShape"
      });
      
      // Property path
      links.push({
        source: propShapeId,
        predicate: "http://www.w3.org/ns/shacl#path",
        target: prop.path
      });
      
      // Constraints
      if (prop.ordering) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://ordering",
          target: `literal:string:${prop.ordering}`
        } as any);
      }
      if (prop.datatype) {
        links.push({
          source: propShapeId,
          predicate: "http://www.w3.org/ns/shacl#datatype",
          target: prop.datatype
        });
      }
      
      if (prop.nodeKind) {
        links.push({
          source: propShapeId,
          predicate: "http://www.w3.org/ns/shacl#nodeKind",
          target: `http://www.w3.org/ns/shacl#${prop.nodeKind}`
        });
      }
      
      if (prop.minCount !== undefined) {
        links.push({
          source: propShapeId,
          predicate: "http://www.w3.org/ns/shacl#minCount",
          target: `literal:${prop.minCount}^^xsd:integer`
        });
      }
      
      if (prop.maxCount !== undefined) {
        links.push({
          source: propShapeId,
          predicate: "http://www.w3.org/ns/shacl#maxCount",
          target: `literal:${prop.maxCount}^^xsd:integer`
        });
      }
      
      if (prop.pattern) {
        links.push({
          source: propShapeId,
          predicate: "http://www.w3.org/ns/shacl#pattern",
          target: `literal:${prop.pattern}`
        });
      }
      
      if (prop.minInclusive !== undefined) {
        links.push({
          source: propShapeId,
          predicate: "http://www.w3.org/ns/shacl#minInclusive",
          target: `literal:${prop.minInclusive}`
        });
      }
      
      if (prop.maxInclusive !== undefined) {
        links.push({
          source: propShapeId,
          predicate: "http://www.w3.org/ns/shacl#maxInclusive",
          target: `literal:${prop.maxInclusive}`
        });
      }
      
      if (prop.hasValue) {
        // As the executor writes it: URIs and literal URLs as they are, other
        // strings as an RFC 3986-encoded string literal.
        const v = prop.hasValue;
        links.push({
          source: propShapeId,
          predicate: "http://www.w3.org/ns/shacl#hasValue",
          target: v.includes('://') || v.startsWith('literal:') ? v : Literal.from(v).toUrl()
        });
      }
      
      // AD4M-specific metadata
      if (prop.local !== undefined) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://local",
          target: `literal:${prop.local}`
        });
      }
      
      if (prop.writable !== undefined) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://writable",
          target: `literal:${prop.writable}`
        });
      }

      if (prop.resolveLanguage != null) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://resolveLanguage",
          target: `literal:string:${prop.resolveLanguage}`
        });
      }

      // AD4M-specific actions
      if (prop.setter && prop.setter.length > 0) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://setter",
          target: `literal:string:${canonicalJson(prop.setter)}`
        });
      }

      if (prop.adder && prop.adder.length > 0) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://adder",
          target: `literal:string:${canonicalJson(prop.adder)}`
        });
      }

      if (prop.remover && prop.remover.length > 0) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://remover",
          target: `literal:string:${canonicalJson(prop.remover)}`
        });
      }

      if (prop.getter) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://getter",
          target: `literal:string:${prop.getter}`
        });
      }

      if (prop.conformanceConditions && prop.conformanceConditions.length > 0) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://conformanceConditions",
          target: `literal:string:${canonicalJson(prop.conformanceConditions)}`
        });
      }

      if (prop.class) {
        links.push({
          source: propShapeId,
          predicate: "http://www.w3.org/ns/shacl#class",
          target: prop.class
        });
      }

      // `in: []` is a deny-all constraint, not the absence of one — store it.
      if (prop.in !== undefined) {
        links.push({
          source: propShapeId,
          predicate: "http://www.w3.org/ns/shacl#in",
          target: `literal:string:${canonicalJson(prop.in)}`
        });
      }

      if (prop.relationKind) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://relationKind",
          target: `literal:string:${prop.relationKind}`
        });
      }

      if (prop.polymorphic) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://polymorphic",
          target: `literal:${prop.polymorphic}`
        });
      }

      if (prop.targetClassName) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://targetClassName",
          target: `literal:string:${prop.targetClassName}`
        });
      }

      if (prop.whereFilter !== undefined && prop.whereFilter !== null) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://whereFilter",
          target: `literal:string:${canonicalJson(prop.whereFilter)}`
        });
      }

      if (prop.wherePredicates && Object.keys(prop.wherePredicates).length > 0) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://wherePredicates",
          target: `literal:string:${canonicalJson(prop.wherePredicates)}`
        });
      }

      if (prop.filter !== undefined) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://filter",
          target: `literal:${prop.filter}`
        });
      }

      if (prop.transform && typeof prop.transform === 'object') {
        links.push({
          source: propShapeId,
          predicate: "ad4m://transform",
          target: `literal:string:${canonicalJson(prop.transform)}`
        });
      }

      if (prop.interpretationHint) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://interpretation_hint",
          target: `literal:string:${prop.interpretationHint}`
        });
      }

      if (prop.identity) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://identity",
          target: `literal:string:true`
        });
      }

      if (prop.alias && Object.keys(prop.alias).length > 0) {
        links.push({
          source: propShapeId,
          predicate: "ad4m://alias",
          target: `literal:string:${encodeURIComponent(canonicalJson(prop.alias))}`
        });
      }
    }

    return links;
  }
  
  /**
   * Reconstruct shape from AD4M Links
   */
  static fromLinks(links: Link[], shapeUri: string): SHACLShape {
    const target = (source: string, predicate: string) =>
      links.find(l => l.source === source && l.predicate === predicate)?.target;
    // `literal:string:<text>` (not URL-encoded) and `literal:<value>` targets.
    const str = (source: string, predicate: string) => target(source, predicate)?.replace(/^literal:string:/, '');
    const plain = (source: string, predicate: string) => target(source, predicate)?.replace(/^literal:/, '');
    // Counts and flags: the executor wrote `literal://number:N` and
    // `literal://boolean:B` from 2026-02-02 to 2026-02-17, and its storage
    // migration only rewrites them to `literal:number:N` / `literal:boolean:B`.
    // The executor's own reader (model_query/shape.rs) still accepts both.
    const bool = (source: string, predicate: string) => {
      const v = plain(source, predicate)?.replace(/^boolean:/, '');
      return v === undefined ? undefined : v === 'true';
    };
    const num = (source: string, predicate: string, parse: (v: string) => number) => {
      const v = plain(source, predicate)?.replace(/^number:/, '');
      return v === undefined ? undefined : parse(v.replace(/\^\^.*$/, ''));
    };
    // JSON payloads that fail to parse are dropped.
    const json = (source: string, predicate: string) => {
      const v = str(source, predicate);
      if (v === undefined) return undefined;
      try { return JSON.parse(v); } catch { return undefined; }
    };

    const shape = new SHACLShape(shapeUri, target(shapeUri, "http://www.w3.org/ns/shacl#targetClass"));
    const prefix = shape.targetClass
      ? `${extractNamespace(shape.targetClass)}${extractLocalName(shape.targetClass)}.`
      : undefined;
    for (const l of links) {
      if (l.source === shapeUri && l.predicate === "http://www.w3.org/ns/shacl#node") shape.addParentShape(l.target);
    }
    shape.constructor_actions = json(shapeUri, "ad4m://constructor");
    shape.destructor_actions = json(shapeUri, "ad4m://destructor");
    shape.interpretationHint = str(shapeUri, "ad4m://interpretation_hint");
    // The executor's `single_auto_accept_rule` keeps a rule only when the
    // stored links name exactly one of the three values. The first link
    // winning would turn a conflict (`always` and `never`) into `always`
    // on a round-trip, and registering that result would enable acceptance.
    const autoAcceptValues = Array.from(new Set(
      links
        .filter(l => l.source === shapeUri && l.predicate === 'ad4m://auto_accept')
        .map(l => l.target.replace(/^literal:string:/, ''))
    ));
    if (
      autoAcceptValues.length === 1 &&
      (autoAcceptValues[0] === 'always' ||
        autoAcceptValues[0] === 'when_placed' ||
        autoAcceptValues[0] === 'never')
    ) {
      shape.autoAccept = autoAcceptValues[0];
    }
    if (bool(shapeUri, "ad4m://abstract")) shape.isAbstract = true;

    for (const propLink of links.filter(l => l.source === shapeUri && l.predicate === "http://www.w3.org/ns/shacl#property")) {
      const id = propLink.target;
      const path = target(id, "http://www.w3.org/ns/shacl#path");
      if (!path) continue;

      // A property node is `{namespace}{ClassName}.{name}`: the name is all
      // that follows that prefix, dots included.
      const name = prefix && id.startsWith(prefix) ? id.slice(prefix.length) : undefined;

      const relationKind = str(id, "ad4m://relationKind");
      const hasValue = target(id, "http://www.w3.org/ns/shacl#hasValue");
      const identity = str(id, "ad4m://identity");
      const transform = str(id, "ad4m://transform");
      const alias = str(id, "ad4m://alias");

      const prop: SHACLPropertyShape = {
        name,
        path,
        collection: links.some(l => l.source === id && l.predicate === "http://www.w3.org/1999/02/22-rdf-syntax-ns#type" && l.target === "ad4m://CollectionShape") || undefined,
        datatype: target(id, "http://www.w3.org/ns/shacl#datatype"),
        ordering: str(id, "ad4m://ordering"),
        nodeKind: target(id, "http://www.w3.org/ns/shacl#nodeKind")?.replace('http://www.w3.org/ns/shacl#', '') as SHACLPropertyShape['nodeKind'],
        minCount: num(id, "http://www.w3.org/ns/shacl#minCount", parseInt),
        maxCount: num(id, "http://www.w3.org/ns/shacl#maxCount", parseInt),
        pattern: plain(id, "http://www.w3.org/ns/shacl#pattern"),
        minInclusive: num(id, "http://www.w3.org/ns/shacl#minInclusive", parseFloat),
        maxInclusive: num(id, "http://www.w3.org/ns/shacl#maxInclusive", parseFloat),
        hasValue: hasValue?.startsWith('literal:string:') ? decodeURIComponent(hasValue.slice(15)) : hasValue,
        local: bool(id, "ad4m://local"),
        writable: bool(id, "ad4m://writable"),
        resolveLanguage: str(id, "ad4m://resolveLanguage"),
        setter: json(id, "ad4m://setter"),
        adder: json(id, "ad4m://adder"),
        remover: json(id, "ad4m://remover"),
        getter: str(id, "ad4m://getter"),
        conformanceConditions: json(id, "ad4m://conformanceConditions"),
        class: target(id, "http://www.w3.org/ns/shacl#class"),
        in: json(id, "http://www.w3.org/ns/shacl#in"),
        relationKind: ['hasMany', 'hasOne', 'belongsToOne', 'belongsToMany'].includes(relationKind!)
          ? relationKind as SHACLPropertyShape['relationKind'] : undefined,
        polymorphic: bool(id, "ad4m://polymorphic"),
        targetClassName: str(id, "ad4m://targetClassName"),
        whereFilter: json(id, "ad4m://whereFilter"),
        wherePredicates: json(id, "ad4m://wherePredicates"),
        filter: bool(id, "ad4m://filter"),
        interpretationHint: str(id, "ad4m://interpretation_hint"),
        identity: identity === undefined ? undefined : identity === 'true',
        transform: transform === undefined ? undefined : parseTransform(transform, id),
        alias: alias === undefined ? undefined : parseAlias(alias),
      };
      shape.addProperty(Object.fromEntries(Object.entries(prop).filter(([, v]) => v !== undefined)) as SHACLPropertyShape);
    }

    return shape;
  }

  /**
   * The shape as `perspective.registerShapes` takes it and
   * `perspective.shapes` answers it: every field, so
   * `SHACLShape.fromJSON(shape.toJSON())` is the same shape.
   */
  toJSON(): ShapeJson {
    return {
      node_shape_uri: this.nodeShapeUri,
      // A shape without a target class is refused by the executor.
      target_class: this.targetClass as string,
      parent_shapes: this.parentShapes.length > 0 ? this.parentShapes : undefined,
      interpretation_hint: this.interpretationHint,
      auto_accept: this.autoAccept,
      abstract: this.isAbstract || undefined,
      properties: this.properties.map(p => ({
        path: p.path,
        name: p.name,
        datatype: p.datatype,
        node_kind: p.nodeKind,
        min_count: p.minCount,
        max_count: p.maxCount,
        min_inclusive: p.minInclusive,
        max_inclusive: p.maxInclusive,
        pattern: p.pattern,
        has_value: p.hasValue,
        local: p.local,
        writable: p.writable,
        resolve_language: p.resolveLanguage,
        setter: p.setter,
        adder: p.adder,
        remover: p.remover,
        getter: p.getter,
        conformance_conditions: p.conformanceConditions,
        class: p.class,
        in: p.in,
        relation_kind: p.relationKind,
        polymorphic: p.polymorphic,
        collection: p.collection ?? (isCollection(p) || undefined),
        target_class_name: p.targetClassName,
        where_filter: p.whereFilter,
        where_predicates: p.wherePredicates,
        filter: p.filter,
        transform: p.transform as JsonValue | undefined,
        interpretation_hint: p.interpretationHint,
        identity: p.identity,
        alias: p.alias,
        // The executor reads the ordering declaration back from the
        // `ad4m://ordering` link it writes from this field: without it
        // `@HasMany({ ordering })` is inert.
        ordering: p.ordering,
      })),
      constructor_actions: this.constructor_actions,
      destructor_actions: this.destructor_actions,
    };
  }

  /**
   * Create a shape from a JSON object (inverse of toJSON)
   */
  static fromJSON(json: ShapeJson): SHACLShape {
    const shape = json.node_shape_uri
      ? new SHACLShape(json.node_shape_uri, json.target_class)
      : new SHACLShape(json.target_class);
    
    for (const p of json.properties || []) {
      // Validate transform if present
      if (p.transform && !isNodeExpression(p.transform)) {
        throw new Error(
          `Invalid transform for property ${p.name}: ` +
          `payload is not a valid NodeExpression. Received: ${JSON.stringify(p.transform)}`
        );
      }

      shape.addProperty({
        path: p.path,
        name: p.name,
        datatype: p.datatype,
        nodeKind: p.node_kind as SHACLPropertyShape['nodeKind'],
        minCount: p.min_count,
        maxCount: p.max_count,
        minInclusive: p.min_inclusive,
        maxInclusive: p.max_inclusive,
        pattern: p.pattern,
        hasValue: p.has_value,
        local: p.local,
        writable: p.writable,
        resolveLanguage: p.resolve_language,
        setter: p.setter,
        adder: p.adder,
        remover: p.remover,
        getter: p.getter,
        conformanceConditions: p.conformance_conditions as ConformanceCondition[] | undefined,
        class: p.class,
        in: p.in as SHACLPropertyShape['in'],
        relationKind: p.relation_kind as SHACLPropertyShape['relationKind'],
        polymorphic: p.polymorphic,
        collection: p.collection,
        targetClassName: p.target_class_name,
        whereFilter: p.where_filter,
        wherePredicates: p.where_predicates,
        filter: p.filter,
        transform: p.transform as NodeExpression | undefined,
        interpretationHint: p.interpretation_hint,
        identity: p.identity,
        ordering: p.ordering,
        alias: p.alias,
      });
    }

    if (json.constructor_actions) {
      shape.constructor_actions = json.constructor_actions;
    }
    if (json.destructor_actions) {
      shape.destructor_actions = json.destructor_actions;
    }
    if (json.parent_shapes) {
      for (const ps of json.parent_shapes) {
        shape.addParentShape(ps);
      }
    }
    if (json.interpretation_hint) {
      shape.interpretationHint = json.interpretation_hint;
    }
    if (json.auto_accept !== undefined && json.auto_accept !== null) {
      if (!['always', 'when_placed', 'never'].includes(json.auto_accept)) {
        throw new Error(
          `Invalid auto_accept "${json.auto_accept}" on shape ${json.node_shape_uri ?? json.target_class}: ` +
          `expected one of "always", "when_placed", "never"`
        );
      }
      shape.autoAccept = json.auto_accept;
    }
    if (json.abstract) {
      shape.isAbstract = true;
    }

    return shape;
  }
}
