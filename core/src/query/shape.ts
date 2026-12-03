/**
 * What the compiler knows about one class: its class IRI and how each field is stored.
 *
 * The shape comes from the decorators of the model class, which are also the source of the SHACL
 * shape in the perspective. So the class IRI is the IRI that the type index holds.
 *
 * A `ShapeCatalog` makes the shapes. An app that has more knowledge of its classes than the
 * decorators give (names, predicates with a short form, relations that a class does not declare)
 * makes its own catalog with `createCatalog` and its hooks.
 */
import type { Ad4mModel } from '../model/Ad4mModel';
import { getPropertiesMetadata, getRelationsMetadata, registeredModels } from '../model/decorators';
import type { PropertyMetadataEntry, RelationMetadataEntry } from '../model/decorators';
import type { NodeExpression } from '../shacl/NodeExpression';
import type { Edge } from './ir';
import { refuse } from './terms';

export type ModelClass = typeof Ad4mModel;

export interface ReadField {
  name: string;
  /** The link predicate, as ADAM stores it. Empty for a field that only a getter fills. */
  predicate: string;
  relation: boolean;
  /** Holds a list. */
  collection: boolean;
  /** Read from the other end: `value --predicate--> instance`. */
  reverse: boolean;
  /** The class marker, which each instance has. */
  flag: boolean;
  /** ADAM keeps the winning value of this field in the current-value graph. */
  current: boolean;
  /** The list has a stored order (`ad4m://collection_order`). */
  ordered: boolean;
  /** The members can be of more than one class. */
  polymorphic: boolean;
  /** The class that the relation declares. Members that are not of this class are not read. */
  target?: () => ReadShape;
  /** The classes that the caller can make from the members of a polymorphic relation. */
  preferred?: () => string[];
  /** The language that holds the content. The link target is the address of the content. */
  resolveLanguage?: string;
  /** The expression that gives the value of the field from the value that is stored. */
  transform?: NodeExpression;
  /** A list of plain values, not of instances. */
  scalar?: boolean;
  /** SPARQL that computes the value, with `<Base>` for the instance. */
  getter?: string;
  /** The field is read from Local links only, so a link of a peer never fills it. */
  local?: boolean;
}

/** How the compiler knows that an id is an instance of a class. */
export type Membership =
  /** The class has a flag or a required property, so the type index holds its instances. */
  | { by: 'type' }
  /** The class has an initial value and no rule: an instance has a link of this predicate. */
  | { by: 'link'; predicate: string }
  /** The class has no rule: an instance has a link of one of these predicates. */
  | { by: 'any'; predicates: string[] };

export interface ReadShape {
  /** The name of the class, for errors and for an app that names its classes. */
  name: string;
  classIri: string;
  model: ModelClass;
  abstract: boolean;
  /** The number of classes that this class extends. */
  depth: number;
  /** The number of fields that an instance must have. */
  required: number;
  member: Membership;
  /** The class marker with a constant IRI value. The ordered index orders by its link. */
  flag?: { predicate: string; value?: string };
  /** The first required field, when the class has no flag. The ordered index orders by its link. */
  probe?: string;
  fields: ReadonlyMap<string, ReadField>;
  /** Fields that a read answers when it names them, but that a full read does not include. */
  undeclared: ReadonlyMap<string, ReadField>;
}

export interface ShapeCatalog {
  shapeOf(model: ModelClass): ReadShape;
  /** The shape of the class that the type index names by `classIri` in this perspective. */
  shapeOfIri(classIri: string, perspective: unknown): ReadShape | undefined;
  /**
   * The shapes that a read of `model` asks. A concrete class is its own shape. An abstract class is
   * each class that implements it, with the field names of the abstract class.
   */
  shapesOf(model: ModelClass): ReadShape[];
  /** The edges of containment: `ad4m://has_child`, and the `children` relation of each container. */
  containment(): Edge[];
}

export interface CatalogHooks {
  /** The registered class that `classIri` names in this perspective. */
  classOf?: (classIri: string, perspective: unknown) => ModelClass | undefined;
  /** The predicate as ADAM stores it. */
  predicate?: (predicate: string) => string;
  /** What the app knows about a class that its decorators do not say. */
  refine?: (shape: ReadShape) => ReadShape;
}

const CONTAINER = 'ad4m://Container';
const HAS_CHILD = 'ad4m://has_child';

const isAbsolute = (predicate: string): boolean => /^[a-z][a-z0-9+.-]*:/i.test(predicate);

/** A flag value that is stored as an IRI, so a query can write it as a constant. */
const constant = (value: string): string | undefined =>
  isAbsolute(value) && !value.startsWith('literal:') && !/[\s<>"{}|\\^`]/.test(value) ? value : undefined;

interface Statics {
  isAbstract?: boolean;
  className?: string;
  implementsClasses?: ModelClass[];
}

/** The name of the abstract classes that a class implements, directly or through a class it extends. */
const implementedBy = (model: ModelClass): ModelClass[] => (model as unknown as Statics).implementsClasses ?? [];

const nameOf = (model: ModelClass): string => (model as unknown as Statics).className ?? model.name;

/** The shape of an implementer with the field names of the abstract class that it implements. */
function viewAs(own: ReadShape, abstract: ReadShape): ReadShape {
  const properties = getPropertiesMetadata(own.model);
  const relations = getRelationsMetadata(own.model);
  const byAlias = new Map<string, string>();
  for (const name of own.fields.keys()) {
    const alias = (relations[name] ?? properties[name])?.alias?.[abstract.name];
    if (alias) byAlias.set(alias, name);
  }
  const fields = new Map<string, ReadField>();
  for (const [name, declared] of abstract.fields) {
    const field = own.fields.get(byAlias.get(name) ?? name);
    fields.set(name, field ? { ...field, name } : declared);
  }
  // The class marker stays, so a read still orders by the creation of the instance. A row of the view
  // is an instance of the abstract class, because it has the field names of that class.
  return { ...own, model: abstract.model, fields, undeclared: new Map() };
}

export function createCatalog(hooks: CatalogHooks = {}): ShapeCatalog {
  const shapes = new WeakMap<ModelClass, ReadShape>();
  const predicateOf = hooks.predicate ?? ((predicate: string) => predicate);

  function build(model: ModelClass): ReadShape {
    const properties: [string, PropertyMetadataEntry][] = Object.entries(getPropertiesMetadata(model));
    const relations: [string, RelationMetadataEntry][] = Object.entries(getRelationsMetadata(model));
    const name = nameOf(model);
    const shacl = model.generateSHACL().shape as {
      properties?: Array<{ name?: string; getter?: string }>;
      parentShapes?: unknown[];
    };
    const generated = (field: string) => shacl.properties?.find((p) => p.name === field)?.getter;

    // The predicates that a list reads. A single value of such a predicate has no current-value rule.
    const many = new Set(
      relations
        .filter(([, r]) => r.kind === 'hasMany' || r.kind === 'belongsToMany')
        .map(([, r]) => predicateOf(r.predicate ?? '')),
    );

    const fields = new Map<string, ReadField>();
    for (const [field, relation] of relations) {
      const predicate = predicateOf(relation.predicate ?? '');
      const collection = relation.kind === 'hasMany' || relation.kind === 'belongsToMany';
      const reverse = relation.kind === 'belongsToOne' || relation.kind === 'belongsToMany';
      // The generated getter of the shape applies the `where` of a relation.
      const getter = relation.getter ?? (relation.where ? generated(field) : undefined);
      if (!getter && relation.where) refuse(`${name}.${field} is filtered and has no getter`);
      const target = relation.target as (() => ModelClass) | undefined;
      const instantiateAs = relation.instantiateAs as (() => ModelClass[]) | undefined;
      fields.set(field, {
        name: field,
        predicate,
        relation: true,
        collection,
        reverse,
        flag: false,
        current: !collection && !reverse && !relation.local && isAbsolute(predicate) && !many.has(predicate),
        ...(relation.local && !reverse ? { local: true } : {}),
        ordered: Boolean(relation.ordering),
        polymorphic: relation.polymorphic === true || !target,
        ...(target && relation.filter !== false ? { target: () => catalog.shapeOf(target()) } : {}),
        ...(instantiateAs ? { preferred: () => instantiateAs().map((cls) => cls.getTargetClass()) } : {}),
        ...(relation.datatype ? { scalar: true } : {}),
        ...(getter ? { getter } : {}),
      });
    }

    let flag: ReadShape['flag'];
    let probe: string | undefined;
    let required = 0;
    for (const [field, property] of properties) {
      // A to-one relation has a property entry too. The relation entry says what it is.
      if (fields.has(field)) continue;
      const predicate = predicateOf(property.through ?? '');
      if (property.required) required += 1;
      if (property.required && !property.flag) probe ??= predicate;
      if (property.flag && property.initial) flag = { predicate, value: constant(property.initial) };
      fields.set(field, {
        name: field,
        predicate,
        relation: false,
        collection: false,
        reverse: false,
        flag: property.flag === true,
        current:
          property.flag !== true &&
          !property.getter &&
          !property.local &&
          isAbsolute(predicate) &&
          !many.has(predicate),
        ...(property.local ? { local: true } : {}),
        ordered: false,
        polymorphic: false,
        ...(property.resolveLanguage ? { resolveLanguage: property.resolveLanguage } : {}),
        ...(property.transform ? { transform: property.transform } : {}),
        ...(property.getter ? { getter: property.getter } : {}),
      });
    }

    const initial = properties.find(([, p]) => p.initial !== undefined && p.through)?.[1];
    const member: Membership =
      flag || properties.some(([, p]) => p.required)
        ? { by: 'type' }
        : initial
          ? { by: 'link', predicate: predicateOf(initial.through) }
          : {
              by: 'any',
              predicates: [...new Set([...fields.values()].filter((f) => !f.reverse && !f.getter).map((f) => f.predicate))],
            };

    const shape: ReadShape = {
      name,
      classIri: model.queriedAs(),
      model,
      abstract: (model as unknown as Statics).isAbstract === true,
      depth: shacl.parentShapes?.length ?? 0,
      required,
      member,
      ...(flag ? { flag } : {}),
      ...(probe ? { probe } : {}),
      fields,
      undeclared: new Map(),
    };
    return hooks.refine ? hooks.refine(shape) : shape;
  }

  const catalog: ShapeCatalog = {
    shapeOf(model) {
      let shape = shapes.get(model);
      if (!shape) shapes.set(model, (shape = build(model)));
      return shape;
    },

    shapeOfIri(classIri, perspective) {
      const model =
        hooks.classOf?.(classIri, perspective) ??
        (registeredModels().find((cls) => (cls as ModelClass).queriedAs() === classIri) as ModelClass | undefined);
      return model ? catalog.shapeOf(model) : undefined;
    },

    shapesOf(model) {
      const shape = catalog.shapeOf(model);
      if (!shape.abstract) return [shape];
      const concrete = (registeredModels() as ModelClass[])
        .filter((cls) => !(cls as unknown as Statics).isAbstract && implementedBy(cls).includes(model))
        .map((cls) => viewAs(catalog.shapeOf(cls), shape));
      if (!concrete.length) refuse(`no registered class implements the abstract class ${shape.name}`);
      return concrete;
    },

    containment() {
      const edges: Edge[] = [{ predicate: HAS_CHILD }];
      for (const cls of registeredModels() as ModelClass[]) {
        const container = implementedBy(cls).find((abstract) => (abstract as any).builtinUri === CONTAINER);
        if (!container) continue;
        const relations = getRelationsMetadata(cls);
        const children = Object.entries(relations).find(
          ([name, relation]) => (relation.alias?.[nameOf(container)] ?? name) === 'children',
        )?.[1];
        if (children?.predicate) edges.push({ predicate: predicateOf(children.predicate), holder: cls.getTargetClass() });
      }
      return edges;
    },
  };
  return catalog;
}

/** The catalog that knows what the decorators say. */
export const catalog: ShapeCatalog = createCatalog();

/**
 * The class IRI that each member of a relation must have. None when the relation declares no class, or
 * a class that the type index does not hold.
 */
export function memberClass(field: ReadField): string | undefined {
  const target = field.target?.();
  return target?.member.by === 'type' ? target.classIri : undefined;
}

/**
 * The predicates whose links give the times and the author of an instance: those of its own data. A
 * relation to the instances of a class does not change the instance, so its links do not count.
 */
export function timedPredicates(shape: ReadShape): string[] {
  const own = [...shape.fields.values()].filter(
    (f) => !f.reverse && !f.getter && f.predicate && !(f.relation && memberClass(f)),
  );
  return [...new Set(own.map((f) => f.predicate))];
}

/** A field of a shape, whether the class declares it or the catalog adds it. */
export const fieldOfShape = (shape: ReadShape, name: string): ReadField | undefined =>
  shape.fields.get(name) ?? shape.undeclared.get(name);
