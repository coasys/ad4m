import type { PerspectiveProxy } from "../perspectives/PerspectiveProxy";
import type { CallOptions } from "../apiClient";
import type { LiveOptions, LiveQuery } from "../perspectives/LiveQuery";
import type { ModelQueryInput } from "../generated/api";
import type { Ad4mModel } from "./Ad4mModel";
import { requireTotalCount, toWireQuery } from "./query-common";
import type { Page, Query } from "./types";

/** A decorated model class. */
export type ModelClass<T extends Ad4mModel = Ad4mModel> = typeof Ad4mModel & (new (...args: any[]) => T);

/**
 * The reads of one model class or of several, from {@link Ad4mModel.of}.
 *
 * A set of several classes reads their union in one query: `where`, `order`,
 * `limit` and `offset` apply once, over all of them, and each row is an
 * instance of the class the executor read it as (the first `preferClasses`
 * entry it conforms to, else the most specific of the classes). A record of
 * several of the classes is returned once; `__subjectClasses` on it names each
 * class it conforms to.
 *
 * A set made from class names reads the classes registered under those names
 * on the executor. Its rows are plain `Ad4mModel` instances, and `includeAll`
 * is not available: list the relations in `include`.
 */
export class ModelSet<T extends Ad4mModel = Ad4mModel> {
  /** @internal Use {@link Ad4mModel.of}. */
  constructor(
    private readonly classes: ModelClass[],
    private readonly names?: string[],
  ) {}

  /**
   * The statics every class inherits from `Ad4mModel`; a set of names holds
   * `Ad4mModel` itself. Read through the classes, so this module imports
   * `Ad4mModel` as a type only and the module graph has no cycle.
   */
  private get base(): typeof Ad4mModel {
    return this.classes[0];
  }

  /** The class names and the wire query that one read sends. */
  private question(query: Query): { className: string | string[]; query: ModelQueryInput; read: Query } {
    const read = this.base.withIncludeAll(this.classes, query);
    if (!this.names) return { ...this.base.prepareUnionQueryParams(this.classes, read), read };
    const wire = toWireQuery(read, this.base);
    if (read.preferClasses) wire.preferClasses = read.preferClasses;
    return { className: this.names.length === 1 ? this.names[0] : this.names, query: wire, read };
  }

  private rows(perspective: PerspectiveProxy, raw: any, read: Query): T[] {
    return this.base.parseUnionResult(this.classes, perspective, raw, read.include, read.properties) as T[];
  }

  /**
   * One page of the instances that match the query: `limit` rows after
   * `offset`. `totalCount` (the matches before `limit` and `offset`) is set
   * when the query asks for `count`.
   *
   * @example
   * ```typescript
   * const page = await Recipe.findPage(perspective, { where: { category: "Dessert" }, limit: 10, offset: 20, count: true });
   * console.log(`${page.results.length} of ${page.totalCount}`);
   * ```
   */
  async findPage(perspective: PerspectiveProxy, query: Query & { limit: number }, options?: CallOptions): Promise<Page<T>> {
    if (query.properties && query.properties.length === 0) {
      throw new Error("properties[] must not be empty — omit the field to return all properties, or specify at least one field name");
    }
    const { className, query: wire, read } = this.question(query);
    const raw = await perspective.modelQuery(className, wire, options);
    return {
      results: this.rows(perspective, raw, read),
      ...(raw?.totalCount !== undefined ? { totalCount: raw.totalCount } : {}),
    };
  }

  /** Every instance that matches the query. */
  async findAll(perspective: PerspectiveProxy, query: Query = {}, options?: CallOptions): Promise<T[]> {
    return (await this.findPage(perspective, query as Query & { limit: number }, options)).results;
  }

  /** The first instance that matches the query (`limit: 1`), or `null`. */
  async findOne(perspective: PerspectiveProxy, query: Query = {}, options?: CallOptions): Promise<T | null> {
    return (await this.findAll(perspective, { ...query, limit: 1 }, options))[0] ?? null;
  }

  /** The number of instances that match the query: one query that reads no rows. */
  async count(perspective: PerspectiveProxy, query: Query = {}, options?: CallOptions): Promise<number> {
    return requireTotalCount(await this.findPage(perspective, { ...query, limit: 0, count: true }, options));
  }

  /**
   * A live page of the query: one {@link LiveQuery} that opens at once, holds
   * the current {@link Page} and moves to the next one whenever the result
   * changes. The snapshot's `initial` is true for the opening page only.
   * `Page.totalCount` is set when the query asks for `count`. Call `dispose()`
   * when done.
   */
  query(perspective: PerspectiveProxy, query: Query = {}, options: LiveOptions = {}): LiveQuery<Page<T>> {
    const { className, query: wire, read } = this.question(query);
    return perspective.client.liveQuery<Page<T>>(
      perspective.uuid, { className, query: wire },
      (raw) => ({
        // A copy: LiveQuery keeps the raw result to apply later diffs to.
        results: this.rows(perspective, structuredClone(raw), read),
        ...(raw?.totalCount !== undefined ? { totalCount: raw.totalCount } : {}),
      }),
      options,
    );
  }
}
