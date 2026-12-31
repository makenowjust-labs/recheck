import type { Parameters } from "./lib/parameters.js";
import type { DefaultTable, ExclusionTable } from "./lib/types.js";

export type { DefaultTable, Parameters };

/** Target is a consumer of the parameters that may leave some of them out by `x-exclude`. */
export type Target = keyof ExclusionTable;

export type ParametersFor<T extends Target> = Omit<
  Parameters,
  ExclusionTable[T]
>;

/** Variant is an alternative of `oneOf` of a parameter: an enum of names, or an object of a name and its settings. */
export type Variant = {
  type: "string" | "object";
  title?: string;
  enum?: string[];
  properties?: Record<string, Setting>;
  required?: string[];
  additionalProperties?: boolean;
  "x-scala-type"?: string;
  "x-since"?: string;
};

/** Setting is a property of a variant object: `name` with `const`, or a setting with `enum` or `type`. */
export type Setting = {
  title?: string;
  const?: string;
  type?: string | string[];
  enum?: string[];
  default?: unknown;
  "x-scala-type"?: string;
  "x-typescript-type"?: string;
  "x-cli"?: string;
  "x-cli-help"?: string;
  "x-since"?: string;
  "x-since-values"?: Record<string, string>;
  "x-former-values"?: Record<string, string>;
};

export type Property = {
  title: string;
  description: string;
  type?: string | string[];
  enum?: string[];
  oneOf?: Variant[];
  /** The keys of a map from them to strings. */
  properties?: Record<string, { type: "string" }>;
  additionalProperties?: false;
  default?: unknown;
  "x-scala-type": string;
  "x-scala-values"?: Record<string, string>;
  "x-scala-default"?: string;
  "x-typescript-type"?: string;
  "x-unit"?: string;
  "x-cli"?: string;
  "x-cli-metavar"?: string;
  "x-category": string;
  "x-exclude"?: string[];
  "x-since"?: string;
};

/** Category is a group of the parameters that the website and the Playground show together. */
export type Category = {
  title: string;
  description: string;
};

export type Schema = {
  $schema: string;
  $id: string;
  title: string;
  description: string;
  type: "object";
  additionalProperties: false;
  /** The categories by their keys, in the order to show. */
  "x-categories": Record<string, Category>;
  properties: Record<string, Property>;
};

/** The schema of the parameters, read from `schema/parameters.schema.yaml` at build time. */
export declare const schema: Schema;

/** The default value of each parameter, which is `null` if the schema has none. */
export declare const defaults: DefaultTable;

/** Returns the names and the properties of the parameters that the target exposes, in the schema order. */
export declare const propertiesFor: <T extends Target>(
  target: T,
) => [keyof ParametersFor<T> & string, Property][];

export { generateTypescriptType } from "./typescript.js";
