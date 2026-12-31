import type { Parameters } from "recheck";
import type { Property, Setting, Variant } from "recheck-parameters";

import { propertiesFor, schema } from "recheck-parameters";

import { isAtLeast } from "./builds";

import type { Build } from "./builds";

export type ParamType =
  | "duration"
  | "float"
  | "integer"
  | "boolean"
  | { select: string[] }
  /** A select whose values depend on the dialect, the first value being the default. */
  | { selectByDialect: Record<string, string[]> };

export type Param = {
  title: string;
  name: string;
  /** The key of the category in the schema, which is that of `dialect` for its settings. */
  category: string;
  defaultValue: string | number;
  type: ParamType;
  /** The first release having the parameter, or `null` if every release has it. */
  since: string | null;
  /** The dialects that the parameter applies to, or `null` if it applies to every dialect. */
  dialects: string[] | null;
  /** The key of a setting of the dialect, which goes into the `dialect` object, or `null` for a parameter. */
  setting: string | null;
  /** The titles of a setting by the dialect, which share the key, or `null` for a parameter. */
  titleByDialect: Record<string, string> | null;
};

const paramType = (property: Property): ParamType => {
  if (property.enum !== undefined) return { select: property.enum };
  // `dialect` is the name of the language or an object of the name and the settings.
  const names = property.oneOf?.find(({ type }) => type === "string")?.enum;
  if (names !== undefined) return { select: names };
  if (property["x-unit"] === "milliseconds") return "duration";
  if (property.type === "integer") return "integer";
  if (property.type === "number") return "float";
  if (property.type === "boolean") return "boolean";
  /* v8 ignore next -- Every parameter of the schema has an input or `x-exclude: ["playground"]`. */
  throw new Error(`The Playground has no input for ${property.title}`);
};

const settingName = (key: string): string =>
  `dialect${key[0]!.toUpperCase()}${key.slice(1)}`;

const settingType = (
  key: string,
  first: Setting,
  entries: [string, Setting][],
): ParamType => {
  if (first.type === "boolean") return "boolean";
  if (first.enum !== undefined) {
    return {
      selectByDialect: Object.fromEntries(
        entries.map(([dialect, { enum: values = [], default: d }]) => [
          dialect,
          [String(d), ...values.filter((v) => v !== d)],
        ]),
      ),
    };
  }
  /* v8 ignore next -- Every dialect setting of the schema is a boolean or an enum. */
  throw new Error(`The Playground has no input for the ${key} setting`);
};

/** The settings of the dialects in the `oneOf` of `dialect`, as the parameters of the form. */
const settingParams = (property: Property): Param[] => {
  const settings = new Map<string, [string, Setting][]>();
  for (const variant of property.oneOf ?? []) {
    const { name, ...rest } = variant.properties ?? {};
    if (name?.const === undefined) continue;
    for (const [key, setting] of Object.entries(rest)) {
      settings.set(key, [...(settings.get(key) ?? []), [name.const, setting]]);
    }
  }
  return [...settings].flatMap(([key, entries]) => {
    const [, first] = entries[0]!;
    const type = settingType(key, first, entries);
    return [
      {
        name: settingName(key),
        title: first.title ?? key,
        category: property["x-category"],
        defaultValue: String(first.default),
        type,
        since: property["x-since"] ?? null,
        dialects: entries.map(([dialect]) => dialect),
        setting: key,
        titleByDialect: Object.fromEntries(
          entries.map(([dialect, { title }]) => [dialect, title ?? key]),
        ),
      },
    ];
  });
};

const BOOLEAN_VALUES = ["true", "false"];

const schemaParams: Param[] = propertiesFor("playground").flatMap(
  ([name, property]) => [
    {
      name,
      title: property.title,
      category: property["x-category"],
      defaultValue:
        typeof property.default === "number"
          ? property.default
          : String(property.default ?? null),
      type: paramType(property),
      since: property["x-since"] ?? null,
      dialects: null,
      setting: null,
      titleByDialect: null,
    },
    ...(name === "dialect" ? settingParams(property) : []),
  ],
);

const loggerParam: Param = {
  name: "logger",
  title: "Logger",
  category: "general",
  defaultValue: "off",
  type: { select: ["on", "off"] },
  since: null,
  dialects: null,
  setting: null,
  titleByDialect: null,
};

/** The parameters shown first in their category, in this order; the others follow in the schema order. */
const FIRST = ["checker", "logger", "timeout", "dialect"];

// The settings of the dialect follow `dialect`.
const order = ({ name, setting }: Param): number => {
  const index = FIRST.indexOf(setting === null ? name : "dialect");
  return index === -1 ? FIRST.length : index;
};

/** All the parameters of the form, for the bundled build. */
export const params: Param[] = [...schemaParams, loggerParam]
  .map((param, index) => ({ param, index }))
  .sort((a, b) => order(a.param) - order(b.param) || a.index - b.index)
  .map(({ param }) => param);

/** The default dialect, which is the only one of the builds without the `dialect` parameter. */
export const DEFAULT_DIALECT = "javascript";

/** The variants of `dialect` by their names. */
const DIALECT_VARIANTS: [string, Variant][] = propertiesFor("playground")
  .flatMap(([name, property]) =>
    name === "dialect" ? (property.oneOf ?? []) : [],
  )
  .flatMap((variant): [string, Variant][] => {
    const name = variant.properties?.["name"]?.const;
    return name === undefined ? [] : [[name, variant]];
  });

/** The names of the dialects to show, by their values (e.g. `.NET` for `dotnet`). */
export const DIALECT_TITLES: Record<string, string> = Object.fromEntries(
  DIALECT_VARIANTS.map(([name, { title }]) => {
    /* v8 ignore next -- Every variant of `dialect` in the schema has a title. */
    if (title === undefined)
      throw new Error(`The dialect ${name} has no title`);
    return [name, title];
  }),
);

/** The usages with what they match. */
export const USAGE_LABELS: Record<string, string> = {
  match: "match (the first match)",
  "prefix-match": "prefix-match (at the start)",
  "full-match": "full-match (the whole input)",
  "match-loop": "match-loop (every match)",
  "contiguous-match-loop": "contiguous-match-loop (every match in a row)",
  "prefix-match-loop": "prefix-match-loop (every match in a row)",
};

/** The first release having each dialect that is later than the `dialect` parameter. */
const DIALECT_SINCE: Record<string, string> = Object.fromEntries(
  DIALECT_VARIANTS.flatMap(([name, variant]) => {
    const since = variant["x-since"];
    return since === undefined ? [] : [[name, since]];
  }),
);

/** The setting of the dialect that the parameter gives, or `undefined` if it gives none. */
const settingOf = (
  { setting }: Param,
  dialect: string,
): Setting | undefined => {
  if (setting === null) return undefined;
  const variant = DIALECT_VARIANTS.find(([name]) => name === dialect)?.[1];
  return variant?.properties?.[setting];
};

const hasRelease = (build: Build, since: string | null | undefined): boolean =>
  since === null || since === undefined || isAtLeast(build, since);

/** Replaces the values of the setting of the dialect that the build does not have with their former names, if any. */
const restrictValues = (param: Param, build: Build, dialect: string): Param => {
  const setting = settingOf(param, dialect);
  const since = setting?.["x-since-values"];
  if (since === undefined) return param;
  const values = selectValues(param, dialect).flatMap((value) => {
    if (hasRelease(build, since[value])) return [value];
    const former = setting?.["x-former-values"]?.[value];
    return former === undefined ? [] : [former];
  });
  return { ...param, type: { selectByDialect: { [dialect]: values } } };
};

/** What a page of the Playground does. */
export type Mode = "check" | "repair";

/** Whether the parameter has an effect in the mode. */
const isUsed = ({ name, category }: Param, mode: Mode): boolean =>
  mode === "check"
    ? category !== "repair"
    : category !== "runtime-attack-verification" && name !== "timeout";

/** The parameters that the build has for the dialect and the mode has a use for, with the values that the build has. */
export const paramsOf = (
  build: Build,
  dialect: string = DEFAULT_DIALECT,
  mode: Mode = "check",
): Param[] =>
  params
    .filter(
      (param) =>
        isUsed(param, mode) &&
        hasRelease(build, param.since) &&
        hasRelease(build, settingOf(param, dialect)?.["x-since"]) &&
        (param.dialects === null || param.dialects.includes(dialect)),
    )
    .map((param) => restrictValues(param, build, dialect));

/** The parameters by the titles of their categories, without the empty ones. */
export const byCategory = (params: Param[]): [string, Param[]][] =>
  Object.entries(schema["x-categories"])
    .map(([key, { title }]): [string, Param[]] => [
      title,
      params.filter(({ category }) => category === key),
    ])
    .filter(([, params]) => params.length > 0);

/** Whether the form shows the parameter under the regular expression, not among the other ones. */
export const isPromoted = ({ name, setting }: Param): boolean =>
  setting !== null ||
  [
    "dialect",
    "timeout",
    "repairTimeout",
    "runtimeAttack",
    "runtimeAttackTimeout",
  ].includes(name);

/** The dialects that the build has, in the schema order. */
export const dialectsOf = (build: Build): string[] => {
  const param = paramsOf(build).find(({ name }) => name === "dialect");
  if (param === undefined) return [DEFAULT_DIALECT];
  return selectValues(param, DEFAULT_DIALECT).filter((name) => {
    const since = DIALECT_SINCE[name];
    return since === undefined || isAtLeast(build, since);
  });
};

export const selectValues = (param: Param, dialect: string): string[] => {
  const { type } = param;
  if (type === "boolean") return BOOLEAN_VALUES;
  if (typeof type !== "object") return [];
  return "select" in type ? type.select : (type.selectByDialect[dialect] ?? []);
};

/** The title of the parameter for the dialect, which is of its setting for a setting. */
export const titleOf = (param: Param, dialect: string): string =>
  param.titleByDialect?.[dialect] ?? param.title;

/** The dialect of the form values, or the default one if the build does not have it. */
export const dialectOf = (
  values: Record<string, unknown>,
  build: Build,
): string => {
  const dialect = String(values["dialect"] ?? DEFAULT_DIALECT);
  return dialectsOf(build).includes(dialect) ? dialect : DEFAULT_DIALECT;
};

// `logger` is a Playground option rather than a `recheck` parameter.
export type PlaygroundParams = Omit<Parameters, "logger"> & {
  logger: "on" | "off";
};

/** Converts the form values, where numbers are strings, to the parameters. */
export const parseParams = (
  values: Record<string, unknown>,
  build: Build,
  mode: Mode = "check",
): PlaygroundParams => {
  const parsed: Record<string, unknown> = {};
  const settings: Record<string, unknown> = {};
  const dialect = dialectOf(values, build);
  for (const param of paramsOf(build, dialect, mode)) {
    const { name, defaultValue, setting } = param;
    const value = values[name] ?? defaultValue;
    if (setting !== null) {
      settings[setting] = parseValue(param, value, dialect);
      continue;
    }
    parsed[name] = parseValue(param, value, dialect);
  }
  if ("dialect" in parsed) parsed["dialect"] = { name: dialect, ...settings };
  return parsed as PlaygroundParams;
};

const parseValue = (param: Param, value: unknown, dialect: string): unknown => {
  const { type } = param;
  switch (type) {
    case "duration":
    case "integer":
      return Number.parseInt(String(value), 10);
    case "float":
      return Number.parseFloat(String(value));
    case "boolean":
      return String(value) === "true";
    default:
      if (typeof type === "object" && "selectByDialect" in type) {
        // A value left by another dialect or build falls back to the default of this one.
        const choices = selectValues(param, dialect);
        return choices.includes(String(value)) ? String(value) : choices[0];
      }
      return String(value);
  }
};

export const formValues = (
  params: Record<string, unknown>,
): Record<string, string | number> =>
  Object.fromEntries(
    Object.entries(params).flatMap(
      ([name, value]): [string, string | number][] => {
        if (name === "dialect" && typeof value === "object" && value !== null) {
          const { name: dialect, ...settings } = value as Record<
            string,
            unknown
          >;
          return [
            ["dialect", String(dialect)],
            ...Object.entries(settings).map(
              ([key, setting]): [string, string] => [
                settingName(key),
                String(setting),
              ],
            ),
          ];
        }
        return [[name, typeof value === "number" ? value : String(value)]];
      },
    ),
  );

export const extract = (
  input: string,
): { source: string; flags: string } | null => {
  if (!input.startsWith("/")) return null;

  const lastSlashPos = input.lastIndexOf("/");
  if (lastSlashPos === 0) return null;

  return {
    source: input.slice(1, lastSlashPos),
    flags: input.slice(lastSlashPos + 1),
  };
};
