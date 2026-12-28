// `lib/parameters.d.ts` is self-contained because `recheck` publishes a copy of it.

import { mkdirSync, readFileSync, writeFileSync } from "node:fs";

import { parse } from "yaml";

import { generateTypescriptType } from "../typescript.js";

import type { Property, Schema, Setting, Variant } from "../index.js";

const schemaUrl = new URL(
  "../../../schema/parameters.schema.yaml",
  import.meta.url,
);
const libUrl = new URL("../lib/", import.meta.url);

const header =
  "// This file is generated from `schema/parameters.schema.yaml` by `recheck-parameters`.";

const comment = (lines: string[], indent: string): string =>
  [
    `${indent}/**`,
    ...lines.map((line) =>
      line === "" ? `${indent} *` : `${indent} * ${line}`,
    ),
    `${indent} */`,
  ].join("\n");

const defaultOf = (property: Property): string =>
  JSON.stringify(property.default ?? null);

// A setting with `x-typescript-type` has a named type of its values, which the dialects having it share.
const generateSettingTypesDts = (variants: Variant[]): string[] => {
  const types = new Map<
    string,
    { key: string; values: string; names: string[] }
  >();
  for (const variant of variants) {
    const { name, ...settings } = variant.properties ?? {};
    for (const [key, setting] of Object.entries(settings)) {
      const type = setting["x-typescript-type"];
      if (type === undefined) continue;
      const values = (setting.enum ?? [])
        .map((v) => JSON.stringify(v))
        .join(" | ");
      const entry = types.get(type) ?? { key, values, names: [] };
      if (entry.key !== key || entry.values !== values) {
        throw new Error(`${type} has different values among the dialects`);
      }
      entry.names.push(`\`${name!.const}\``);
      types.set(type, entry);
    }
  }
  return [...types].flatMap(([type, { key, values, names }]) => [
    comment(
      [
        `${type} is a value of the \`${key}\` setting of ${names.join(" and ")}.`,
      ],
      "",
    ),
    `export type ${type} = ${values};`,
    "",
  ]);
};

// The diagnostics have the value that `auto` stands for.
const generateResolvedType = (setting: Setting): string => {
  const type = generateTypescriptType(setting);
  return setting.enum?.includes("auto") ? `Exclude<${type}, "auto">` : type;
};

// The variants of `dialect` give the diagnostics' `Dialect` with every setting, and the parameter with optional ones.
const generateDialectDts = (dialect: Property): string[] => {
  const variants = (dialect.oneOf ?? []).filter(
    (variant) => variant.type === "object",
  );
  const union = (resolved: boolean): string =>
    variants
      .map((variant) => {
        const fields = Object.entries(variant.properties ?? {}).map(
          ([key, setting]) =>
            resolved
              ? `${key}: ${generateResolvedType(setting)}`
              : `${key}${key === "name" ? "" : "?"}: ${generateTypescriptType(setting)}`,
        );
        return `\n  | { ${fields.join("; ")} }`;
      })
      .join("");
  return [
    ...generateSettingTypesDts(variants),
    comment(
      [
        "Dialect is the dialect in the diagnostics, with every setting of the dialect.",
        "A setting that the `dialect` parameter omits is the default, and `usage` is the one that `auto` stands for.",
      ],
      "",
    ),
    `export type Dialect =${union(true)};`,
    "",
    comment(
      [
        "DialectSettings is the name and some settings of a dialect, where an omitted setting is the default.",
      ],
      "",
    ),
    `export type DialectSettings =${union(false)};`,
    "",
    comment(
      [
        "DialectParameter is the `dialect` parameter: the name of a dialect, or its name and some settings.",
      ],
      "",
    ),
    'export type DialectParameter = Dialect["name"] | DialectSettings;',
    "",
  ];
};

const generateParametersDts = (schema: Schema): string => {
  const fields = Object.entries(schema.properties).map(([name, property]) => {
    const lines = [
      ...property.description.split("\n"),
      "",
      `(default: \`${defaultOf(property)}\`)`,
    ];
    if (property["x-since"] !== undefined) {
      lines.push("", `Since ${property["x-since"]}.`);
    }
    return `${comment(lines, "  ")}\n  ${name}?: ${generateTypescriptType(property)};`;
  });
  return [
    header,
    "",
    ...generateDialectDts(schema.properties["dialect"]!),
    comment([schema.description], ""),
    "export type Parameters = {",
    fields.join("\n\n"),
    "};",
    "",
  ].join("\n");
};

const generateTypesDts = (schema: Schema): string => {
  const entries = Object.entries(schema.properties);
  const targets = [
    ...new Set(entries.flatMap(([, property]) => property["x-exclude"] ?? [])),
  ].sort();
  const excluded = targets.map((target) => {
    const names = entries
      .filter(([, property]) => property["x-exclude"]?.includes(target))
      .map(([name]) => JSON.stringify(name));
    return `  ${JSON.stringify(target)}: ${names.join(" | ")};`;
  });
  const defaults = entries.map(
    ([name, property]) => `  ${name}: ${defaultOf(property)};`,
  );
  return [
    header,
    "",
    "/** The names of the parameters that each target leaves out. */",
    "export type ExclusionTable = {",
    ...excluded,
    "};",
    "",
    "/** The default value of each parameter. */",
    "export type DefaultTable = {",
    ...defaults,
    "};",
    "",
  ].join("\n");
};

const schema = parse(readFileSync(schemaUrl, "utf-8")) as Schema;

mkdirSync(libUrl, { recursive: true });
writeFileSync(
  new URL("schema.js", libUrl),
  `${header}\n\nexport default ${JSON.stringify(schema, null, 2)};\n`,
);
writeFileSync(
  new URL("parameters.d.ts", libUrl),
  generateParametersDts(schema),
);
writeFileSync(new URL("types.d.ts", libUrl), generateTypesDts(schema));
