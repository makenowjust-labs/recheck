import type { Property } from "recheck-parameters";

import { generateTypescriptType, schema } from "recheck-parameters";

export type Section = {
  name: string;
  /** The anchor of the heading, which is the slug of the name as for a Markdown heading. */
  id: string;
  typescriptType: string;
  scalaType: string;
  unit: string | null;
  typescriptDefault: string;
  scalaDefault: string;
  cli: string | null;
  since: string | null;
  description: string;
};

export type CategorySection = {
  /** The anchor of the heading, which is the key of the category. */
  id: string;
  title: string;
  description: string;
  sections: Section[];
};

/** TOCItem is an item of a page's table of contents, as Docusaurus takes it. */
export type TOCItem = { value: string; id: string; level: number };

const scalaDefault = (property: Property): string => {
  if (property["x-scala-default"] !== undefined) {
    return property["x-scala-default"];
  }
  const value = property.default ?? null;
  if (property["x-unit"] === "milliseconds") {
    if (value === null) return "Duration.Inf";
    const ms = Number(value);
    return ms % 1000 === 0
      ? `Duration(${ms / 1000}, SECONDS)`
      : `Duration(${ms}, MILLISECONDS)`;
  }
  if (property["x-scala-values"] !== undefined) {
    return property["x-scala-values"][String(value)]!;
  }
  if (value === null) return "None";
  return String(value);
};

const sectionOf = (name: string, property: Property): Section => ({
  name,
  id: name.toLowerCase(),
  typescriptType: generateTypescriptType(property),
  scalaType: property["x-scala-type"],
  unit: property["x-unit"] ?? null,
  typescriptDefault: JSON.stringify(property.default ?? null),
  scalaDefault: scalaDefault(property),
  cli: property["x-cli"] ?? null,
  since: property["x-since"] ?? null,
  description: property.description,
});

/** The categories of the parameters, whose sections are in the schema order. */
export const categories: CategorySection[] = Object.entries(
  schema["x-categories"],
).map(([id, { title, description }]) => ({
  id,
  title,
  description,
  sections: Object.entries(schema.properties)
    .filter(([, property]) => property["x-category"] === id)
    .map(([name, property]) => sectionOf(name, property)),
}));

export const toc: TOCItem[] = categories.flatMap(({ id, title, sections }) => [
  { value: title, id, level: 2 },
  ...sections.map(({ name, id }) => ({
    value: `<code>${name}</code>`,
    id,
    level: 3,
  })),
]);
