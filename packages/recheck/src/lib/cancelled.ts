import { defaults, schema } from "recheck-parameters";

import type {
  Dialect,
  DialectParameter,
  DialectSettings,
  Diagnostics,
  Parameters,
  Rx,
} from "../..";

/** The default settings of each dialect, read from the variants of `dialect` in the schema. */
const defaultSettings: Record<
  string,
  Record<string, unknown>
> = Object.fromEntries(
  (schema.properties["dialect"]!.oneOf ?? []).flatMap(({ properties }) => {
    const { name, ...settings } = properties ?? {};
    if (name?.const === undefined) return [];
    const values = Object.entries(settings).map(([key, setting]) => [
      key,
      setting.default,
    ]);
    return [[name.const, Object.fromEntries(values)]];
  }),
);

/**
 * Returns the dialect of the parameter as the diagnostics have it, where an omitted setting is the default, without
 * `usage`.
 */
const dialectOf = (dialect: DialectParameter = defaults.dialect): Dialect => {
  const given: DialectSettings =
    typeof dialect === "string" ? { name: dialect } : dialect;
  const settings = [
    ...Object.entries(defaultSettings[given.name] ?? {}),
    ...Object.entries(given).filter(([, value]) => value !== undefined),
  ];
  return Object.fromEntries(
    settings.filter(([key]) => key !== "usage"),
  ) as Dialect;
};

/** Returns the result of a check or a repair that is cancelled without an answer. */
export function cancelledResult(
  method: "check" | "repair",
  source: string,
  flags: string,
  params: Parameters,
): Diagnostics | Rx {
  const dialect = dialectOf(params.dialect);
  return method === "repair"
    ? {
        source,
        flags,
        dialect,
        status: "unknown",
        error: { kind: "cancel" },
      }
    : {
        source,
        flags,
        dialect,
        unitMode: null,
        usage: null,
        status: "unknown",
        error: { kind: "cancel" },
        upperBound: null,
        refutedAttacks: [],
      };
}
