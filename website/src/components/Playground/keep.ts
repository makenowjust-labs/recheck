import type { Keep } from "./permalink";

/** The value of the select for the captures that the user lists, which `keep` has as an array. */
export const CAPTURES = "captures";

/** The options of what to keep, as the values of `keep` with what they mean. */
export const KEEP_LABELS: Record<string, string> = {
  all: "all (match + every capture)",
  named: "named (match + named captures)",
  "match-range": "match-range (range of the match)",
  match: "match (only whether it matches)",
  [CAPTURES]: "[…] (match + these captures)",
};

/** Reads the numbers and the names of captures separated by commas, as `--keep` of the CLI. */
const parseCaptures = (text: string): (number | string)[] =>
  text
    .split(",")
    .map((ref) => ref.trim())
    .filter((ref) => ref !== "")
    .map((ref) => (/^\d+$/.test(ref) ? Number(ref) : ref));

/** Converts the form values to `keep`. */
export const keepOf = (values: Record<string, unknown>): Keep =>
  values["keep"] === CAPTURES
    ? parseCaptures(String(values["keepCaptures"]))
    : (String(values["keep"]) as Keep);

/** Converts `keep` to the form values. */
export const keepValues = (
  keep: Keep,
): { keep: string; keepCaptures: string } =>
  Array.isArray(keep)
    ? { keep: CAPTURES, keepCaptures: keep.join(", ") }
    : { keep, keepCaptures: "1" };

export const sameKeep = (a: Keep, b: Keep): boolean =>
  JSON.stringify(a) === JSON.stringify(b);

/** Returns the value of `keep` with what it means. */
export const describeKeep = (keep: Keep): string =>
  Array.isArray(keep)
    ? `[${keep.map((ref) => JSON.stringify(ref)).join(", ")}] (match + these captures)`
    : KEEP_LABELS[keep]!;
