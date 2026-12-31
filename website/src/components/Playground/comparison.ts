import type { Match, UnitMode } from "recheck";
import type { RxSnapshot } from "./permalink";

type RepairedSnapshot = Extract<RxSnapshot, { status: "repaired" }>;
type Input = string | number[];

/** The table of what the repaired regular expression keeps of the matches. */
export type ComparisonTable = {
  /** The names of the columns after the one of the titles. */
  columns: string[];
  rows: { title: string; cells: string[] }[];
};

/** Formats a string input as a JSON string, which escapes the control characters, and units as code points. */
export const formatInput = (input: Input): string =>
  typeof input === "string"
    ? JSON.stringify(input)
    : `[${input.map((u) => `0x${u.toString(16).toUpperCase()}`).join(", ")}]`;

const slice = (
  input: Input,
  unitMode: UnitMode,
  [begin, end]: [number, number],
): Input => {
  if (typeof input !== "string") return input.slice(begin, end);
  if (unitMode === "utf16") return input.slice(begin, end);
  return Array.from(input).slice(begin, end).join("");
};

const captureName = (index: number): string =>
  index === 0 ? "Match" : `Capture ${index}`;

/** Returns the rows of the match and the captures that are requested or kept, in the order of their numbers. */
const captureRows = (
  { requested = [], kept }: RepairedSnapshot,
  cellsOf: (index: number) => string[],
): ComparisonTable["rows"] =>
  [...new Set([0, ...requested, ...kept])]
    .sort((a, b) => a - b)
    .map((index) => {
      const cells = cellsOf(index);
      return {
        title: captureName(index),
        cells: kept.includes(index) ? cells : cells.map(() => "not kept"),
      };
    });

const differentTable = (
  result: RepairedSnapshot,
  {
    input,
    original,
    repaired,
  }: Extract<RepairedSnapshot["comparison"], { kind: "different" }>,
): ComparisonTable => {
  const { kept, unitMode, usage } = result;
  // Repeated searches are compared match by match, unless only whether they match is kept.
  const isRepeated =
    kept.length > 0 &&
    (usage === "match-loop" || usage === "contiguous-match-loop");
  const noMatch = isRepeated ? "no more matches" : "no match";
  const cellOf = (match: Match | null, index: number): string => {
    if (match === null) return index === 0 ? noMatch : "";
    const range = match[kept.indexOf(index)] ?? null;
    if (range === null) return "unset";
    const positions = range.join("–");
    // An older snapshot does not tell the units of the positions.
    if (unitMode === undefined) return positions;
    return `${formatInput(slice(input, unitMode, range))} (${positions})`;
  };
  const matches = (match: Match | null): string =>
    match === null ? noMatch : "match";
  return {
    columns: ["Original", "Repaired"],
    rows: [
      ...(kept.includes(0)
        ? []
        : [
            {
              title: "Matches or not",
              cells: [matches(original), matches(repaired)],
            },
          ]),
      ...captureRows(result, (index) => [
        cellOf(original, index),
        cellOf(repaired, index),
      ]),
    ],
  };
};

/** Describes the comparison that finds no difference, with what the repair keeps, as the CLI does. */
export const describeSame = ({
  requested = [],
  kept,
}: RepairedSnapshot): string => {
  const captures = requested.every(
    (index) => index === 0 || kept.includes(index),
  )
    ? "captures"
    : "some captures";
  const hasCaptures = kept.some((index) => index !== 0);
  if (kept.includes(0)) {
    return hasCaptures ? `same (match + ${captures})` : "same (match)";
  }
  return hasCaptures ? `same (${captures} only)` : "same (matches or not only)";
};

/** Whether the repair keeps all that is requested, which an older snapshot does not tell. */
export const keepsRequested = ({
  requested,
  kept,
}: RepairedSnapshot): boolean =>
  (requested ?? []).every((index) => kept.includes(index));

/** Makes the table of a repair, whose rows are what it keeps, and the match even if it is not kept. */
export const comparisonTable = (result: RepairedSnapshot): ComparisonTable => {
  const { comparison } = result;
  if (comparison.kind === "different") {
    return differentTable(result, comparison);
  }
  return {
    // The repair takes only the edits that keep these on the examples.
    columns: [
      comparison.kind === "unknown" ? "On the examples" : "On every input",
    ],
    rows: [
      { title: "Matches or not", cells: ["same"] },
      ...captureRows(result, () => ["same"]),
    ],
  };
};
