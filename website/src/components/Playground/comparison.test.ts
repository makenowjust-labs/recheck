import {
  comparisonTable,
  describeSame,
  formatInput,
  keepsRequested,
} from "./comparison";

import type { RxSnapshot } from "./permalink";

type RepairedSnapshot = Extract<RxSnapshot, { status: "repaired" }>;

const makeResult = (changes: Partial<RepairedSnapshot>): RepairedSnapshot => ({
  status: "repaired",
  repaired: "a",
  complexity: { type: "linear", summary: "linear" },
  unitMode: "utf16",
  kept: [0, 1],
  comparison: { kind: "same" },
  isTimeout: false,
  ...changes,
});

const table = (changes: Partial<RepairedSnapshot>) => {
  const { columns, rows } = comparisonTable(makeResult(changes));
  return [
    ["", ...columns],
    ...rows.map(({ title, cells }) => [title, ...cells]),
  ];
};

describe("comparisonTable", () => {
  test("tells what is the same on every input", () => {
    expect(table({})).toEqual([
      ["", "On every input"],
      ["Matches or not", "same"],
      ["Match", "same"],
      ["Capture 1", "same"],
    ]);
  });

  test("tells that the match is not kept", () => {
    expect(table({ kept: [1] })).toEqual([
      ["", "On every input"],
      ["Matches or not", "same"],
      ["Match", "not kept"],
      ["Capture 1", "same"],
    ]);
  });

  test("tells which of the requested captures are not kept", () => {
    expect(table({ requested: [0, 1, 2], kept: [0, 1] })).toEqual([
      ["", "On every input"],
      ["Matches or not", "same"],
      ["Match", "same"],
      ["Capture 1", "same"],
      ["Capture 2", "not kept"],
    ]);
    expect(
      table({
        requested: [0, 1],
        kept: [0],
        comparison: {
          kind: "different",
          input: "a",
          original: [[0, 1]],
          repaired: null,
        },
      }),
    ).toEqual([
      ["", "Original", "Repaired"],
      ["Match", '"a" (0–1)', "no match"],
      ["Capture 1", "not kept", "not kept"],
    ]);
  });

  test("tells only of the examples when the comparison is unknown", () => {
    expect(table({ kept: [0], comparison: { kind: "unknown" } })).toEqual([
      ["", "On the examples"],
      ["Matches or not", "same"],
      ["Match", "same"],
    ]);
  });

  test("shows the matches on the input on which they differ", () => {
    expect(
      table({
        kept: [0, 1, 2],
        comparison: {
          kind: "different",
          input: "{\t}",
          original: [[0, 3], [1, 2], null],
          repaired: null,
        },
      }),
    ).toEqual([
      ["", "Original", "Repaired"],
      ["Match", '"{\\t}" (0–3)', "no match"],
      ["Capture 1", '"\\t" (1–2)', ""],
      ["Capture 2", "unset", ""],
    ]);
  });

  test("shows whether they match when the match is not kept", () => {
    expect(
      table({
        kept: [2],
        comparison: {
          kind: "different",
          input: "ab",
          original: [[1, 2]],
          repaired: null,
        },
      }),
    ).toEqual([
      ["", "Original", "Repaired"],
      ["Matches or not", "match", "no match"],
      ["Match", "not kept", "not kept"],
      ["Capture 2", '"b" (1–2)', ""],
    ]);
  });

  test.each([
    { kept: [0], original: [[1, 2]], cells: ['"a" (1–2)', "no more matches"] },
    { kept: [1], original: [null], cells: ["match", "no more matches"] },
    { kept: [], original: [], cells: ["match", "no match"] },
  ] as const)(
    "tells the end of the matches of a repeated search: $kept",
    ({ kept, original, cells }) => {
      const rows = table({
        usage: "match-loop",
        kept: [...kept],
        comparison: {
          kind: "different",
          input: "aa",
          original: original.map((range) => range && [range[0], range[1]]),
          repaired: null,
        },
      });
      expect(rows[1]!.slice(1)).toEqual(cells);
    },
  );

  test.each([
    { unitMode: "utf16", input: "😀a", range: [2, 3], cell: '"a" (2–3)' },
    { unitMode: "code-point", input: "😀a", range: [1, 2], cell: '"a" (1–2)' },
    {
      unitMode: "byte",
      input: [0xff, 0x61],
      range: [0, 1],
      cell: "[0xFF] (0–1)",
    },
  ] as const)(
    "counts in the units of $unitMode",
    ({ unitMode, input, range, cell }) => {
      const [begin, end] = range;
      const rows = table({
        unitMode,
        kept: [0],
        comparison: {
          kind: "different",
          input: typeof input === "string" ? input : [...input],
          original: [[begin, end]],
          repaired: null,
        },
      });
      expect(rows[1]).toEqual(["Match", cell, "no match"]);
    },
  );
});

test("shows only the positions without the unit of a snapshot", () => {
  const { rows } = comparisonTable({
    status: "repaired",
    repaired: "a",
    complexity: { type: "linear", summary: "linear" },
    kept: [0],
    comparison: {
      kind: "different",
      input: "😀a",
      original: [[2, 3]],
      repaired: null,
    },
    isTimeout: false,
  });
  expect(rows).toEqual([{ title: "Match", cells: ["2–3", "no match"] }]);
});

describe("describeSame", () => {
  test.each([
    { requested: [0, 1], kept: [0, 1], label: "same (match + captures)" },
    {
      requested: [0, 1, 2],
      kept: [0, 1],
      label: "same (match + some captures)",
    },
    { requested: [0, 1], kept: [0], label: "same (match)" },
    { requested: [0, 2], kept: [2], label: "same (captures only)" },
    { requested: [0, 1, 2], kept: [1], label: "same (some captures only)" },
    { requested: [0, 1], kept: [], label: "same (matches or not only)" },
    { requested: undefined, kept: [0, 1], label: "same (match + captures)" },
  ])("tells $kept of $requested", ({ requested, kept, label }) => {
    expect(describeSame(makeResult({ requested, kept }))).toBe(label);
  });
});

describe("keepsRequested", () => {
  test("is false when something requested is not kept", () => {
    const keeps = (changes: Partial<RepairedSnapshot>) =>
      keepsRequested(makeResult(changes));
    expect(keeps({ requested: [0, 1, 2], kept: [0, 1, 2] })).toBe(true);
    expect(keeps({ requested: [0, 1, 2], kept: [0, 1] })).toBe(false);
    expect(keeps({ requested: [0, 1], kept: [1] })).toBe(false);
    expect(keeps({ requested: [], kept: [] })).toBe(true);
  });

  test("is true for a snapshot without what is requested", () => {
    expect(keepsRequested(makeResult({ kept: [1] }))).toBe(true);
  });
});

describe("formatInput", () => {
  test("escapes the control characters", () => {
    expect(formatInput("{\t}")).toBe('"{\\t}"');
  });
});
