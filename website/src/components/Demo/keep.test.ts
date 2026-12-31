import { CAPTURES, describeKeep, keepOf, keepValues } from "./keep";

import type { Keep } from "./permalink";

describe("keepOf", () => {
  test("reads the numbers and the names of the captures", () => {
    expect(keepOf({ keep: CAPTURES, keepCaptures: " 1,year, " })).toEqual([
      1,
      "year",
    ]);
  });

  test("ignores the captures for the other options", () => {
    expect(keepOf({ keep: "match-range", keepCaptures: "1" })).toBe(
      "match-range",
    );
  });
});

describe("keepValues", () => {
  test.each<{ keep: Keep }>([{ keep: "named" }, { keep: [1, "year"] }])(
    "is the inverse of keepOf: $keep",
    ({ keep }) => {
      expect(keepOf(keepValues(keep))).toEqual(keep);
    },
  );
});

describe("describeKeep", () => {
  test("shows the value with what it means", () => {
    expect(describeKeep("match")).toBe("match (only whether it matches)");
    expect(describeKeep([1, "year"])).toBe(
      '[1, "year"] (match + these captures)',
    );
  });
});
