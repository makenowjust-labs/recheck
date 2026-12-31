import { compose, diffOf } from "./edits";

import type { Change, Edit } from "recheck";

const edit = (...changes: [number, number, string][]): Edit => ({
  changes: changes.map(([start, end, text]) => ({ start, end, text })),
});

const changesOf = (source: string, ...edits: Edit[]) =>
  compose(source, edits).map(({ start, end, text }) => [start, end, text]);

describe("compose", () => {
  test("takes the positions of an edit in the source after the edits before it", () => {
    expect(changesOf("abc")).toEqual([]);
    expect(changesOf("abc", edit([0, 1, "xy"]), edit([3, 4, ""]))).toEqual([
      [0, 1, "xy"],
      [2, 3, ""],
    ]);
  });

  test("leaves out what a later edit removes", () => {
    expect(changesOf("abc", edit([1, 1, "xyz"]), edit([2, 5, ""]))).toEqual([
      [1, 2, "x"],
    ]);
    expect(changesOf("abc", edit([1, 1, "x"]), edit([1, 2, ""]))).toEqual([]);
  });

  test("counts the positions in UTF-16 code units", () => {
    expect(changesOf("😀a|a", edit([3, 5, ""], [5, 5, "😀"]))).toEqual([
      [3, 5, "😀"],
    ]);
  });
});

describe("diffOf", () => {
  test("has what the changes remove and add", () => {
    // `abcdef` becomes `xybezf`.
    const changes: Change[] = [
      { start: 0, end: 1, text: "xy" },
      { start: 2, end: 4, text: "" },
      { start: 5, end: 5, text: "z" },
    ];
    expect(diffOf("abcdef", changes)).toEqual({
      text: "axybcdezf",
      parts: [
        { start: 0, end: 1, kind: "removed" },
        { start: 1, end: 3, kind: "added" },
        { start: 4, end: 6, kind: "removed" },
        { start: 7, end: 8, kind: "added" },
      ],
    });
    expect(diffOf("abc", [])).toEqual({ text: "abc", parts: [] });
  });
});
