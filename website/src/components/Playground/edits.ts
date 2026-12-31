import type { Change, Edit } from "recheck";

type DiffPart = { start: number; end: number; kind: "removed" | "added" };

type Diff = { text: string; parts: DiffPart[] };

/** Returns the changes that make the same source as the edits in turn, without what one of them adds and a later one removes. */
export const compose = (source: string, edits: Edit[]): Change[] => {
  // A character of the source is its index, and an added one is itself.
  const chars: (number | string)[] = Array.from(source.split(""), (_, i) => i);
  for (const { changes } of edits) {
    for (const { start, end, text } of [...changes].reverse()) {
      chars.splice(start, end - start, ...text.split(""));
    }
  }

  const composed: Change[] = [];
  let start = 0;
  let text = "";
  for (const char of [...chars, source.length]) {
    if (typeof char === "string") {
      text += char;
      continue;
    }
    if (start < char || text !== "") {
      composed.push({ start, end: char, text });
    }
    start = char + 1;
    text = "";
  }
  return composed;
};

/** Returns the source with both what the changes remove and what they add after it, and the ranges of them. */
export const diffOf = (source: string, changes: Change[]): Diff => {
  const parts: DiffPart[] = [];
  let text = "";
  let index = 0;
  const push = (kind: DiffPart["kind"], part: string) => {
    if (part === "") return;
    parts.push({ start: text.length, end: text.length + part.length, kind });
    text += part;
  };
  for (const change of changes) {
    text += source.slice(index, change.start);
    push("removed", source.slice(change.start, change.end));
    push("added", change.text);
    index = change.end;
  }
  return { text: text + source.slice(index), parts };
};
