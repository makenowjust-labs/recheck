import { decodeDiagnostics, decodeRx, decodeString } from "./codec";

test("decodeString", () => {
  expect(decodeString("a😀")).toBe("a😀");
  expect(decodeString([0x61, 0xd800])).toBe("a\ud800");
});

test("decodeDiagnostics", () => {
  const safe = { source: "a", flags: "u", status: "safe" };
  expect(decodeDiagnostics(safe)).toEqual(safe);
  expect(decodeDiagnostics({ ...safe, source: [0xd800] })).toEqual({
    ...safe,
    source: "\ud800",
  });

  const invalid = {
    source: "a",
    flags: "😀",
    status: "unknown",
    error: { kind: "invalid", message: [0x27, 0xd83d, 0x27] },
  };
  expect(decodeDiagnostics(invalid)).toEqual({
    ...invalid,
    error: { kind: "invalid", message: "'\ud83d'" },
  });

  const cancelled = { ...safe, status: "unknown", error: { kind: "cancel" } };
  expect(decodeDiagnostics(cancelled)).toEqual(cancelled);
});

test("decodeDiagnostics: flags with a lone surrogate", () => {
  const unknown = { source: "a", status: "unknown", error: { kind: "cancel" } };
  expect(decodeDiagnostics({ ...unknown, flags: [0xd800] })).toEqual({
    ...unknown,
    flags: "\ud800",
  });
});

test("decodeRx", () => {
  const safe = { source: "a", flags: "", status: "safe" };
  expect(decodeRx(safe)).toEqual(safe);

  const repaired = { ...safe, source: [0xd800], status: "repaired" };
  const edits = (text: string | number[]) => [
    { changes: [{ start: 1, end: 1, text }] },
    { changes: [{ start: 0, end: 1, text: "b" }] },
  ];
  expect(
    decodeRx({ ...repaired, repaired: [0x62, 0xd800], edits: edits([0xd800]) }),
  ).toEqual({
    ...repaired,
    source: "\ud800",
    repaired: "b\ud800",
    edits: edits("\ud800"),
  });
});
